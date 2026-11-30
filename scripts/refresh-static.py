"""Offline-first periodic static data refresh orchestrator.

Default mode (no --execute) is plan-only and makes zero network requests and
zero writes. Under --execute, collects full MOLIT history via
scripts/collect-transactions.py, reconciles complexes against the committed
coordinate registry (zero Kakao calls for unchanged complexes), verifies only
brand-new complexes with strict Kakao exact matching, builds the snapshot via
scripts/build-data.R, runs spatial/coverage gates via
scripts/check-static-refresh.R, stages the static bundle via
scripts/export-static.R, and promotes the static output directory and registry
atomically only after all gates succeed.
"""
from __future__ import annotations

import argparse
from datetime import datetime, timedelta, timezone
import hashlib
import importlib.util
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]
KST = timezone(timedelta(hours=9))
DEFAULT_REGISTRY = ROOT / "automation" / "coordinate-registry.json"
DEFAULT_OUTPUT_DIR = ROOT / "static" / "data"
DEFAULT_BOUNDARY = ROOT / "app" / "data" / "siheung-boundary.geojson"
DEFAULT_START_MONTH = "201301"

MAPPED_SOURCES = {
    "legacy_cache",
    "kakao_verified",
    "kakao_reviewed_road",
    "kakao_reviewed_parcel",
    "kakao_historical_parcel",
}
REVIEWED_SOURCES = {
    "kakao_reviewed_road",
    "kakao_reviewed_parcel",
    "kakao_historical_parcel",
}


class RefreshError(Exception):
    """Sanitized refresh error; never includes credentials or authenticated URLs."""


class RefreshBlockedError(RefreshError):
    """Expected release-stopping review condition with structured details."""

    def __init__(self, code: str, message: str, items: list | None = None):
        super().__init__(message)
        self.code = code
        self.items = items or []


def now_utc() -> str:
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def current_kst_month() -> str:
    return datetime.now(KST).strftime("%Y%m")


def load_module(path: Path, name: str):
    spec = importlib.util.spec_from_file_location(name, str(path))
    if spec is None or spec.loader is None:
        raise RefreshError(f"Unable to load helper module: {path.name}")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def digest_file(path: Path, algorithm: str = "md5") -> str:
    return hashlib.new(algorithm, Path(path).read_bytes()).hexdigest()


def atomic_write_bytes(path: Path, data: bytes) -> None:
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp = tempfile.mkstemp(prefix=path.name + ".", dir=path.parent)
    try:
        with os.fdopen(fd, "wb") as stream:
            stream.write(data)
        os.replace(tmp, path)
    finally:
        if os.path.exists(tmp):
            os.unlink(tmp)


def write_json_atomic(path: Path, value: dict) -> None:
    atomic_write_bytes(path, (json.dumps(value, ensure_ascii=False, indent=2) + "\n").encode("utf-8"))


def credential_presence(collect_mod, geo_mod, root: Path = ROOT) -> dict:
    renviron = root / ".Renviron"
    molit_ok = False
    kakao_ok = False
    try:
        collect_mod.read_key(renviron)
        molit_ok = True
    except Exception:
        molit_ok = False
    try:
        geo_mod.read_key(renviron)
        kakao_ok = True
    except Exception:
        kakao_ok = False
    return {
        "data_go_kr_service_key_present": molit_ok,
        "kakao_rest_api_key_present": kakao_ok,
    }


def load_and_validate_registry(registry_path: Path) -> dict:
    path = Path(registry_path)
    if not path.exists():
        raise RefreshError("Coordinate registry file does not exist")
    try:
        registry = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError):
        raise RefreshError("Unable to parse coordinate registry JSON") from None
    if not isinstance(registry, dict) or registry.get("schema_version") != 1:
        raise RefreshError("Unsupported or invalid coordinate registry schema_version")
    entries = registry.get("entries")
    if not isinstance(entries, dict) or not entries:
        raise RefreshError("Coordinate registry entries must be a non-empty object")
    for seq, entry in entries.items():
        if not isinstance(entry, dict) or entry.get("apt_seq") != seq:
            raise RefreshError(f"Malformed registry entry for {seq}")
        status = entry.get("status")
        if status not in ("mapped", "known_historical_unresolved"):
            raise RefreshError(f"Unsupported registry status for {seq}")
        if status == "mapped":
            if entry.get("coordinate_source") not in MAPPED_SOURCES:
                raise RefreshError(f"Unsupported mapped coordinate_source for {seq}")
            if entry.get("coord_x") is None or entry.get("coord_y") is None:
                raise RefreshError(f"Missing coordinates in mapped registry entry {seq}")
        else:
            if entry.get("coordinate_source") != "unresolved":
                raise RefreshError(f"Unresolved registry entry {seq} must have coordinate_source='unresolved'")
        if not isinstance(entry.get("observed_roads"), list) or not isinstance(entry.get("road_fingerprint"), str):
            raise RefreshError(f"Missing road fingerprint fields in registry entry {seq}")
    return registry


def summarize_registry(registry: dict) -> dict:
    entries = registry["entries"]
    by_source: dict[str, int] = {}
    mapped = 0
    unresolved = 0
    for entry in entries.values():
        src = entry["coordinate_source"]
        by_source[src] = by_source.get(src, 0) + 1
        if entry["status"] == "mapped":
            mapped += 1
        else:
            unresolved += 1
    return {
        "total": len(entries),
        "mapped": mapped,
        "known_historical_unresolved": unresolved,
        "by_source": dict(sorted(by_source.items())),
    }


def sanitize_subprocess_message(text: str) -> str:
    cleaned = re.sub(r"https?://\S+", "[REDACTED_URL]", text or "")
    cleaned = re.sub(r"(?i)(serviceKey|KakaoAK)[=\s]+\S+", r"\1=[REDACTED]", cleaned)
    lines = [line.strip() for line in cleaned.splitlines() if line.strip()]
    return " | ".join(lines[-5:]) if lines else "no stderr output"


def run_rscript(rscript_bin: str, args: list[str], cwd: Path, label: str) -> str:
    proc = subprocess.run(
        [rscript_bin] + args,
        cwd=str(cwd),
        capture_output=True,
        text=True,
        encoding="utf-8",
        errors="replace",
    )
    if proc.returncode != 0:
        detail = sanitize_subprocess_message(proc.stderr or proc.stdout)
        raise RefreshBlockedError(
            f"{label}_failed",
            f"{label} failed (exit {proc.returncode}): {detail}",
        )
    return proc.stdout.strip()


def promote_static_directory(staged_dir: Path, output_dir: Path) -> dict:
    staged_dir = Path(staged_dir).resolve()
    output_dir = Path(output_dir).resolve()
    manifest_src = staged_dir / "manifest.json"
    if not manifest_src.exists():
        raise RefreshError("Staged static bundle is missing manifest.json")
    manifest = json.loads(manifest_src.read_text(encoding="utf-8"))
    snapshot_name = manifest.get("file")
    boundary_name = manifest.get("boundaryFile")
    if not snapshot_name or not boundary_name:
        raise RefreshError("Staged manifest.json missing file or boundaryFile")
    if not (staged_dir / snapshot_name).exists() or not (staged_dir / boundary_name).exists():
        raise RefreshError("Staged static bundle missing referenced snapshot or boundary file")

    output_dir.mkdir(parents=True, exist_ok=True)
    # Publish payload files atomically before replacing manifest.json last.
    for item in sorted(staged_dir.iterdir()):
        if not item.is_file() or item.name == "manifest.json":
            continue
        atomic_write_bytes(output_dir / item.name, item.read_bytes())

    atomic_write_bytes(output_dir / "manifest.json", manifest_src.read_bytes())

    # Remove obsolete snapshot.<hash>.json files no longer referenced by manifest.json.
    for existing in output_dir.glob("snapshot.*.json"):
        if existing.name != snapshot_name:
            try:
                existing.unlink()
            except OSError:
                pass

    return manifest


def run_refresh(
    *,
    execute: bool = False,
    registry_path: Path = DEFAULT_REGISTRY,
    output_dir: Path = DEFAULT_OUTPUT_DIR,
    boundary_path: Path = DEFAULT_BOUNDARY,
    start_month: str = DEFAULT_START_MONTH,
    end_month: str | None = None,
    work_dir: Path | None = None,
    max_kakao_queries: int = 100,
    kakao_delay: float = 0.25,
    rscript_bin: str = "Rscript",
    root: Path = ROOT,
    molit_requester=None,
    kakao_requester=None,
    molit_key: str | None = None,
    kakao_key: str | None = None,
) -> dict:
    root = Path(root).resolve()
    collect_mod = load_module(root / "scripts" / "collect-transactions.py", "collect_transactions_refresh")
    geo_mod = load_module(root / "scripts" / "geocode-addresses.py", "geocode_addresses_refresh")
    seed_mod = load_module(root / "scripts" / "seed-coordinate-registry.py", "seed_registry_refresh")

    end_month = end_month or current_kst_month()
    collect_mod.month_range(start_month, end_month)
    if end_month > current_kst_month():
        raise RefreshError("Cannot refresh future months")

    registry_path = Path(registry_path).resolve()
    output_dir = Path(output_dir).resolve()
    boundary_path = Path(boundary_path).resolve()
    registry = load_and_validate_registry(registry_path)
    reg_counts = summarize_registry(registry)

    if not execute:
        creds = credential_presence(collect_mod, geo_mod, root=root)
        return {
            "mode": "plan",
            "execute": False,
            "network_calls": 0,
            "requested_start": start_month,
            "requested_end": end_month,
            "registry_file": registry_path.name,
            "output_directory": output_dir.name,
            "boundary_file": boundary_path.name,
            "registry_counts": reg_counts,
            "credentials": creds,
            "schedule_status": "not_activated_by_script; weekly schedule proposed by root for GitHub Actions",
            "planned_steps": [
                f"Collect MOLIT apartment trades {start_month}..{end_month} via scripts/collect-transactions.py",
                "Extract active complexes and canonical road-address fingerprints from verified XML pages",
                "Reconcile against coordinate registry (zero Kakao calls for unchanged entries; stop on changed identity/road or missing baseline)",
                "Verify brand-new apt_seq complexes via strict Kakao exact road+parcel+city matching (stop if any unresolved)",
                "Build candidate snapshot via scripts/build-data.R",
                "Run spatial, preservation, coverage regression, and 5m new-complex edge gates via scripts/check-static-refresh.R",
                "Stage static JSON bundle via scripts/export-static.R",
                "Atomically promote static output directory (manifest last) and persist newly verified registry entries only after all gates pass",
            ],
        }

    # Execute mode
    stamp = datetime.now(timezone.utc).strftime("%Y%m%dT%H%M%SZ")
    run_work_dir = Path(work_dir).resolve() if work_dir else (root / "artifacts" / "automation" / f"refresh-{stamp}").resolve()
    api_run_dir = run_work_dir / "api"
    geo_run_dir = run_work_dir / "geocoding"
    staged_dir = run_work_dir / "staged-static-data"
    candidate_rds = run_work_dir / "candidate.rds"
    check_report_path = run_work_dir / "check-report.json"
    run_work_dir.mkdir(parents=True, exist_ok=True)

    # 1. Collect MOLIT history
    resolved_molit_key = molit_key if molit_key is not None else collect_mod.read_key(root / ".Renviron")
    requester_fn = molit_requester if molit_requester is not None else collect_mod.request_page
    try:
        api_manifest = collect_mod.collect(
            start_month,
            end_month,
            api_run_dir,
            resolved_molit_key,
            resume=False,
            requester=requester_fn,
        )
    except collect_mod.CollectionError as error:
        raise RefreshBlockedError("molit_collection_failed", f"MOLIT collection failed: {error}") from None

    # 2. Extract active complexes & road fingerprints
    try:
        groups, latest_road, observed_roads, api_manifest = seed_mod.extract_api_complexes_and_roads(api_run_dir, geo_mod)
    except seed_mod.RegistrySeedError as error:
        raise RefreshBlockedError("api_extraction_failed", f"API extraction failed: {error}") from None

    # 3. Reconcile against coordinate registry
    entries = registry["entries"]
    missing_baseline = sorted(
        seq for seq, entry in entries.items()
        if entry["status"] == "mapped" and seq not in groups
    )
    if missing_baseline:
        raise RefreshBlockedError(
            "baseline_coverage_regression",
            "Coverage regression: previously mapped complexes missing from API run; manual review required: "
            + ", ".join(missing_baseline),
            items=[{"apt_seq": seq, "reason": "missing_from_api"} for seq in missing_baseline],
        )

    changed_existing = []
    reused_rows = {}
    reused_meta_records = {}
    reused_reviewed_count = 0

    for seq in sorted(groups.keys()):
        if seq not in entries:
            continue
        group = groups[seq]
        reg = entries[seq]
        obs = observed_roads.get(seq, [])
        fp = seed_mod.road_fingerprint(obs)

        reasons = []
        if (group["juso_jibun"], group["dong_nm"], group["jibun"]) != (reg["juso_jibun"], reg["dong_nm"], reg["jibun"]):
            reasons.append("address_identity_changed")
        if fp != reg["road_fingerprint"] or obs != reg["observed_roads"]:
            reasons.append("road_fingerprint_changed")

        if reasons:
            changed_existing.append({
                "apt_seq": seq,
                "registry_status": reg["status"],
                "reasons": reasons,
            })
            continue

        if reg["status"] == "mapped":
            src = reg["coordinate_source"]
            if src in REVIEWED_SOURCES:
                reused_reviewed_count += 1
            reused_rows[seq] = {
                "price_juso.juso_jibun": group["juso_jibun"],
                "apt_seq": seq,
                "coord_x": repr(float(reg["coord_x"])),
                "coord_y": repr(float(reg["coord_y"])),
                "coordinate_source": src,
                "query": reg.get("query", ""),
                "matched_address": reg.get("matched_address", ""),
                "building_name": reg.get("building_name", ""),
            }
            rec = {
                "apt_seq": seq,
                "juso_jibun": group["juso_jibun"],
                "transactions": group["transactions"],
                "status": src,
                "origin": "registry_reuse",
            }
            if reg.get("provenance", {}).get("response_sha256"):
                rec["response_sha256"] = reg["provenance"]["response_sha256"]
            reused_meta_records[seq] = rec
        else:
            reused_rows[seq] = {
                "price_juso.juso_jibun": group["juso_jibun"],
                "apt_seq": seq,
                "coord_x": "",
                "coord_y": "",
                "coordinate_source": "unresolved",
                "query": reg.get("query", ""),
                "matched_address": "",
                "building_name": "",
            }
            reused_meta_records[seq] = {
                "apt_seq": seq,
                "juso_jibun": group["juso_jibun"],
                "transactions": group["transactions"],
                "status": "unresolved",
                "reason": reg.get("provenance", {}).get("unresolved_reason", "known_historical_unresolved"),
                "origin": "registry_reuse",
            }

    if changed_existing:
        summary = ", ".join(f"{item['apt_seq']}({'+'.join(item['reasons'])})" for item in changed_existing)
        raise RefreshBlockedError(
            "existing_complex_changed",
            f"Existing complex address or road fingerprint changed; manual review required: {summary}",
            items=changed_existing,
        )

    # 4. Query Kakao strictly for brand-new apt_seq complexes only
    new_seqs = sorted(seq for seq in groups.keys() if seq not in entries)
    kakao_calls = 0
    new_verified_entries = {}
    unresolved_new = []

    if new_seqs:
        if len(new_seqs) > max_kakao_queries:
            raise RefreshBlockedError(
                "new_complex_limit_exceeded",
                f"Found {len(new_seqs)} brand-new complexes exceeding --max-kakao-queries={max_kakao_queries}; manual review required",
                items=[{"apt_seq": seq, "reason": "exceeded_query_limit"} for seq in new_seqs],
            )
        resolved_kakao_key = kakao_key if kakao_key is not None else geo_mod.read_key(root / ".Renviron")
        kakao_fn = kakao_requester if kakao_requester is not None else geo_mod.request_address
        responses_dir = geo_run_dir / "responses"
        responses_dir.mkdir(parents=True, exist_ok=True)
        query_cache: dict[str, tuple[dict, str, str]] = {}

        for seq in new_seqs:
            group = groups[seq]
            road = latest_road.get(seq)
            if not road:
                unresolved_new.append({"apt_seq": seq, "reason": "no_archived_road"})
                continue
            query = road["query"]
            if query in query_cache:
                payload, resp_rel, resp_sha = query_cache[query]
            else:
                try:
                    payload = kakao_fn(query, resolved_kakao_key)
                except geo_mod.GeocodingError as error:
                    raise RefreshBlockedError("kakao_request_failed", f"Kakao geocoding failed for {seq}: {error}") from None
                kakao_calls += 1
                raw_bytes = (json.dumps(payload, ensure_ascii=False, indent=2) + "\n").encode("utf-8")
                resp_sha = hashlib.sha256(raw_bytes).hexdigest()
                resp_rel = f"responses/{resp_sha[:24]}.json"
                atomic_write_bytes(geo_run_dir / resp_rel, raw_bytes)
                query_cache[query] = (payload, resp_rel, resp_sha)
                if kakao_delay > 0:
                    time.sleep(kakao_delay)

            match, status = geo_mod.unique_match(payload, group, road)
            if not match or status != "verified":
                unresolved_new.append({"apt_seq": seq, "reason": status})
                continue

            reused_rows[seq] = {
                "price_juso.juso_jibun": group["juso_jibun"],
                "apt_seq": seq,
                "coord_x": repr(float(match["coord_x"])),
                "coord_y": repr(float(match["coord_y"])),
                "coordinate_source": "kakao_verified",
                "query": query,
                "matched_address": match["matched_address"],
                "building_name": match.get("building_name", ""),
            }
            reused_meta_records[seq] = {
                "apt_seq": seq,
                "juso_jibun": group["juso_jibun"],
                "transactions": group["transactions"],
                "status": "kakao_verified",
                "query": query,
                "response_path": resp_rel,
                "response_sha256": resp_sha,
                "origin": "automated_refresh",
            }
            obs = observed_roads.get(seq, [])
            new_verified_entries[seq] = {
                "apt_seq": seq,
                "juso_jibun": group["juso_jibun"],
                "dong_nm": group["dong_nm"],
                "jibun": group["jibun"],
                "apt_nm": group["apt_nm"],
                "status": "mapped",
                "coordinate_source": "kakao_verified",
                "coord_x": float(match["coord_x"]),
                "coord_y": float(match["coord_y"]),
                "query": query,
                "matched_address": match["matched_address"],
                "building_name": match.get("building_name", ""),
                "latest_road": road,
                "observed_roads": obs,
                "road_fingerprint": seed_mod.road_fingerprint(obs),
                "provenance": {
                    "origin": "automated_refresh",
                    "recorded_at_utc": now_utc(),
                    "response_sha256": resp_sha,
                },
            }

    if unresolved_new:
        summary = ", ".join(f"{item['apt_seq']}({item['reason']})" for item in unresolved_new)
        raise RefreshBlockedError(
            "new_complex_unresolved",
            f"Brand-new complex(es) failed strict Kakao exact match; manual review required: {summary}",
            items=unresolved_new,
        )

    # 5. Write coordinates.csv + coordinates.metadata.json
    ordered_rows = [reused_rows[seq] for seq in sorted(groups.keys())]
    coords_csv_bytes = geo_mod.csv_bytes(ordered_rows, geo_mod.FIELDS)
    coords_csv_path = geo_run_dir / "coordinates.csv"
    atomic_write_bytes(coords_csv_path, coords_csv_bytes)

    legacy_count = sum(1 for r in ordered_rows if r["coordinate_source"] == "legacy_cache")
    unresolved_count = sum(1 for r in ordered_rows if r["coordinate_source"] == "unresolved")
    verified_count = sum(
        1 for r in ordered_rows
        if r["coordinate_source"] in ("kakao_verified", "kakao_reviewed_road", "kakao_reviewed_parcel", "kakao_historical_parcel")
    )
    reviewed_count = sum(1 for r in ordered_rows if r["coordinate_source"] in REVIEWED_SOURCES)
    historical_count = sum(1 for r in ordered_rows if r["coordinate_source"] == "kakao_historical_parcel")

    coords_meta = {
        "status": "complete",
        "provider": "kakao_local_address",
        "completed_at_utc": now_utc(),
        "source": {
            "policy": registry.get("policy", geo_mod.POLICY),
            "transactions_md5": api_manifest["transactions_md5"],
            "legacy_coordinates_md5": registry.get("source_baseline", {}).get("legacy_coordinates_md5"),
        },
        "complexes": len(ordered_rows),
        "queried_complexes": len(new_seqs),
        "verified_complexes": verified_count,
        "legacy_complexes": legacy_count,
        "unresolved_complexes": unresolved_count,
        "reviewed_complexes": reviewed_count,
        "historical_complexes": historical_count,
        "coordinates_md5": hashlib.md5(coords_csv_bytes).hexdigest(),
        "coordinates_sha256": hashlib.sha256(coords_csv_bytes).hexdigest(),
        "records": reused_meta_records,
    }
    if reviewed_count > 0:
        baseline_review = registry.get("source_baseline", {}).get("review")
        if baseline_review:
            coords_meta["review"] = baseline_review

    write_json_atomic(geo_run_dir / "coordinates.metadata.json", coords_meta)
    write_json_atomic(geo_run_dir / "manifest.json", coords_meta)

    # 6. Build candidate snapshot via scripts/build-data.R
    run_rscript(
        rscript_bin,
        [
            str(root / "scripts" / "build-data.R"),
            str(api_run_dir / "transactions.csv"),
            str(coords_csv_path),
            str(candidate_rds),
        ],
        cwd=root,
        label="build_snapshot",
    )

    # 7. Gate candidate snapshot via scripts/check-static-refresh.R (against pre-update registry!)
    run_rscript(
        rscript_bin,
        [
            str(root / "scripts" / "check-static-refresh.R"),
            str(candidate_rds),
            str(registry_path),
            str(boundary_path),
            str(check_report_path),
        ],
        cwd=root,
        label="check_static_refresh",
    )
    check_report = json.loads(check_report_path.read_text(encoding="utf-8"))

    # 8. Stage static bundle via scripts/export-static.R
    if staged_dir.exists():
        shutil.rmtree(staged_dir)
    run_rscript(
        rscript_bin,
        [
            str(root / "scripts" / "export-static.R"),
            str(candidate_rds),
            str(staged_dir),
        ],
        cwd=root,
        label="export_static",
    )

    # 9. Atomic promotion of static output directory (manifest last) and registry persistence
    promoted_manifest = promote_static_directory(staged_dir, output_dir)

    registry_updated = False
    if new_verified_entries:
        updated_registry = json.loads(json.dumps(registry, ensure_ascii=False))
        for seq, entry in new_verified_entries.items():
            updated_registry["entries"][seq] = entry
        updated_registry["entries"] = dict(sorted(updated_registry["entries"].items()))
        updated_registry["updated_at_utc"] = now_utc()
        updated_registry["counts"] = summarize_registry(updated_registry)
        seed_mod.atomic_write_json(registry_path, updated_registry)
        registry_updated = True

    return {
        "mode": "execute",
        "status": "promoted",
        "requested_start": start_month,
        "requested_end": end_month,
        "kakao_calls": kakao_calls,
        "new_verified_apt_seqs": sorted(new_verified_entries.keys()),
        "registry_updated": registry_updated,
        "snapshot_file": promoted_manifest["file"],
        "snapshot_md5": digest_file(output_dir / promoted_manifest["file"], "md5"),
        "boundary_file": promoted_manifest["boundaryFile"],
        "check_summary": {
            "candidate_transactions": check_report["candidate_transactions"],
            "candidate_apartments": check_report["candidate_apartments"],
            "candidate_grids": check_report["candidate_grids"],
            "preserved_mapped_count": check_report["preserved_mapped_count"],
            "new_mapped_count": check_report["new_mapped_count"],
            "min_all_edge_distance_m": check_report["min_all_edge_distance_m"],
            "min_new_edge_distance_m": check_report["min_new_edge_distance_m"],
        },
    }


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--execute", action="store_true", help="Execute full refresh (default: plan-only, zero network)")
    parser.add_argument("--registry", type=Path, default=DEFAULT_REGISTRY, help="Coordinate registry JSON path")
    parser.add_argument("--output-directory", type=Path, default=DEFAULT_OUTPUT_DIR, help="Static data output directory")
    parser.add_argument("--boundary", type=Path, default=DEFAULT_BOUNDARY, help="Pinned Siheung city boundary GeoJSON")
    parser.add_argument("--start", default=DEFAULT_START_MONTH, help="Start month YYYYMM (default: 201301)")
    parser.add_argument("--end", help="End month YYYYMM (default: current KST month)")
    parser.add_argument("--work-dir", type=Path, help="Optional isolated working directory for run artifacts")
    parser.add_argument("--max-kakao-queries", type=int, default=100, help="Safety cap on new Kakao queries per run")
    parser.add_argument("--kakao-delay", type=float, default=0.25, help="Delay between live Kakao requests in seconds")
    parser.add_argument("--rscript", default="Rscript", help="Path to Rscript binary")
    args = parser.parse_args()

    result = run_refresh(
        execute=args.execute,
        registry_path=args.registry,
        output_dir=args.output_directory,
        boundary_path=args.boundary,
        start_month=args.start,
        end_month=args.end,
        work_dir=args.work_dir,
        max_kakao_queries=args.max_kakao_queries,
        kakao_delay=args.kakao_delay,
        rscript_bin=args.rscript,
        root=ROOT,
    )
    print(json.dumps(result, ensure_ascii=False, indent=2))


if __name__ == "__main__":
    try:
        main()
    except RefreshBlockedError as error:
        payload = {
            "status": "blocked",
            "code": error.code,
            "message": str(error),
            "items": error.items,
        }
        print(json.dumps(payload, ensure_ascii=False, indent=2), file=sys.stderr)
        sys.exit(2)
    except RefreshError as error:
        print(json.dumps({"status": "error", "message": str(error)}, ensure_ascii=False), file=sys.stderr)
        sys.exit(1)
    except KeyboardInterrupt:
        print("Refresh interrupted.", file=sys.stderr)
        sys.exit(130)
    except Exception:
        print("Refresh stopped due to an unexpected local error; no credential details were logged.", file=sys.stderr)
        sys.exit(1)
