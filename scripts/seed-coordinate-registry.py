"""Seed the committed automation coordinate registry from audited local runs.

Reads the current audited API collection and geocoding cache (read-only) and
writes automation/coordinate-registry.json containing public-safe coordinate
provenance, exact address identity, and canonical archived road-address
fingerprints for all complexes. Never embeds credentials, authenticated URLs,
or local filesystem paths.
"""
from __future__ import annotations

import argparse
import csv
from datetime import datetime, timezone
import hashlib
import importlib.util
import json
import math
import os
from pathlib import Path
import re
import sys
import tempfile
import xml.etree.ElementTree as ET

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_OUTPUT = ROOT / "automation" / "coordinate-registry.json"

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
FORBIDDEN_PATTERNS = (
    re.compile(r"(?i)servicekey\s*="),
    re.compile(r"(?i)kakaoak\s+"),
    re.compile(r"(?i)data_go_kr_service_key\s*="),
    re.compile(r"(?i)kakao_rest_api_key\s*="),
    re.compile(r"https?://"),
    re.compile(r"[A-Za-z]:\\"),
    re.compile(r"[A-Za-z]:/"),
    re.compile(r"/Users/"),
    re.compile(r"/home/"),
)


class RegistrySeedError(Exception):
    """Sanitized error for registry seeding."""


def now_utc() -> str:
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def load_module(path: Path, name: str):
    spec = importlib.util.spec_from_file_location(name, str(path))
    if spec is None or spec.loader is None:
        raise RegistrySeedError(f"Unable to load helper module: {path.name}")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def digest_file(path: Path, algorithm: str = "md5") -> str:
    return hashlib.new(algorithm, Path(path).read_bytes()).hexdigest()


def canonical_road_list(roads: set[tuple[str, int, int]]) -> list[dict]:
    items = []
    for name, main, sub in sorted(roads):
        query = f"경기도 시흥시 {name} {main}" + (f"-{sub}" if sub else "")
        items.append({"name": name, "main": main, "sub": sub, "query": query})
    return items


def road_fingerprint(observed_roads: list[dict]) -> str:
    payload = json.dumps(observed_roads, ensure_ascii=False, separators=(",", ":"), sort_keys=True)
    return hashlib.sha256(payload.encode("utf-8")).hexdigest()


def assert_public_safe_text(text: str) -> None:
    for pattern in FORBIDDEN_PATTERNS:
        if pattern.search(text):
            raise RegistrySeedError(f"Refusing to write registry: forbidden pattern matched ({pattern.pattern})")


def atomic_write_json(path: Path, value: dict) -> None:
    rendered = json.dumps(value, ensure_ascii=False, indent=2) + "\n"
    assert_public_safe_text(rendered)
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp = tempfile.mkstemp(prefix=path.name + ".", dir=path.parent)
    try:
        with os.fdopen(fd, "wb") as stream:
            stream.write(rendered.encode("utf-8"))
        os.replace(tmp, path)
    finally:
        if os.path.exists(tmp):
            os.unlink(tmp)


def extract_api_complexes_and_roads(api_run_dir: Path, geo_mod) -> tuple[dict, dict, dict, dict]:
    """Read verified transactions.csv and archived XML pages for an API run."""
    api_run_dir = Path(api_run_dir).resolve()
    manifest_path = api_run_dir / "manifest.json"
    tx_path = api_run_dir / "transactions.csv"
    if not manifest_path.exists() or not tx_path.exists():
        raise RegistrySeedError("API run directory is missing manifest.json or transactions.csv")
    manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
    if manifest.get("status") != "complete":
        raise RegistrySeedError("API run manifest is not complete")
    tx_md5 = digest_file(tx_path, "md5")
    if tx_md5 != manifest.get("transactions_md5"):
        raise RegistrySeedError("API transactions.csv checksum mismatch against manifest")

    with tx_path.open(encoding="utf-8-sig", newline="") as stream:
        rows = list(csv.DictReader(stream))
    if len(rows) != manifest.get("active_rows"):
        raise RegistrySeedError("API transactions.csv active_rows mismatch")

    groups: dict[str, dict] = {}
    for row in rows:
        seq = (row.get("apt_seq") or "").strip()
        if not seq:
            raise RegistrySeedError("Blank apt_seq encountered in active transactions")
        if (row.get("api_cdeal_type") or "").strip().upper() in ("O", "Y", "1", "TRUE"):
            raise RegistrySeedError(f"Cancelled transaction found in active CSV for {seq}")
        if (row.get("api_cdeal_day") or "").strip() not in ("", "-", "null"):
            raise RegistrySeedError(f"Cancelled transaction date found in active CSV for {seq}")
        identity = (row["juso_jibun"], row["dong_nm"], row["jibun"])
        existing = groups.get(seq)
        if existing is None:
            groups[seq] = {
                "apt_seq": seq,
                "juso_jibun": row["juso_jibun"],
                "dong_nm": row["dong_nm"],
                "jibun": row["jibun"],
                "apt_nm": row["apt_nm"],
                "transactions": 1,
            }
        else:
            if (existing["juso_jibun"], existing["dong_nm"], existing["jibun"]) != identity:
                raise RegistrySeedError(f"apt_seq {seq} spans inconsistent addresses in API run")
            existing["transactions"] += 1

    observed_sets: dict[str, set[tuple[str, int, int]]] = {seq: set() for seq in groups}
    latest_road: dict[str, dict] = {}
    latest_date: dict[str, tuple[int, int, int]] = {}

    for month in sorted(manifest.get("monthly", {}).keys(), reverse=True):
        for page in manifest["monthly"][month].get("raw_pages", []):
            xml_path = (api_run_dir / page["path"]).resolve()
            if not xml_path.is_relative_to(api_run_dir):
                raise RegistrySeedError("Archived XML path escapes API run directory")
            if not xml_path.exists() or digest_file(xml_path, "sha256") != page["sha256"]:
                raise RegistrySeedError(f"Archived XML checksum mismatch for {page['path']}")
            for element in ET.parse(xml_path).findall(".//item"):
                item = {child.tag: (child.text or "").strip() for child in element}
                seq = item.get("aptSeq")
                if seq not in groups or item.get("sggCd") != "41390":
                    continue
                if item.get("cdealType", "").upper() in ("O", "Y", "1", "TRUE") or item.get("cdealDay", "") not in ("", "-", "null"):
                    continue
                road = geo_mod.road_address(item)
                if not road:
                    continue
                road_key = (road["name"], road["main"], road["sub"])
                observed_sets[seq].add(road_key)
                deal_date = (int(item["dealYear"]), int(item["dealMonth"]), int(item["dealDay"]))
                prev_date = latest_date.get(seq)
                if prev_date is None or deal_date > prev_date or (
                    deal_date == prev_date
                    and road_key < (latest_road[seq]["name"], latest_road[seq]["main"], latest_road[seq]["sub"])
                ):
                    latest_date[seq] = deal_date
                    latest_road[seq] = {
                        "name": road["name"],
                        "main": road["main"],
                        "sub": road["sub"],
                        "query": road["query"],
                    }

    observed_roads = {seq: canonical_road_list(observed_sets[seq]) for seq in groups}
    return groups, latest_road, observed_roads, manifest


def resolve_pointer_dir(base_dir: Path, pointer_name: str = "current.json") -> tuple[Path, dict]:
    pointer_path = base_dir / pointer_name
    if not pointer_path.exists():
        raise RegistrySeedError(f"Missing pointer file: {pointer_path.name}")
    pointer = json.loads(pointer_path.read_text(encoding="utf-8"))
    run_dir = (base_dir / pointer["run_directory"]).resolve()
    if not run_dir.is_relative_to(base_dir.resolve()):
        raise RegistrySeedError("Pointer escapes its data directory")
    return run_dir, pointer


def build_registry(api_run_dir: Path, geo_run_dir: Path, root: Path = ROOT) -> dict:
    geo_mod = load_module(root / "scripts" / "geocode-addresses.py", "geocode_addresses_seed")
    groups, latest_road, observed_roads, api_manifest = extract_api_complexes_and_roads(api_run_dir, geo_mod)

    geo_run_dir = Path(geo_run_dir).resolve()
    coords_path = geo_run_dir / "coordinates.csv"
    meta_path = geo_run_dir / "coordinates.metadata.json"
    if not coords_path.exists() or not meta_path.exists():
        raise RegistrySeedError("Geocoding run directory is missing coordinates.csv or coordinates.metadata.json")

    geo_meta = json.loads(meta_path.read_text(encoding="utf-8"))
    if geo_meta.get("status") != "complete" or geo_meta.get("provider") != "kakao_local_address":
        raise RegistrySeedError("Geocoding metadata is incomplete or unexpected provider")
    coords_md5 = digest_file(coords_path, "md5")
    if coords_md5 != geo_meta.get("coordinates_md5"):
        raise RegistrySeedError("coordinates.csv MD5 mismatch against coordinates.metadata.json")
    if geo_meta.get("source", {}).get("transactions_md5") != api_manifest["transactions_md5"]:
        raise RegistrySeedError("Geocoding transactions_md5 does not match API run transactions_md5")

    review_lookup = {}
    review_report = None
    review_file = geo_run_dir / "review-overrides.json"
    if review_file.exists():
        review_data = json.loads(review_file.read_text(encoding="utf-8"))
        review_report = review_data.get("report")
        for item in review_data.get("approvals", []):
            review_lookup[item["apt_seq"]] = {
                "basis": item.get("basis", ""),
                "reason": item.get("reason", ""),
                "building_name": item.get("building_name", ""),
            }

    with coords_path.open(encoding="utf-8-sig", newline="") as stream:
        coord_rows = list(csv.DictReader(stream))
    if len(coord_rows) != len(groups):
        raise RegistrySeedError(f"Coordinate row count ({len(coord_rows)}) differs from API complex count ({len(groups)})")

    records_meta = geo_meta.get("records", {})
    timestamp = now_utc()
    entries = {}
    source_counts: dict[str, int] = {}

    for row in sorted(coord_rows, key=lambda r: r["apt_seq"]):
        seq = (row.get("apt_seq") or "").strip()
        if seq not in groups:
            raise RegistrySeedError(f"Coordinate row {seq} not found in API complexes")
        if seq in entries:
            raise RegistrySeedError(f"Duplicate apt_seq {seq} in coordinates.csv")
        group = groups[seq]
        if row.get("price_juso.juso_jibun") != group["juso_jibun"]:
            raise RegistrySeedError(f"Address mismatch between API and coordinates.csv for {seq}")

        source = (row.get("coordinate_source") or "").strip()
        if source not in MAPPED_SOURCES and source != "unresolved":
            raise RegistrySeedError(f"Unsupported coordinate_source '{source}' for {seq}")
        source_counts[source] = source_counts.get(source, 0) + 1

        obs = observed_roads.get(seq, [])
        fp = road_fingerprint(obs)
        rec = records_meta.get(seq, {})
        provenance = {
            "origin": "baseline_seed",
            "recorded_at_utc": geo_meta.get("completed_at_utc", timestamp),
        }
        if rec.get("response_sha256"):
            provenance["response_sha256"] = rec["response_sha256"]

        if source == "unresolved":
            status = "known_historical_unresolved"
            coord_x = None
            coord_y = None
            if rec.get("reason"):
                provenance["unresolved_reason"] = rec["reason"]
        else:
            status = "mapped"
            try:
                coord_x = float(row["coord_x"])
                coord_y = float(row["coord_y"])
            except (ValueError, TypeError):
                raise RegistrySeedError(f"Non-numeric coordinates for mapped complex {seq}") from None
            if not (math.isfinite(coord_x) and math.isfinite(coord_y)):
                raise RegistrySeedError(f"Non-finite coordinates for mapped complex {seq}")
            if source in REVIEWED_SOURCES:
                rev = review_lookup.get(seq)
                if not rev:
                    raise RegistrySeedError(f"Missing review approval record for {seq}")
                provenance["review_basis"] = rev["basis"]
                provenance["review_reason"] = rev["reason"]
                if review_report:
                    provenance["review_report"] = review_report

        entries[seq] = {
            "apt_seq": seq,
            "juso_jibun": group["juso_jibun"],
            "dong_nm": group["dong_nm"],
            "jibun": group["jibun"],
            "apt_nm": group["apt_nm"],
            "status": status,
            "coordinate_source": source,
            "coord_x": coord_x,
            "coord_y": coord_y,
            "query": row.get("query", ""),
            "matched_address": row.get("matched_address", ""),
            "building_name": row.get("building_name", ""),
            "latest_road": latest_road.get(seq),
            "observed_roads": obs,
            "road_fingerprint": fp,
            "provenance": provenance,
        }

    if set(entries.keys()) != set(groups.keys()):
        raise RegistrySeedError("Seeded entries do not match API complex keys")

    review_summary = None
    if geo_meta.get("review"):
        review_summary = {
            "policy": geo_meta["review"].get("policy"),
            "approvals": geo_meta["review"].get("approvals"),
            "file_sha256": geo_meta["review"].get("file_sha256"),
            "evidence_sha256": geo_meta["review"].get("evidence_sha256"),
        }
        if review_report:
            review_summary["report"] = review_report

    mapped_count = sum(1 for e in entries.values() if e["status"] == "mapped")
    unresolved_count = sum(1 for e in entries.values() if e["status"] == "known_historical_unresolved")

    return {
        "schema_version": 1,
        "policy": geo_meta.get("source", {}).get("policy", geo_mod.POLICY),
        "seeded_at_utc": timestamp,
        "updated_at_utc": timestamp,
        "source_baseline": {
            "api_run": api_run_dir.name,
            "geocoding_run": geo_run_dir.name,
            "transactions_md5": api_manifest["transactions_md5"],
            "coordinates_md5": coords_md5,
            "legacy_coordinates_md5": geo_meta.get("source", {}).get("legacy_coordinates_md5"),
            "review": review_summary,
        },
        "counts": {
            "total": len(entries),
            "mapped": mapped_count,
            "known_historical_unresolved": unresolved_count,
            "by_source": dict(sorted(source_counts.items())),
        },
        "entries": entries,
    }


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--api-dir", type=Path, help="Audited API run directory (default: data/api/current.json target)")
    parser.add_argument("--geocoding-dir", type=Path, help="Audited geocoding run directory (default: data/geocoding/current.json target)")
    parser.add_argument("--output", type=Path, default=DEFAULT_OUTPUT, help="Output registry JSON path")
    args = parser.parse_args()

    api_dir = args.api_dir.resolve() if args.api_dir else resolve_pointer_dir(ROOT / "data" / "api")[0]
    geo_dir = args.geocoding_dir.resolve() if args.geocoding_dir else resolve_pointer_dir(ROOT / "data" / "geocoding")[0]

    registry = build_registry(api_dir, geo_dir, root=ROOT)
    atomic_write_json(args.output.resolve(), registry)
    counts = registry["counts"]
    print(
        f"SEEDED registry={args.output} total={counts['total']} mapped={counts['mapped']} "
        f"known_historical_unresolved={counts['known_historical_unresolved']} sources={counts['by_source']}"
    )


if __name__ == "__main__":
    try:
        main()
    except RegistrySeedError as error:
        print("Registry seed stopped: " + str(error), file=sys.stderr)
        sys.exit(1)
    except Exception:
        print("Registry seed failed due to an unexpected local error.", file=sys.stderr)
        sys.exit(1)
