"""Prepare an audited coordinate cache; never change the legacy CSV or publish automatically."""
from __future__ import annotations

import argparse
import csv
from datetime import datetime, timezone
import hashlib
import io
import json
import math
import os
from pathlib import Path
import re
import tempfile
import time
import urllib.error
import urllib.parse
import urllib.request
import xml.etree.ElementTree as ET

ROOT = Path(__file__).resolve().parents[1]
ENDPOINT = "https://dapi.kakao.com/v2/local/search/address.json"
POLICY = "siheung-city-code-road-and-parcel-exact-v1"
FIELDS = ["price_juso.juso_jibun", "apt_seq", "coord_x", "coord_y", "coordinate_source", "query", "matched_address", "building_name"]
ACCEPTED = {"verified": "kakao_verified", "reviewed_road": "kakao_reviewed_road",
            "reviewed_parcel": "kakao_reviewed_parcel", "historical_parcel": "kakao_historical_parcel"}


class GeocodingError(Exception):
    """Errors must not contain credentials or authenticated request details."""


def stamp():
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def digest(path, algorithm="md5"):
    return hashlib.new(algorithm, Path(path).read_bytes()).hexdigest()


def read_key(path=ROOT / ".Renviron"):
    value = os.environ.get("KAKAO_REST_API_KEY", "").strip()
    if not value and path.exists():
        for line in path.read_text(encoding="utf-8-sig").splitlines():
            match = re.fullmatch(r"\s*KAKAO_REST_API_KEY\s*=\s*(.*?)\s*", line)
            if match:
                value = match.group(1).strip()
                if value[:1] in ("'", '"'):
                    if len(value) < 2 or value[-1] != value[0]:
                        raise GeocodingError("Unclosed Kakao key quotes")
                    value = value[1:-1].strip()
    if not re.fullmatch(r"[A-Za-z0-9_-]{16,256}", value):
        raise GeocodingError("Configure KAKAO_REST_API_KEY in the local .Renviron")
    return value


def atomic_write(path, data):
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    descriptor, stage = tempfile.mkstemp(prefix=path.name + ".", dir=path.parent)
    try:
        with os.fdopen(descriptor, "wb") as stream:
            stream.write(data)
        os.replace(stage, path)
    finally:
        if os.path.exists(stage):
            os.unlink(stage)


def write_json(path, value):
    atomic_write(path, (json.dumps(value, ensure_ascii=False, indent=2) + "\n").encode("utf-8"))


def csv_bytes(rows, fields):
    stream = io.StringIO(newline="")
    writer = csv.DictWriter(stream, fieldnames=fields, lineterminator="\n")
    writer.writeheader()
    writer.writerows(rows)
    return stream.getvalue().encode("utf-8")


def read_csv(path):
    with Path(path).open(encoding="utf-8-sig", newline="") as stream:
        return list(csv.DictReader(stream))


def mapped(row):
    try:
        x, y = float(row["coord_x"]), float(row["coord_y"])
        return math.isfinite(x) and math.isfinite(y) and 126.65 <= x <= 126.90 and 37.28 <= y <= 37.50
    except (ValueError, KeyError, TypeError):
        return False


def parcel_parts(value):
    match = re.fullmatch(r"\s*(산)?\s*(\d+)(?:\s*-\s*(\d+))?\s*", value)
    if not match:
        return None
    return bool(match[1]), int(match[2]), int(match[3] or 0)


def road_address(item):
    name = (item.get("roadNm") or "").strip()
    main = (item.get("roadNmBonbun") or "").strip()
    sub = (item.get("roadNmBubun") or "0").strip()
    if not name or not main.isdigit() or not sub.isdigit() or int(main) <= 0:
        return None
    return {"name": name, "main": int(main), "sub": int(sub),
            "query": "경기도 시흥시 " + name + " " + str(int(main)) + ("-" + str(int(sub)) if int(sub) else "")}


def match_document(document, target, road):
    address = document.get("address") or {}
    road_result = document.get("road_address") or {}
    if (address.get("region_1depth_name") not in ("경기", "경기도") or
        address.get("region_2depth_name") != "시흥시" or
        not str(address.get("b_code", "")).startswith("41390") or
        address.get("region_3depth_name") != target["dong_nm"]):
        return None
    try:
        parcel = (address.get("mountain_yn") == "Y", int(address["main_address_no"]), int(address.get("sub_address_no") or 0))
        if parcel != parcel_parts(target["jibun"]):
            return None
        if (not road_result or road_result.get("region_2depth_name") != "시흥시" or
            road_result.get("road_name") != road["name"] or
            int(road_result["main_building_no"]) != road["main"] or
            int(road_result.get("sub_building_no") or 0) != road["sub"]):
            return None
        # Road-address coordinates locate the addressed building, not a broad parcel centroid.
        x, y = float(road_result["x"]), float(road_result["y"])
    except (ValueError, TypeError, KeyError):
        return None
    if not (math.isfinite(x) and math.isfinite(y) and 126.5 <= x <= 127 and 37.1 <= y <= 37.7):
        return None
    return {"coord_x": x, "coord_y": y, "matched_address": road_result["address_name"],
            "building_name": road_result.get("building_name", "")}


def unique_match(payload, target, road):
    if not payload.get("meta", {}).get("is_end", False):
        return None, "truncated_response"
    matches = [match_document(document, target, road) for document in payload.get("documents", [])]
    matches = [match for match in matches if match is not None]
    points = {(m["coord_x"], m["coord_y"]) for m in matches}
    if len(points) == 1:
        return matches[0], "verified"
    return None, "ambiguous" if points else "no_exact_match"


class NoRedirect(urllib.request.HTTPRedirectHandler):
    def redirect_request(self, *args, **kwargs):
        raise GeocodingError("Authenticated redirect refused")


def request_address(query, key):
    url = ENDPOINT + "?" + urllib.parse.urlencode(dict(query=query, analyze_type="exact", size=30))
    request = urllib.request.Request(url, headers={"Authorization": "KakaoAK " + key})
    for attempt in range(3):
        try:
            with urllib.request.build_opener(NoRedirect()).open(request, timeout=20) as response:
                raw = response.read(2_000_001)
            if len(raw) > 2_000_000:
                raise GeocodingError("Geocoding response exceeded size limit")
            if key.encode("ascii") in raw:
                raise GeocodingError("Unexpected credential echo; response rejected")
            payload = json.loads(raw)
            if not isinstance(payload, dict) or not isinstance(payload.get("documents"), list) or not isinstance(payload.get("meta"), dict):
                raise GeocodingError("Geocoding response schema changed")
            return payload
        except urllib.error.HTTPError as error:
            if error.code not in (408, 429, 500, 502, 503, 504) or attempt == 2:
                raise GeocodingError(f"Kakao HTTP status {error.code}; request details omitted") from None
        except (urllib.error.URLError, TimeoutError, OSError, json.JSONDecodeError):
            if attempt == 2:
                raise GeocodingError("Kakao connection or response parsing failed") from None
        time.sleep(2 ** attempt)
    raise GeocodingError("Geocoding attempts exhausted")


def load_sources(root=ROOT):
    api_root = (root / "data/api").resolve()
    pointer = json.loads((api_root / "current.json").read_text(encoding="utf-8"))
    run = (api_root / pointer["run_directory"]).resolve()
    if not run.is_relative_to(api_root):
        raise GeocodingError("API pointer outside its data directory")
    transactions = run / "transactions.csv"
    manifest = json.loads((run / "manifest.json").read_text(encoding="utf-8"))
    if manifest.get("status") != "complete" or digest(transactions) != pointer["transactions_md5"]:
        raise GeocodingError("API source is incomplete or checksum mismatch")
    rows = read_csv(transactions)
    if len(rows) != manifest["active_rows"]:
        raise GeocodingError("API row count mismatch")
    groups = {}
    for row in rows:
        seq = row["apt_seq"]
        if not seq or row.get("api_cdeal_type", "").strip() in ("O", "Y", "1", "TRUE"):
            raise GeocodingError("Invalid apartment ID or cancellation in active source")
        group = groups.setdefault(seq, dict(row, transactions=0))
        if (group["juso_jibun"], group["dong_nm"], group["jibun"]) != (row["juso_jibun"], row["dong_nm"], row["jibun"]):
            raise GeocodingError("Apartment ID spans inconsistent addresses; manual review required")
        group["transactions"] += 1
    legacy_path = root / "아파트위도경도할당.csv"
    legacy = read_csv(legacy_path)
    cache = {row["price_juso.juso_jibun"]: row for row in legacy}
    if len(cache) != len(legacy):
        raise GeocodingError("Duplicate legacy coordinate IDs")
    # Latest archived non-cancelled road address for each active MOLIT apartment ID.
    roads = {}
    for month in sorted(manifest["monthly"], reverse=True):
        for page in manifest["monthly"][month]["raw_pages"]:
            path = (run / page["path"]).resolve()
            if not path.is_relative_to(run) or digest(path, "sha256") != page["sha256"]:
                raise GeocodingError("Archived road-address XML checksum mismatch")
            for element in ET.parse(path).findall(".//item"):
                item = {child.tag: (child.text or "").strip() for child in element}
                seq = item.get("aptSeq")
                if seq not in groups or item.get("sggCd") != "41390" or item.get("cdealType") in ("O", "Y", "1", "TRUE") or item.get("cdealDay", "") not in ("", "-", "null"):
                    continue
                road = road_address(item)
                if road:
                    date = tuple(int(item[k]) for k in ("dealYear", "dealMonth", "dealDay"))
                    if seq not in roads or date > roads[seq]["date"]:
                        roads[seq] = dict(road, date=date, xml_path=page["path"], xml_sha256=page["sha256"])
    return groups, cache, roads, dict(transactions_path=str(transactions.relative_to(root)).replace("\\", "/"),
        transactions_md5=digest(transactions), legacy_coordinates_md5=digest(legacy_path), policy=POLICY)


def apply_reviews(manifest, run_dir, groups, roads, review_file, root=ROOT):
    reviews = json.loads(review_file.read_text(encoding="utf-8"))
    if reviews["transactions_md5"] != manifest["source"]["transactions_md5"]:
        raise GeocodingError("Address review belongs to another transaction source")
    report = (root / reviews["report"]).resolve()
    if not report.is_relative_to(root.resolve()) or not report.exists():
        raise GeocodingError("Missing independent address-review report")
    evidence = run_dir / "review-evidence.md"
    if not evidence.exists():
        atomic_write(evidence, report.read_bytes())
    for review in reviews["approvals"]:
        seq = review["apt_seq"]
        record = manifest["records"].get(seq)
        if not record or seq not in groups or record["state"] == "verified" or not review.get("reason"):
            raise GeocodingError("Review cannot replace an exact match or unknown apartment")
        saved = next((s for s in record["responses"] if s["path"] == review["response_path"]), None)
        path = (run_dir / review["response_path"]).resolve()
        if not saved or not path.is_relative_to(run_dir.resolve()) or digest(path, "sha256") != saved["sha256"]:
            raise GeocodingError("Reviewed response does not match the saved apartment response")
        payload = json.loads(path.read_text(encoding="utf-8"))
        index = review["document_index"]
        if not isinstance(index, int) or index < 0 or index >= len(payload["result"]["documents"]):
            raise GeocodingError("Reviewed document index is invalid")
        document = payload["result"]["documents"][index]
        address = document.get("address") or {}
        road = document.get("road_address") or {}
        target = groups[seq]
        if (address.get("region_1depth_name") not in ("경기", "경기도") or address.get("region_2depth_name") != "시흥시" or
            not str(address.get("b_code", "")).startswith("41390") or address.get("region_3depth_name") != target["dong_nm"]):
            raise GeocodingError("Reviewed result has a different city or legal dong")
        basis = review["basis"]
        if basis == "road":
            expected = roads[seq]
            valid = (road.get("region_2depth_name") == "시흥시" and road.get("road_name") == expected["name"] and
                     int(road.get("main_building_no") or 0) == expected["main"] and int(road.get("sub_building_no") or 0) == expected["sub"])
        elif basis in ("parcel", "historical_parcel"):
            valid = (address.get("mountain_yn") == "Y", int(address.get("main_address_no") or 0), int(address.get("sub_address_no") or 0)) == parcel_parts(target["jibun"])
            if basis == "historical_parcel":
                valid = valid and not road
        else:
            raise GeocodingError("Unknown review matching basis")
        if basis != "historical_parcel":
            valid = valid and bool(review.get("building_name")) and road.get("building_name") == review["building_name"]
        position = address if basis == "historical_parcel" else road
        accepted = dict(coord_x=float(position.get("x", "nan")), coord_y=float(position.get("y", "nan")))
        if not valid or not mapped(accepted):
            raise GeocodingError("Reviewed result fails the explicit address or coordinate constraints")
        record.update(accepted, state="historical_parcel" if basis == "historical_parcel" else "reviewed_" + basis,
                      query=payload["query"], matched_address=position["address_name"],
                      building_name=road.get("building_name", ""), review=review)
    manifest["review"] = dict(policy="independently-reviewed-road-or-parcel-v1", approvals=len(reviews["approvals"]),
                              file_sha256=digest(review_file, "sha256"), evidence_path="review-evidence.md", evidence_sha256=digest(evidence, "sha256"))


def run_geocoding(run_dir, execute=False, root=ROOT, review_file=None):
    groups, cache, roads, source = load_sources(root)
    targets = {seq: item for seq, item in groups.items() if not mapped(cache.get(item["juso_jibun"], {}))}
    run_dir.mkdir(parents=True, exist_ok=True)
    manifest_path = run_dir / "manifest.json"
    if manifest_path.exists():
        manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
        if manifest["source"] != source:
            raise GeocodingError("Resume inputs or matching policy changed")
    else:
        manifest = dict(status="planned", provider="kakao_local_address", source=source, started_at_utc=stamp(), records={})
    print(json.dumps(dict(complexes=len(groups), targets=len(targets), affected_rows=sum(t["transactions"] for t in targets.values()),
                          with_archived_road=sum(seq in roads for seq in targets), execute=execute)), flush=True)
    if not execute:
        write_json(manifest_path, manifest)
        return manifest
    key = read_key(root / ".Renviron")
    if review_file:
        apply_reviews(manifest, run_dir, groups, roads, review_file, root)
    manifest["status"] = "running"
    write_json(manifest_path, manifest)
    for number, (seq, target) in enumerate(sorted(targets.items()), 1):
        previous = manifest["records"].get(seq)
        if previous:
            for saved in previous.get("responses", []):
                path = (run_dir / saved["path"]).resolve()
                if not path.is_relative_to(run_dir.resolve()) or digest(path, "sha256") != saved["sha256"]:
                    raise GeocodingError("Saved geocoding response checksum mismatch")
            continue
        road = roads.get(seq)
        record = dict(apt_seq=seq, apt_id=target["juso_jibun"], transactions=target["transactions"],
                      state="missing_archived_road", responses=[])
        if road:
            record["road_source"] = road
            queries = [road["query"], "경기도 시흥시 " + target["dong_nm"] + " " + target["jibun"]]
            for query in queries:
                payload = request_address(query, key)
                response_path = Path("responses") / (hashlib.sha256((seq + "\0" + query).encode()).hexdigest()[:24] + ".json")
                write_json(run_dir / response_path, dict(query=query, result=payload))
                record["responses"].append(dict(path=response_path.as_posix(), sha256=digest(run_dir / response_path, "sha256")))
                accepted, record["state"] = unique_match(payload, target, road)
                if accepted:
                    record.update(accepted, query=query)
                    break
                time.sleep(0.3)
        manifest["records"][seq] = record
        write_json(manifest_path, manifest)
        if number % 20 == 0 or number == len(targets):
            print(json.dumps(dict(processed=number, total=len(targets), verified=sum(r["state"] in ACCEPTED for r in manifest["records"].values()))), flush=True)
        time.sleep(0.3)
    coordinates = []
    for seq, target in sorted(groups.items()):
        row = dict(zip(FIELDS, [target["juso_jibun"], seq, "", "", "unresolved", "", "", ""]))
        if seq not in targets:
            old = cache[target["juso_jibun"]]
            row.update(coord_x=old["coord_x"], coord_y=old["coord_y"], coordinate_source="legacy_cache")
        else:
            record = manifest["records"][seq]
            if record["state"] in ACCEPTED:
                row.update({k: record[k] for k in ["coord_x", "coord_y", "query", "matched_address", "building_name"]})
                row["coordinate_source"] = ACCEPTED[record["state"]]
        coordinates.append(row)
    atomic_write(run_dir / "coordinates.csv", csv_bytes(coordinates, FIELDS))
    manifest.update(status="complete", completed_at_utc=stamp(), complexes=len(groups), queried_complexes=len(targets),
        verified_complexes=sum(r["coordinate_source"] in ACCEPTED.values() for r in coordinates),
        reviewed_complexes=sum(r["coordinate_source"] in ("kakao_reviewed_road", "kakao_reviewed_parcel", "kakao_historical_parcel") for r in coordinates),
        historical_complexes=sum(r["coordinate_source"] == "kakao_historical_parcel" for r in coordinates),
        legacy_complexes=sum(r["coordinate_source"] == "legacy_cache" for r in coordinates),
        unresolved_complexes=sum(r["coordinate_source"] == "unresolved" for r in coordinates),
        coordinates_md5=digest(run_dir / "coordinates.csv"), coordinates_sha256=digest(run_dir / "coordinates.csv", "sha256"))
    write_json(manifest_path, manifest)
    write_json(run_dir / "coordinates.metadata.json", manifest)
    print(json.dumps({k:manifest[k] for k in ["status", "verified_complexes", "legacy_complexes", "unresolved_complexes", "coordinates_md5"]}), flush=True)
    return manifest


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--execute", action="store_true", help="Perform bounded Kakao lookups; default only plans the run")
    parser.add_argument("--review-file", type=Path, help="Apply explicit independently reviewed saved-response exceptions")
    parser.add_argument("--run-dir", type=Path, default=ROOT / "data/geocoding" / datetime.now(timezone.utc).strftime("refresh-%Y%m%dT%H%M%SZ"))
    args = parser.parse_args()
    try:
        directory = args.run_dir.resolve()
        if not directory.is_relative_to((ROOT / "data/geocoding").resolve()):
            raise GeocodingError("Geocoding runs must stay inside data/geocoding")
        if args.review_file and (not args.execute or not args.review_file.resolve().is_relative_to(ROOT)):
            raise GeocodingError("Reviews require --execute and a file inside the project")
        run_geocoding(directory, args.execute, review_file=args.review_file)
    except GeocodingError as error:
        print(str(error), file=__import__("sys").stderr)
        raise SystemExit(1) from None


if __name__ == "__main__":
    main()
