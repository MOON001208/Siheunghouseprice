"""Collect MOLIT monthly apartment sales using only the Python standard library.

The Shiny runtime remains R-only. Credentials and authenticated URLs are never
written to logs, manifests, or raw-response archives.
"""
from __future__ import annotations

import argparse
import csv
import hashlib
import io
import json
import math
import os
from pathlib import Path
import re
import sys
import tempfile
import time
from datetime import date, datetime, timedelta, timezone
import urllib.error
import urllib.parse
import urllib.request
import xml.etree.ElementTree as ET

ROOT = Path(__file__).resolve().parents[1]
ENDPOINT = "https://apis.data.go.kr/1613000/RTMSDataSvcAptTradeDev/getRTMSDataSvcAptTradeDev"
API_NAME = "RTMSDataSvcAptTradeDev"
REGION = "41390"
KST = timezone(timedelta(hours=9))
FIELDS = ["year", "month", "day", "ymd", "ym", "price", "dong_nm", "jibun",
          "con_year", "apt_nm", "area", "floor", "juso_jibun", "apt_seq",
          "api_cdeal_type", "api_cdeal_day", "api_dealing_type", "api_registration_date"]


class CollectionError(Exception):
    """Messages must be safe for logs; never wrap request exception text."""


def now_utc():
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def read_key(path=ROOT / ".Renviron"):
    key = os.environ.get("DATA_GO_KR_SERVICE_KEY", "").strip()
    if not key and path.exists():
        for line in path.read_text(encoding="utf-8-sig").splitlines():
            match = re.fullmatch(r'\s*DATA_GO_KR_SERVICE_KEY\s*=\s*(.*?)\s*', line)
            if match:
                value = match.group(1)
                if value[:1] in ('"', "'"):
                    if len(value) < 2 or value[-1] != value[0]:
                        raise CollectionError("Unclosed service-key quotes in .Renviron")
                    value = value[1:-1]
                key = value.strip()
    # Accept either portal representation, then let urlencode encode exactly once.
    key = urllib.parse.unquote(key)
    if not key or not re.fullmatch(r"[A-Za-z0-9+/=]+", key):
        raise CollectionError("Configure DATA_GO_KR_SERVICE_KEY with the portal service key")
    return key


def month_range(start, end):
    for value in (start, end):
        if not re.fullmatch(r"20\d{2}(0[1-9]|1[0-2])", value):
            raise CollectionError("Months must be valid YYYYMM values")
    if start > end:
        raise CollectionError("Start month must not follow end month")
    year, month = int(start[:4]), int(start[4:])
    months = []
    while f"{year:04d}{month:02d}" <= end:
        months.append(f"{year:04d}{month:02d}")
        year, month = (year + 1, 1) if month == 12 else (year, month + 1)
    return months


def atomic_write(path, data):
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    handle, temporary = tempfile.mkstemp(prefix=path.name + ".", dir=path.parent)
    try:
        with os.fdopen(handle, "wb") as stream:
            stream.write(data)
        os.replace(temporary, path)
    finally:
        if os.path.exists(temporary):
            os.unlink(temporary)


def write_json(path, value):
    atomic_write(path, (json.dumps(value, ensure_ascii=False, indent=2) + "\n").encode("utf-8"))


def csv_bytes(rows):
    stream = io.StringIO(newline="")
    writer = csv.DictWriter(stream, fieldnames=FIELDS, lineterminator="\n")
    writer.writeheader()
    writer.writerows(rows)
    return stream.getvalue().encode("utf-8")


class NoRedirect(urllib.request.HTTPRedirectHandler):
    def redirect_request(self, *args, **kwargs):
        raise CollectionError("API redirected unexpectedly; authenticated redirect refused")


def request_page(key, month, page, page_size=1000, attempts=3):
    query = urllib.parse.urlencode(dict(serviceKey=key, LAWD_CD=REGION,
                                       DEAL_YMD=month, pageNo=page, numOfRows=page_size))
    opener = urllib.request.build_opener(NoRedirect())
    for attempt in range(attempts):
        try:
            with opener.open(ENDPOINT + "?" + query, timeout=30) as response:
                payload = response.read(20_000_001)
            if len(payload) > 20_000_000:
                raise CollectionError("API response exceeded size limit")
            # Successful archives are also scrubbed if the service echoes its key.
            for representation in (key, urllib.parse.quote(key, safe="")):
                payload = payload.replace(representation.encode(), b"[REDACTED]")
            return payload
        except urllib.error.HTTPError as error:
            if error.code not in (408, 429, 500, 502, 503, 504) or attempt == attempts - 1:
                raise CollectionError(f"API HTTP status {error.code}; month={month} page={page}") from None
        except (urllib.error.URLError, TimeoutError, OSError):
            if attempt == attempts - 1:
                raise CollectionError(f"API connection failed; month={month} page={page}") from None
        time.sleep(min(2 ** attempt, 5))
    raise CollectionError("API request attempts exhausted")


def parse_page(payload, expected_page):
    try:
        document = ET.fromstring(payload)
    except ET.ParseError:
        raise CollectionError("API returned invalid XML") from None
    code = document.findtext(".//header/resultCode") or document.findtext(".//returnReasonCode")
    if code not in ("000", "00", "0"):
        safe = code if code and re.fullmatch(r"[A-Z0-9_-]{1,40}", code) else "unknown"
        raise CollectionError(f"API service result code {safe}; check API approval/key/quota")
    try:
        total = int(document.findtext(".//body/totalCount"))
        actual_page = int(document.findtext(".//body/pageNo"))
    except (ValueError, TypeError):
        raise CollectionError("Missing or invalid API pagination metadata") from None
    if total < 0 or actual_page != expected_page:
        raise CollectionError("Inconsistent API pagination metadata")
    rows = [{child.tag: (child.text or "").strip() for child in item}
            for item in document.findall(".//body/items/item")]
    return total, rows


def is_cancelled(row):
    if not {"cdealType", "cdealDay"}.issubset(row):
        raise CollectionError("API cancellation fields missing; schema needs review")
    flag = row["cdealType"].strip().upper()
    cancellation_day = row["cdealDay"].strip()
    if flag not in ("", "-", "N", "0", "O", "Y", "1", "TRUE", "FALSE"):
        raise CollectionError("Unknown API cancellation flag; refusing silent classification")
    return flag in ("O", "Y", "1", "TRUE") or cancellation_day not in ("", "-", "null")


def normalize(row, month):
    required = ("dealYear", "dealMonth", "dealDay", "dealAmount", "umdNm", "aptNm",
                "jibun", "excluUseAr", "floor", "buildYear", "sggCd")
    if any(field not in row for field in required):
        raise CollectionError("API transaction schema changed; required fields missing")
    try:
        year, mon, day = (int(row[field]) for field in ("dealYear", "dealMonth", "dealDay"))
        contract = date(year, mon, day)
        price = float(row["dealAmount"].replace(",", "").replace(" ", ""))
        area = float(row["excluUseAr"])
        floor, built = int(row["floor"]), int(row["buildYear"])
    except (ValueError, TypeError):
        raise CollectionError(f"Invalid API date/numeric fields in month {month}") from None
    if contract.strftime("%Y%m") != month or row["sggCd"] != REGION:
        raise CollectionError("API returned a different contract month or region")
    if not math.isfinite(price) or not math.isfinite(area) or price <= 0 or area <= 0:
        raise CollectionError("Invalid API price or area")
    dong, jibun, apartment = (row[field].strip() for field in ("umdNm", "jibun", "aptNm"))
    return dict(zip(FIELDS, [year, mon, day, contract.isoformat(), f"{year:04d}-{mon:02d}-01",
        price, dong, jibun, built, apartment, area, floor, dong + jibun + apartment,
        row.get("aptSeq", ""), row["cdealType"], row["cdealDay"], row.get("dealingGbn", ""), row.get("rgstDate", "")]))


def collect_month(key, month, run_dir, requester=request_page):
    active, cancelled, pages, expected = [], 0, [], None
    page = 1
    while True:
        payload = requester(key, month, page)
        total, rows = parse_page(payload, page)
        if expected is None:
            expected = total
        if total != expected:
            raise CollectionError(f"API total changed during pagination for {month}; start a fresh collection")
        if len(rows) > 1000 or (not rows and len(active) + cancelled < expected):
            raise CollectionError(f"Incomplete API page for {month}")
        raw_path = Path("raw") / month / f"page-{page:04d}.xml"
        atomic_write(run_dir / raw_path, payload)
        pages.append(dict(path=raw_path.as_posix(), sha256=hashlib.sha256(payload).hexdigest()))
        for row in rows:
            # Validate date/region even for cancellations before removing them.
            transaction = normalize(row, month)
            if is_cancelled(row):
                cancelled += 1
            else:
                active.append(transaction)
        seen = len(active) + cancelled
        if seen == expected:
            break
        if seen > expected or page >= 10000:
            raise CollectionError(f"Unexpected page counts for {month}")
        page += 1
        time.sleep(0.2)
    data = csv_bytes(active)
    path = Path("monthly") / f"{month}.csv"
    atomic_write(run_dir / path, data)
    return dict(total_rows=expected, cancelled_rows=cancelled, active_rows=len(active),
                completed_at_utc=now_utc(), csv_path=path.as_posix(),
                csv_sha256=hashlib.sha256(data).hexdigest(), raw_pages=pages)


def checked_member(run_dir, relative):
    path = (run_dir / relative).resolve()
    if not path.is_relative_to(run_dir.resolve()):
        raise CollectionError("Manifest path is outside collection directory")
    return path


def verify_month(run_dir, info):
    files = [(info["csv_path"], info["csv_sha256"])] + [(p["path"], p["sha256"]) for p in info["raw_pages"]]
    for relative, expected in files:
        path = checked_member(run_dir, relative)
        if not path.exists() or hashlib.sha256(path.read_bytes()).hexdigest() != expected:
            raise CollectionError("Cached collection file changed; use a fresh run directory")


def publish_collection(run_dir, manifest, months):
    all_rows = []
    for month in months:
        info = manifest["monthly"][month]
        verify_month(run_dir, info)
        with (run_dir / info["csv_path"]).open(encoding="utf-8", newline="") as stream:
            rows = list(csv.DictReader(stream))
        if len(rows) != info["active_rows"]:
            raise CollectionError("Cached CSV row count differs from manifest")
        all_rows.extend(rows)
    payload = csv_bytes(all_rows)
    manifest.update(status="complete", completed_at_utc=max(i["completed_at_utc"] for i in manifest["monthly"].values()),
        source_total_rows=sum(i["total_rows"] for i in manifest["monthly"].values()),
        cancelled_rows=sum(i["cancelled_rows"] for i in manifest["monthly"].values()),
        active_rows=len(all_rows), transactions_md5=hashlib.md5(payload).hexdigest(),
        transactions_sha256=hashlib.sha256(payload).hexdigest(),
        data_date_min=min((r["ymd"] for r in all_rows), default=None),
        data_date_max=max((r["ymd"] for r in all_rows), default=None))
    # A complete sidecar is published last. Build rejects missing/incomplete provenance.
    atomic_write(run_dir / "transactions.csv", payload)
    write_json(run_dir / "transactions.metadata.json", manifest)
    write_json(run_dir / "manifest.json", manifest)
    return manifest


def collect(start, end, run_dir, key, resume=False, requester=request_page):
    months = month_range(start, end)
    manifest_path = run_dir / "manifest.json"
    if manifest_path.exists():
        if not resume:
            raise CollectionError("Run directory already exists; use --resume-run")
        manifest = json.loads(manifest_path.read_text(encoding="utf-8"))
        if (manifest.get("requested_start"), manifest.get("requested_end"), manifest.get("api_name"), manifest.get("lawd_cd")) != (start, end, API_NAME, REGION):
            raise CollectionError("Resume configuration differs from existing collection")
    else:
        manifest = dict(status="collecting", api_name=API_NAME, endpoint=ENDPOINT, lawd_cd=REGION,
            requested_start=start, requested_end=end, started_at_utc=now_utc(),
            current_month_provisional=end == datetime.now(KST).strftime("%Y%m"),
            cancellation_policy="exclude nonempty cancellation date or O/Y/1/TRUE flag; retain duplicate rows",
            monthly={})
        write_json(manifest_path, manifest)
    for index, month in enumerate(months, 1):
        if month in manifest["monthly"]:
            verify_month(run_dir, manifest["monthly"][month])
            print(f"[{index}/{len(months)}] {month} verified cache", flush=True)
            continue
        manifest["monthly"][month] = collect_month(key, month, run_dir, requester)
        write_json(manifest_path, manifest)
        item = manifest["monthly"][month]
        print(f"[{index}/{len(months)}] {month} total={item['total_rows']} cancelled={item['cancelled_rows']} active={item['active_rows']}", flush=True)
        time.sleep(0.2)
    return publish_collection(run_dir, manifest, months)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--start", help="Contract start month, default 201301")
    parser.add_argument("--end", help="Contract end month, default current Korean month")
    group = parser.add_mutually_exclusive_group()
    group.add_argument("--run-dir", type=Path)
    group.add_argument("--resume-run", type=Path)
    args = parser.parse_args()
    current = datetime.now(KST).strftime("%Y%m")
    if args.resume_run:
        path = args.resume_run / "manifest.json"
        if not path.exists():
            raise CollectionError("Resume manifest missing")
        old = json.loads(path.read_text(encoding="utf-8"))
        start, end = args.start or old["requested_start"], args.end or old["requested_end"]
    else:
        start, end = args.start or "201301", args.end or current
    if end > current:
        raise CollectionError("Cannot collect future months")
    run_dir = args.resume_run or args.run_dir or ROOT / "data/api" / datetime.now(timezone.utc).strftime("%Y%m%dT%H%M%S%fZ")
    key = read_key()
    result = collect(start, end, run_dir.resolve(), key, resume=bool(args.resume_run))
    api_root = (ROOT / "data/api").resolve()
    if run_dir.resolve().is_relative_to(api_root) and start <= "201301":
        current_path = api_root / "current.json"
        can_promote = True
        if current_path.exists():
            previous_pointer = json.loads(current_path.read_text(encoding="utf-8"))
            previous = json.loads(checked_member(api_root, previous_pointer["run_directory"] + "/manifest.json").read_text(encoding="utf-8"))
            can_promote = start <= previous["requested_start"] and end >= previous["requested_end"]
        if can_promote:
            write_json(current_path, dict(run_directory=run_dir.resolve().relative_to(api_root).as_posix(),
                transactions_md5=result["transactions_md5"], completed_at_utc=result["completed_at_utc"]))
    else:
        print("Subset/external collection saved; current full-history collection is unchanged.")
    print(f"COMPLETE total={result['source_total_rows']} cancelled={result['cancelled_rows']} active={result['active_rows']}")
    print("Output: " + str(run_dir.resolve() / "transactions.csv"))


if __name__ == "__main__":
    try:
        main()
    except CollectionError as error:
        print("Collection stopped: " + str(error), file=sys.stderr)
        sys.exit(1)
    except KeyboardInterrupt:
        print("Collection interrupted; resume the same run directory.", file=sys.stderr)
        sys.exit(130)
    except Exception:
        # Avoid traceback locals or network exceptions containing an authenticated URL.
        print("Collection stopped due to a local error; no credential details were logged.", file=sys.stderr)
        sys.exit(1)
