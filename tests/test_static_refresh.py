"""Offline end-to-end test suite for the periodic static refresh pipeline.

Uses mock MOLIT and Kakao requesters with real scripts/collect-transactions.py,
scripts/build-data.R, scripts/check-static-refresh.R, scripts/export-static.R,
and scripts/refresh-static.py. Makes zero live network requests and never
touches published static/data/*, app/data/snapshot.rds, or current pointers.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from xml.sax.saxutils import escape

ROOT = Path(__file__).resolve().parents[1]
REAL_REGISTRY = ROOT / "automation" / "coordinate-registry.json"
REAL_BOUNDARY = ROOT / "app" / "data" / "siheung-boundary.geojson"

# Verified against app/data/siheung-boundary.geojson (EPSG:5179):
SAFE_INTERIOR_COORD = (126.8030, 37.3800)          # Inside Siheung, ~2611m from edge
NEAR_EDGE_2M_COORD = (126.7576379920, 37.3380596057)  # Inside Siheung, 2.000m from edge
OUTSIDE_CITY_COORD = (126.89, 37.29)               # Inside coarse box, outside city boundary


def load_script(path: Path, name: str):
    spec = importlib.util.spec_from_file_location(name, str(path))
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


SEED_MOD = load_script(ROOT / "scripts" / "seed-coordinate-registry.py", "seed_mod_test")
REFRESH_MOD = load_script(ROOT / "scripts" / "refresh-static.py", "refresh_mod_test")


def make_molit_xml(items: list[dict], page_no: int = 1) -> bytes:
    parts = [
        '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>',
        "<response>",
        "<header><resultCode>000</resultCode><resultMsg>OK</resultMsg></header>",
        f"<body><items>",
    ]
    for item in items:
        parts.append("<item>")
        for tag, value in item.items():
            parts.append(f"<{tag}>{escape(str(value))}</{tag}>")
        parts.append("</item>")
    parts.append(f"</items><numOfRows>1000</numOfRows><pageNo>{page_no}</pageNo><totalCount>{len(items)}</totalCount></body>")
    parts.append("</response>")
    return "".join(parts).encode("utf-8")


def make_trade_item(
    *,
    apt_seq: str,
    dong_nm: str,
    jibun: str,
    apt_nm: str,
    road_nm: str,
    road_main: int,
    road_sub: int = 0,
    year: int = 2026,
    month: int = 1,
    day: int = 10,
    amount: str = "45,000",
    area: str = "84.95",
    floor: str = "7",
    build_year: str = "2018",
    cdeal_type: str = "",
    cdeal_day: str = "",
) -> dict:
    return {
        "aptSeq": apt_seq,
        "umdNm": dong_nm,
        "jibun": jibun,
        "aptNm": apt_nm,
        "roadNm": road_nm,
        "roadNmBonbun": str(road_main),
        "roadNmBubun": str(road_sub),
        "dealYear": str(year),
        "dealMonth": str(month),
        "dealDay": str(day),
        "dealAmount": amount,
        "excluUseAr": area,
        "floor": floor,
        "buildYear": build_year,
        "sggCd": "41390",
        "cdealType": cdeal_type,
        "cdealDay": cdeal_day,
        "dealingGbn": "중개거래",
        "rgstDate": "26.02.01",
    }


def make_kakao_payload(
    *,
    dong_nm: str,
    main_parcel: str,
    sub_parcel: str,
    road_name: str,
    road_main: int,
    road_sub: int,
    lon: float,
    lat: float,
    building_name: str = "테스트신축아파트",
) -> dict:
    road_str = f"경기 시흥시 {road_name} {road_main}" + (f"-{road_sub}" if road_sub else "")
    return {
        "meta": {"total_count": 1, "pageable_count": 1, "is_end": True},
        "documents": [
            {
                "address_name": road_str,
                "address_type": "ROAD_ADDR",
                "x": repr(lon),
                "y": repr(lat),
                "address": {
                    "address_name": f"경기 시흥시 {dong_nm} {main_parcel}" + (f"-{sub_parcel}" if sub_parcel else ""),
                    "region_1depth_name": "경기",
                    "region_2depth_name": "시흥시",
                    "region_3depth_name": dong_nm,
                    "b_code": "4139010100",
                    "mountain_yn": "N",
                    "main_address_no": main_parcel,
                    "sub_address_no": sub_parcel,
                    "x": repr(lon),
                    "y": repr(lat),
                },
                "road_address": {
                    "address_name": road_str,
                    "region_1depth_name": "경기",
                    "region_2depth_name": "시흥시",
                    "region_3depth_name": dong_nm,
                    "road_name": road_name,
                    "main_building_no": str(road_main),
                    "sub_building_no": str(road_sub) if road_sub else "",
                    "building_name": building_name,
                    "x": repr(lon),
                    "y": repr(lat),
                },
            }
        ],
    }


class StaticRefreshTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.real_registry = json.loads(REAL_REGISTRY.read_text(encoding="utf-8"))
        # Representative subset covering all 6 coordinate source classes:
        # legacy_cache, kakao_verified, kakao_reviewed_road (1-road and 2-road),
        # kakao_reviewed_parcel, kakao_historical_parcel, known_historical_unresolved.
        cls.sample_seqs = [
            "41390-1",     # legacy_cache
            "41390-106",   # kakao_verified
            "41390-18",    # kakao_reviewed_road
            "41390-56",    # kakao_reviewed_road (multi-entrance: 2 observed roads)
            "41390-179",   # kakao_reviewed_parcel
            "41390-8",     # kakao_historical_parcel
            "41390-12",    # known_historical_unresolved
        ]

    def build_mini_registry(self, path: Path) -> dict:
        entries = {seq: json.loads(json.dumps(self.real_registry["entries"][seq])) for seq in self.sample_seqs}
        mini = {
            "schema_version": 1,
            "policy": self.real_registry["policy"],
            "seeded_at_utc": self.real_registry["seeded_at_utc"],
            "updated_at_utc": self.real_registry["updated_at_utc"],
            "source_baseline": json.loads(json.dumps(self.real_registry["source_baseline"])),
            "counts": REFRESH_MOD.summarize_registry({"entries": entries}),
            "entries": entries,
        }
        SEED_MOD.atomic_write_json(path, mini)
        return mini

    def build_baseline_month_items(self, mini_registry: dict) -> dict[str, list[dict]]:
        jan_items = []
        feb_items = []
        for idx, seq in enumerate(self.sample_seqs):
            entry = mini_registry["entries"][seq]
            roads = entry["observed_roads"]
            # Emit one active trade in 202601 for each observed road so observed_roads matches exactly.
            for r_i, road in enumerate(roads):
                jan_items.append(
                    make_trade_item(
                        apt_seq=seq,
                        dong_nm=entry["dong_nm"],
                        jibun=entry["jibun"],
                        apt_nm=entry["apt_nm"],
                        road_nm=road["name"],
                        road_main=road["main"],
                        road_sub=road["sub"],
                        year=2026,
                        month=1,
                        day=min(28, 1 + idx * 2 + r_i),
                        amount=f"{35000 + idx * 1000:,}",
                        floor=str(3 + r_i),
                    )
                )
        # Add exact duplicate active row on 41390-1 (must be RETAINED!)
        dup_entry = mini_registry["entries"]["41390-1"]
        dup_road = dup_entry["observed_roads"][0]
        dup_trade = make_trade_item(
            apt_seq="41390-1",
            dong_nm=dup_entry["dong_nm"],
            jibun=dup_entry["jibun"],
            apt_nm=dup_entry["apt_nm"],
            road_nm=dup_road["name"],
            road_main=dup_road["main"],
            road_sub=dup_road["sub"],
            year=2026,
            month=2,
            day=5,
            amount="40,000",
            floor="5",
        )
        feb_items.append(dup_trade)
        feb_items.append(dict(dup_trade))
        # Add cancelled rows (must be EXCLUDED!)
        feb_items.append(dict(dup_trade, dealDay="6", cdealType="O"))
        feb_items.append(dict(dup_trade, dealDay="7", cdealDay="26.02.18"))
        return {"202601": jan_items, "202602": feb_items}

    def write_sentinel_output(self, out_dir: Path) -> dict[str, bytes]:
        out_dir.mkdir(parents=True, exist_ok=True)
        manifest_bytes = json.dumps({"file": "snapshot.sentinel.json", "sentinel": True}).encode("utf-8")
        snap_bytes = b'{"sentinel": true}\n'
        (out_dir / "manifest.json").write_bytes(manifest_bytes)
        (out_dir / "snapshot.sentinel.json").write_bytes(snap_bytes)
        return {"manifest.json": manifest_bytes, "snapshot.sentinel.json": snap_bytes}

    def assert_sentinel_untouched(self, out_dir: Path, sentinel: dict[str, bytes]) -> None:
        files = sorted(p.name for p in out_dir.iterdir() if p.is_file())
        self.assertEqual(files, sorted(sentinel.keys()))
        for name, expected in sentinel.items():
            self.assertEqual((out_dir / name).read_bytes(), expected)

    def test_01_real_registry_hygiene_and_counts(self):
        raw_text = REAL_REGISTRY.read_text(encoding="utf-8")
        SEED_MOD.assert_public_safe_text(raw_text)
        counts = self.real_registry["counts"]
        self.assertEqual(counts["total"], 330)
        self.assertEqual(counts["mapped"], 326)
        self.assertEqual(counts["known_historical_unresolved"], 4)
        self.assertEqual(
            counts["by_source"],
            {
                "kakao_historical_parcel": 1,
                "kakao_reviewed_parcel": 1,
                "kakao_reviewed_road": 5,
                "kakao_verified": 92,
                "legacy_cache": 227,
                "unresolved": 4,
            },
        )
        unresolved = sorted(
            seq for seq, e in self.real_registry["entries"].items()
            if e["status"] == "known_historical_unresolved"
        )
        self.assertEqual(unresolved, ["41390-12", "41390-198", "41390-24", "41390-7"])
        for seq in ("41390-18", "41390-28", "41390-29", "41390-44", "41390-56", "41390-179", "41390-8"):
            prov = self.real_registry["entries"][seq]["provenance"]
            self.assertTrue(prov.get("review_basis"))
            self.assertTrue(prov.get("review_reason"))
            self.assertEqual(prov.get("review_report"), "docs/COORDINATE_RECOVERY_QA.md")

    def test_02_plan_mode_zero_network_and_sanitized_credentials(self):
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            reg_path = tmp_path / "registry.json"
            out_dir = tmp_path / "static-out"
            self.build_mini_registry(reg_path)
            sentinel = self.write_sentinel_output(out_dir)
            reg_before = reg_path.read_bytes()

            fake_molit = "FAKEMOLITSECRET999888777=="
            fake_kakao = "FAKE_KAKAO_SECRET_AABBCCDD11223344"
            env = dict(os.environ)
            env["DATA_GO_KR_SERVICE_KEY"] = fake_molit
            env["KAKAO_REST_API_KEY"] = fake_kakao

            proc = subprocess.run(
                [
                    sys.executable,
                    str(ROOT / "scripts" / "refresh-static.py"),
                    "--registry", str(reg_path),
                    "--output-directory", str(out_dir),
                    "--start", "202601",
                    "--end", "202602",
                ],
                cwd=str(ROOT),
                env=env,
                capture_output=True,
                text=True,
                encoding="utf-8",
            )
            self.assertEqual(proc.returncode, 0, msg=proc.stderr)
            combined = proc.stdout + "\n" + proc.stderr
            self.assertNotIn(fake_molit, combined)
            self.assertNotIn(fake_kakao, combined)
            plan = json.loads(proc.stdout)
            self.assertEqual(plan["mode"], "plan")
            self.assertFalse(plan["execute"])
            self.assertEqual(plan["network_calls"], 0)
            self.assertTrue(plan["credentials"]["data_go_kr_service_key_present"])
            self.assertTrue(plan["credentials"]["kakao_rest_api_key_present"])
            self.assertEqual(reg_path.read_bytes(), reg_before)
            self.assert_sentinel_untouched(out_dir, sentinel)

    def test_03_unchanged_registry_reuse_zero_kakao_and_preserves_sources(self):
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            reg_path = tmp_path / "registry.json"
            out_dir = tmp_path / "static-out"
            work_dir = tmp_path / "work"
            mini = self.build_mini_registry(reg_path)
            self.write_sentinel_output(out_dir)
            reg_before = reg_path.read_bytes()
            month_items = self.build_baseline_month_items(mini)

            def mock_molit(key, month, page):
                return make_molit_xml(month_items[month], page_no=page)

            def forbid_kakao(query, key):
                raise AssertionError(f"Kakao should not be queried for unchanged registry: {query}")

            result = REFRESH_MOD.run_refresh(
                execute=True,
                registry_path=reg_path,
                output_dir=out_dir,
                boundary_path=REAL_BOUNDARY,
                start_month="202601",
                end_month="202602",
                work_dir=work_dir,
                kakao_delay=0.0,
                root=ROOT,
                molit_requester=mock_molit,
                kakao_requester=forbid_kakao,
                molit_key="TESTMOLITKEY123456",
                kakao_key="TESTKAKAOKEY12345678",
            )

            self.assertEqual(result["status"], "promoted")
            self.assertEqual(result["kakao_calls"], 0)
            self.assertFalse(result["registry_updated"])
            self.assertEqual(result["new_verified_apt_seqs"], [])
            self.assertEqual(reg_path.read_bytes(), reg_before)

            # Verify promoted static bundle integrity & obsolete snapshot cleanup
            self.assertFalse((out_dir / "snapshot.sentinel.json").exists())
            manifest = json.loads((out_dir / "manifest.json").read_text(encoding="utf-8"))
            snap_path = out_dir / manifest["file"]
            self.assertTrue(snap_path.exists())
            self.assertTrue((out_dir / manifest["boundaryFile"]).exists())
            snap = json.loads(snap_path.read_text(encoding="utf-8"))

            # 7 complexes: 6 mapped (41390-18 has 2 observed roads, 41390-56 has 2 observed roads, etc.)
            # Check exact row counts against collected active rows, duplicate retention, and cancellation exclusion!
            expected_jan_mapped = sum(
                len(mini["entries"][s]["observed_roads"])
                for s in self.sample_seqs
                if mini["entries"][s]["status"] == "mapped"
            )
            expected_jan_unres = len(mini["entries"]["41390-12"]["observed_roads"])
            self.assertEqual(manifest["rows"], expected_jan_mapped + 2)
            self.assertEqual(manifest["missingCoordinates"], expected_jan_unres)
            self.assertEqual(manifest["apartments"], 6)
            self.assertEqual(len(snap["rows"]), expected_jan_mapped + 2)
            self.assertEqual(len(snap["apartments"]), 6)
            api_meta = json.loads((work_dir / "api" / "transactions.metadata.json").read_text(encoding="utf-8"))
            self.assertEqual(api_meta["cancelled_rows"], 2)
            self.assertEqual(api_meta["active_rows"], expected_jan_mapped + expected_jan_unres + 2)

            # Verify coordinate_source categories & authentic review provenance preserved
            coords_meta = json.loads((work_dir / "geocoding" / "coordinates.metadata.json").read_text(encoding="utf-8"))
            self.assertEqual(coords_meta["legacy_complexes"], 1)
            self.assertEqual(coords_meta["verified_complexes"], 5)  # 1 strict + 4 reviewed/historical
            self.assertEqual(coords_meta["reviewed_complexes"], 4)
            self.assertEqual(coords_meta["historical_complexes"], 1)
            self.assertEqual(coords_meta["unresolved_complexes"], 1)
            self.assertEqual(coords_meta["review"]["policy"], "independently-reviewed-road-or-parcel-v1")

    def test_04_existing_complex_address_change_blocks_and_preserves_outputs(self):
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            reg_path = tmp_path / "registry.json"
            out_dir = tmp_path / "static-out"
            work_dir = tmp_path / "work"
            mini = self.build_mini_registry(reg_path)
            sentinel = self.write_sentinel_output(out_dir)
            reg_before = reg_path.read_bytes()
            month_items = self.build_baseline_month_items(mini)

            # Mutate jibun for existing 41390-1 across all its rows
            for items in month_items.values():
                for item in items:
                    if item["aptSeq"] == "41390-1":
                        item["jibun"] = "332-99"

            with self.assertRaises(REFRESH_MOD.RefreshBlockedError) as ctx:
                REFRESH_MOD.run_refresh(
                    execute=True,
                    registry_path=reg_path,
                    output_dir=out_dir,
                    boundary_path=REAL_BOUNDARY,
                    start_month="202601",
                    end_month="202602",
                    work_dir=work_dir,
                    kakao_delay=0.0,
                    root=ROOT,
                    molit_requester=lambda key, month, page: make_molit_xml(month_items[month], page_no=page),
                    kakao_requester=lambda q, k: (_ for _ in ()).throw(AssertionError("No Kakao expected")),
                    molit_key="TESTMOLITKEY123456",
                    kakao_key="TESTKAKAOKEY12345678",
                )
            self.assertEqual(ctx.exception.code, "existing_complex_changed")
            self.assertIn("41390-1", str(ctx.exception))
            self.assertIn("address_identity_changed", str(ctx.exception))
            self.assertEqual(reg_path.read_bytes(), reg_before)
            self.assert_sentinel_untouched(out_dir, sentinel)

    def test_05_existing_complex_road_fingerprint_change_blocks_and_preserves_outputs(self):
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            reg_path = tmp_path / "registry.json"
            out_dir = tmp_path / "static-out"
            work_dir = tmp_path / "work"
            mini = self.build_mini_registry(reg_path)
            sentinel = self.write_sentinel_output(out_dir)
            reg_before = reg_path.read_bytes()
            month_items = self.build_baseline_month_items(mini)

            # Mutate road address for existing 41390-106
            for item in month_items["202601"]:
                if item["aptSeq"] == "41390-106":
                    item["roadNmBonbun"] = "999"

            with self.assertRaises(REFRESH_MOD.RefreshBlockedError) as ctx:
                REFRESH_MOD.run_refresh(
                    execute=True,
                    registry_path=reg_path,
                    output_dir=out_dir,
                    boundary_path=REAL_BOUNDARY,
                    start_month="202601",
                    end_month="202602",
                    work_dir=work_dir,
                    kakao_delay=0.0,
                    root=ROOT,
                    molit_requester=lambda key, month, page: make_molit_xml(month_items[month], page_no=page),
                    kakao_requester=lambda q, k: (_ for _ in ()).throw(AssertionError("No Kakao expected")),
                    molit_key="TESTMOLITKEY123456",
                    kakao_key="TESTKAKAOKEY12345678",
                )
            self.assertEqual(ctx.exception.code, "existing_complex_changed")
            self.assertIn("41390-106", str(ctx.exception))
            self.assertIn("road_fingerprint_changed", str(ctx.exception))
            self.assertEqual(reg_path.read_bytes(), reg_before)
            self.assert_sentinel_untouched(out_dir, sentinel)

    def test_06_new_complex_verified_inside_city_accepted_and_persisted(self):
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            reg_path = tmp_path / "registry.json"
            out_dir = tmp_path / "static-out"
            work_dir = tmp_path / "work"
            mini = self.build_mini_registry(reg_path)
            self.write_sentinel_output(out_dir)
            month_items = self.build_baseline_month_items(mini)

            month_items["202602"].append(
                make_trade_item(
                    apt_seq="41390-9901",
                    dong_nm="장현동",
                    jibun="100-1",
                    apt_nm="테스트신축",
                    road_nm="장현능곡로",
                    road_main=55,
                    road_sub=0,
                    year=2026,
                    month=2,
                    day=12,
                    amount="62,000",
                )
            )
            queried = []

            def mock_kakao(query, key):
                queried.append(query)
                return make_kakao_payload(
                    dong_nm="장현동",
                    main_parcel="100",
                    sub_parcel="1",
                    road_name="장현능곡로",
                    road_main=55,
                    road_sub=0,
                    lon=SAFE_INTERIOR_COORD[0],
                    lat=SAFE_INTERIOR_COORD[1],
                )

            result = REFRESH_MOD.run_refresh(
                execute=True,
                registry_path=reg_path,
                output_dir=out_dir,
                boundary_path=REAL_BOUNDARY,
                start_month="202601",
                end_month="202602",
                work_dir=work_dir,
                kakao_delay=0.0,
                root=ROOT,
                molit_requester=lambda key, month, page: make_molit_xml(month_items[month], page_no=page),
                kakao_requester=mock_kakao,
                molit_key="TESTMOLITKEY123456",
                kakao_key="TESTKAKAOKEY12345678",
            )
            self.assertEqual(result["status"], "promoted")
            self.assertEqual(result["kakao_calls"], 1)
            self.assertEqual(queried, ["경기도 시흥시 장현능곡로 55"])
            self.assertEqual(result["new_verified_apt_seqs"], ["41390-9901"])
            self.assertTrue(result["registry_updated"])
            self.assertEqual(result["check_summary"]["candidate_apartments"], 7)
            self.assertEqual(result["check_summary"]["new_mapped_count"], 1)

            updated_text = reg_path.read_text(encoding="utf-8")
            SEED_MOD.assert_public_safe_text(updated_text)
            updated = json.loads(updated_text)
            self.assertIn("41390-9901", updated["entries"])
            new_entry = updated["entries"]["41390-9901"]
            self.assertEqual(new_entry["status"], "mapped")
            self.assertEqual(new_entry["coordinate_source"], "kakao_verified")
            self.assertEqual(new_entry["provenance"]["origin"], "automated_refresh")
            self.assertEqual(updated["counts"]["mapped"], 7)

    def test_07_new_complex_unresolved_blocks_and_preserves_outputs(self):
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            reg_path = tmp_path / "registry.json"
            out_dir = tmp_path / "static-out"
            work_dir = tmp_path / "work"
            mini = self.build_mini_registry(reg_path)
            sentinel = self.write_sentinel_output(out_dir)
            reg_before = reg_path.read_bytes()
            month_items = self.build_baseline_month_items(mini)

            month_items["202602"].append(
                make_trade_item(
                    apt_seq="41390-9902",
                    dong_nm="장현동",
                    jibun="200-2",
                    apt_nm="미검증신축",
                    road_nm="장현능곡로",
                    road_main=999,
                    year=2026,
                    month=2,
                    day=14,
                )
            )

            with self.assertRaises(REFRESH_MOD.RefreshBlockedError) as ctx:
                REFRESH_MOD.run_refresh(
                    execute=True,
                    registry_path=reg_path,
                    output_dir=out_dir,
                    boundary_path=REAL_BOUNDARY,
                    start_month="202601",
                    end_month="202602",
                    work_dir=work_dir,
                    kakao_delay=0.0,
                    root=ROOT,
                    molit_requester=lambda key, month, page: make_molit_xml(month_items[month], page_no=page),
                    kakao_requester=lambda q, k: {"meta": {"total_count": 0, "pageable_count": 0, "is_end": True}, "documents": []},
                    molit_key="TESTMOLITKEY123456",
                    kakao_key="TESTKAKAOKEY12345678",
                )
            self.assertEqual(ctx.exception.code, "new_complex_unresolved")
            self.assertIn("41390-9902", str(ctx.exception))
            self.assertEqual(reg_path.read_bytes(), reg_before)
            self.assert_sentinel_untouched(out_dir, sentinel)

    def test_08_new_complex_outside_city_boundary_rejected_by_r_gate(self):
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            reg_path = tmp_path / "registry.json"
            out_dir = tmp_path / "static-out"
            work_dir = tmp_path / "work"
            mini = self.build_mini_registry(reg_path)
            sentinel = self.write_sentinel_output(out_dir)
            reg_before = reg_path.read_bytes()
            month_items = self.build_baseline_month_items(mini)

            month_items["202602"].append(
                make_trade_item(
                    apt_seq="41390-9903",
                    dong_nm="정왕동",
                    jibun="300-3",
                    apt_nm="시외오류단지",
                    road_nm="시화벤처로",
                    road_main=12,
                    year=2026,
                    month=2,
                    day=15,
                )
            )

            with self.assertRaises(REFRESH_MOD.RefreshBlockedError) as ctx:
                REFRESH_MOD.run_refresh(
                    execute=True,
                    registry_path=reg_path,
                    output_dir=out_dir,
                    boundary_path=REAL_BOUNDARY,
                    start_month="202601",
                    end_month="202602",
                    work_dir=work_dir,
                    kakao_delay=0.0,
                    root=ROOT,
                    molit_requester=lambda key, month, page: make_molit_xml(month_items[month], page_no=page),
                    kakao_requester=lambda q, k: make_kakao_payload(
                        dong_nm="정왕동",
                        main_parcel="300",
                        sub_parcel="3",
                        road_name="시화벤처로",
                        road_main=12,
                        road_sub=0,
                        lon=OUTSIDE_CITY_COORD[0],
                        lat=OUTSIDE_CITY_COORD[1],
                    ),
                    molit_key="TESTMOLITKEY123456",
                    kakao_key="TESTKAKAOKEY12345678",
                )
            self.assertEqual(ctx.exception.code, "check_static_refresh_failed")
            self.assertIn("41390-9903", str(ctx.exception))
            self.assertIn("outside pinned Siheung city boundary", str(ctx.exception))
            self.assertEqual(reg_path.read_bytes(), reg_before)
            self.assert_sentinel_untouched(out_dir, sentinel)

    def test_09_new_complex_within_5m_of_boundary_edge_rejected_by_r_gate(self):
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            reg_path = tmp_path / "registry.json"
            out_dir = tmp_path / "static-out"
            work_dir = tmp_path / "work"
            mini = self.build_mini_registry(reg_path)
            sentinel = self.write_sentinel_output(out_dir)
            reg_before = reg_path.read_bytes()
            month_items = self.build_baseline_month_items(mini)

            month_items["202602"].append(
                make_trade_item(
                    apt_seq="41390-9904",
                    dong_nm="정왕동",
                    jibun="400-4",
                    apt_nm="경계근접단지",
                    road_nm="마유로",
                    road_main=77,
                    year=2026,
                    month=2,
                    day=16,
                )
            )

            with self.assertRaises(REFRESH_MOD.RefreshBlockedError) as ctx:
                REFRESH_MOD.run_refresh(
                    execute=True,
                    registry_path=reg_path,
                    output_dir=out_dir,
                    boundary_path=REAL_BOUNDARY,
                    start_month="202601",
                    end_month="202602",
                    work_dir=work_dir,
                    kakao_delay=0.0,
                    root=ROOT,
                    molit_requester=lambda key, month, page: make_molit_xml(month_items[month], page_no=page),
                    kakao_requester=lambda q, k: make_kakao_payload(
                        dong_nm="정왕동",
                        main_parcel="400",
                        sub_parcel="4",
                        road_name="마유로",
                        road_main=77,
                        road_sub=0,
                        lon=NEAR_EDGE_2M_COORD[0],
                        lat=NEAR_EDGE_2M_COORD[1],
                    ),
                    molit_key="TESTMOLITKEY123456",
                    kakao_key="TESTKAKAOKEY12345678",
                )
            self.assertEqual(ctx.exception.code, "check_static_refresh_failed")
            self.assertIn("41390-9904", str(ctx.exception))
            self.assertIn("5.0m", str(ctx.exception))
            self.assertEqual(reg_path.read_bytes(), reg_before)
            self.assert_sentinel_untouched(out_dir, sentinel)

    def test_10_missing_baseline_mapped_complex_blocks_coverage_regression(self):
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            reg_path = tmp_path / "registry.json"
            out_dir = tmp_path / "static-out"
            work_dir = tmp_path / "work"
            mini = self.build_mini_registry(reg_path)
            sentinel = self.write_sentinel_output(out_dir)
            reg_before = reg_path.read_bytes()
            month_items = self.build_baseline_month_items(mini)

            # Drop baseline mapped complex 41390-18 from MOLIT XML
            for month in list(month_items.keys()):
                month_items[month] = [i for i in month_items[month] if i["aptSeq"] != "41390-18"]

            with self.assertRaises(REFRESH_MOD.RefreshBlockedError) as ctx:
                REFRESH_MOD.run_refresh(
                    execute=True,
                    registry_path=reg_path,
                    output_dir=out_dir,
                    boundary_path=REAL_BOUNDARY,
                    start_month="202601",
                    end_month="202602",
                    work_dir=work_dir,
                    kakao_delay=0.0,
                    root=ROOT,
                    molit_requester=lambda key, month, page: make_molit_xml(month_items[month], page_no=page),
                    kakao_requester=lambda q, k: (_ for _ in ()).throw(AssertionError("No Kakao expected")),
                    molit_key="TESTMOLITKEY123456",
                    kakao_key="TESTKAKAOKEY12345678",
                )
            self.assertEqual(ctx.exception.code, "baseline_coverage_regression")
            self.assertIn("41390-18", str(ctx.exception))
            self.assertEqual(reg_path.read_bytes(), reg_before)
            self.assert_sentinel_untouched(out_dir, sentinel)


if __name__ == "__main__":
    unittest.main()
