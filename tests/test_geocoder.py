import copy
import importlib.util
import io
import json
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

spec = importlib.util.spec_from_file_location("geocoder", Path(__file__).resolve().parents[1] / "scripts/geocode-addresses.py")
g = importlib.util.module_from_spec(spec)
spec.loader.exec_module(g)


def document():
    return dict(address=dict(address_name="경기 시흥시 배곧동 123-4", region_1depth_name="경기", region_2depth_name="시흥시", region_3depth_name="배곧동",
      b_code="4139013500", mountain_yn="N", main_address_no="123", sub_address_no="4"),
      road_address=dict(region_2depth_name="시흥시", road_name="배곧로", main_building_no="10", sub_building_no="",
        address_name="경기 시흥시 배곧로 10", building_name="테스트아파트", x="126.73", y="37.36"))


TARGET = dict(dong_nm="배곧동", jibun="123-4", juso_jibun="배곧동123-4테스트", apt_seq="41390-1", transactions=3)
ROAD = dict(name="배곧로", main=10, sub=0, query="경기도 시흥시 배곧로 10")


class GeocoderTests(unittest.TestCase):
    def test_review_exceptions_require_saved_source_city_and_explicit_basis(self):
        with tempfile.TemporaryDirectory() as folder:
            root = Path(folder)
            directory = root / "run"
            directory.mkdir()
            (root / "review.md").write_text("Independent address review", encoding="utf-8")
            saved = directory / "response.json"
            candidate = document()
            candidate["address"]["sub_address_no"] = "5"  # Road matches, parcel does not.
            g.write_json(saved, dict(query=ROAD["query"], result=dict(documents=[candidate])))
            manifest = dict(source=dict(transactions_md5="tx"), records={"41390-1": dict(state="no_exact_match",
              responses=[dict(path="response.json", sha256=g.digest(saved, "sha256"))])})
            review = dict(transactions_md5="tx", report="review.md", approvals=[dict(apt_seq="41390-1", basis="road",
              response_path="response.json", document_index=0, building_name="테스트아파트", reason="Verified municipal road entrance")])
            review_path = root / "reviews.json"
            g.write_json(review_path, review)
            g.apply_reviews(manifest, directory, {"41390-1": TARGET}, {"41390-1": ROAD}, review_path, root)
            self.assertEqual(manifest["records"]["41390-1"]["state"], "reviewed_road")
            self.assertEqual(manifest["records"]["41390-1"]["coord_x"], 126.73)
            review["approvals"][0]["basis"] = "parcel"
            g.write_json(review_path, review)
            with self.assertRaises(g.GeocodingError):
                g.apply_reviews(manifest, directory, {"41390-1": TARGET}, {"41390-1": ROAD}, review_path, root)
            candidate = document()
            candidate["road_address"] = None
            candidate["address"].update(x="126.731", y="37.361")
            g.write_json(saved, dict(query="exact historic parcel", result=dict(documents=[candidate])))
            manifest["records"]["41390-1"]["responses"][0]["sha256"] = g.digest(saved, "sha256")
            review["approvals"][0]["basis"] = "historical_parcel"
            g.write_json(review_path, review)
            g.apply_reviews(manifest, directory, {"41390-1": TARGET}, {"41390-1": ROAD}, review_path, root)
            self.assertEqual(manifest["records"]["41390-1"]["state"], "historical_parcel")
            candidate["address"]["region_3depth_name"] = "계수동"
            g.write_json(saved, dict(query="wrong legal dong", result=dict(documents=[candidate])))
            manifest["records"]["41390-1"]["responses"][0]["sha256"] = g.digest(saved, "sha256")
            with self.assertRaisesRegex(g.GeocodingError, "legal dong"):
                g.apply_reviews(manifest, directory, {"41390-1": TARGET}, {"41390-1": ROAD}, review_path, root)

    def test_key_loads_local_file_without_leaking_invalid_values(self):
        with tempfile.TemporaryDirectory() as folder, patch.dict(g.os.environ, {"KAKAO_REST_API_KEY": ""}):
            path = Path(folder) / ".Renviron"
            path.write_text('KAKAO_REST_API_KEY="' + "a" * 32 + '"\n', encoding="utf-8")
            self.assertEqual(g.read_key(path), "a" * 32)
            path.write_text('KAKAO_REST_API_KEY="private invalid key"', encoding="utf-8")
            with self.assertRaises(g.GeocodingError) as error:
                g.read_key(path)
            self.assertNotIn("private", str(error.exception))

    def test_road_and_mountain_parcel_normalization(self):
        self.assertEqual(g.parcel_parts("산 0012-00"), (True, 12, 0))
        self.assertIsNone(g.parcel_parts("123 외 2필지"))
        road = g.road_address(dict(roadNm="배곧로", roadNmBonbun="00010", roadNmBubun="00000"))
        self.assertEqual(road, ROAD)
        self.assertIsNone(g.road_address(dict(roadNm="배곧로", roadNmBonbun="")))

    def test_exact_city_code_parcel_and_road_are_all_required(self):
        self.assertEqual(g.match_document(document(), TARGET, ROAD)["coord_x"], 126.73)
        for section, field, value in [("address", "region_2depth_name", "성남시 중원구"),
            ("address", "b_code", "4113013500"), ("address", "region_3depth_name", "정왕동"),
            ("address", "sub_address_no", "5"), ("address", "mountain_yn", "Y"),
            ("road_address", "road_name", "다른로"), ("road_address", "main_building_no", "11"),
            ("road_address", "x", "nan"), ("road_address", "y", "35.6")]:
            bad = document()
            bad[section][field] = value
            self.assertIsNone(g.match_document(bad, TARGET, ROAD), (section, field))

    def test_ambiguous_and_partial_responses_are_never_accepted(self):
        payload = dict(meta=dict(is_end=True), documents=[document()])
        self.assertEqual(g.unique_match(payload, TARGET, ROAD)[1], "verified")
        changed = document()
        changed["road_address"]["x"] = "126.731"
        payload["documents"].append(changed)
        self.assertEqual(g.unique_match(payload, TARGET, ROAD)[1], "ambiguous")
        payload["meta"]["is_end"] = False
        self.assertEqual(g.unique_match(payload, TARGET, ROAD)[1], "truncated_response")

    def test_credential_is_header_only_and_echo_is_rejected(self):
        key = "a" * 32
        opener = unittest.mock.Mock()
        opener.open.return_value = io.BytesIO(json.dumps(dict(meta=dict(is_end=True), documents=[])).encode())
        with patch.object(g.urllib.request, "build_opener", return_value=opener):
            g.request_address("경기도 시흥시 배곧로 10", key)
        request = opener.open.call_args.args[0]
        self.assertNotIn(key, request.full_url)
        self.assertEqual(request.headers["Authorization"], "KakaoAK " + key)
        opener.open.return_value = io.BytesIO(json.dumps(dict(meta={}, documents=[], echo=key)).encode())
        with patch.object(g.urllib.request, "build_opener", return_value=opener):
            with self.assertRaises(g.GeocodingError) as error:
                g.request_address("test", key)
        self.assertNotIn(key, str(error.exception))

    def test_plan_is_offline_and_resume_rejects_modified_response(self):
        sources = ({"41390-1": TARGET}, {}, {"41390-1": ROAD}, {"policy": g.POLICY})
        with tempfile.TemporaryDirectory() as folder, patch.object(g, "load_sources", return_value=sources), patch.object(g, "read_key", return_value="a"*32) as key, patch.object(g.time, "sleep"), patch.object(g, "request_address", return_value=dict(meta=dict(is_end=True), documents=[document()])) as request:
            directory = Path(folder)
            g.run_geocoding(directory, execute=False)
            key.assert_not_called()
            request.assert_not_called()
            result = g.run_geocoding(directory, execute=True)
            self.assertEqual(result["verified_complexes"], 1)
            self.assertEqual(result["unresolved_complexes"], 0)
            output = g.read_csv(directory / "coordinates.csv")
            self.assertEqual(output[0]["apt_seq"], "41390-1")
            saved = result["records"]["41390-1"]["responses"][0]["path"]
            (directory / saved).write_text("{}", encoding="utf-8")
            with self.assertRaisesRegex(g.GeocodingError, "checksum"):
                g.run_geocoding(directory, execute=True)


if __name__ == "__main__":
    unittest.main()
