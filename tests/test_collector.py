import importlib.util
from pathlib import Path
import tempfile
import unittest
import xml.etree.ElementTree as ET
from unittest.mock import patch

spec = importlib.util.spec_from_file_location("collector", Path(__file__).resolve().parents[1] / "scripts/collect-transactions.py")
c = importlib.util.module_from_spec(spec)
spec.loader.exec_module(c)


def transaction(**overrides):
    row = dict(dealYear="2024", dealMonth="1", dealDay="2", dealAmount="12,000",
        umdNm="A", aptNm="Apartment", jibun="1-2", excluUseAr="84.9", floor="3",
        buildYear="2000", sggCd="41390", aptSeq="41390-123", cdealType="", cdealDay="")
    row.update(overrides)
    return row


def response(rows, total=None, page=1, code="000"):
    root = ET.Element("response")
    header = ET.SubElement(root, "header")
    ET.SubElement(header, "resultCode").text = code
    body = ET.SubElement(root, "body")
    ET.SubElement(body, "totalCount").text = str(len(rows) if total is None else total)
    ET.SubElement(body, "pageNo").text = str(page)
    items = ET.SubElement(body, "items")
    for row in rows:
        item = ET.SubElement(items, "item")
        for key, value in row.items():
            ET.SubElement(item, key).text = value
    return ET.tostring(root)


class CollectorTests(unittest.TestCase):
    def test_key_not_printed_and_encoding_is_normalized(self):
        with tempfile.TemporaryDirectory() as temp, patch.dict(c.os.environ, {"DATA_GO_KR_SERVICE_KEY": ""}):
            path = Path(temp) / ".Renviron"
            path.write_text('DATA_GO_KR_SERVICE_KEY="abc%2Bdef%2Fghi%3D"\n', encoding="utf-8")
            self.assertEqual(c.read_key(path), "abc+def/ghi=")
            path.write_text('DATA_GO_KR_SERVICE_KEY="private invalid value"', encoding="utf-8")
            with self.assertRaises(c.CollectionError) as error:
                c.read_key(path)
            self.assertNotIn("private", str(error.exception))

    def test_months_and_transaction_validation(self):
        self.assertEqual(c.month_range("202312", "202402"), ["202312", "202401", "202402"])
        with self.assertRaises(c.CollectionError):
            c.month_range("202413", "202501")
        self.assertEqual(c.normalize(transaction(), "202401")["price"], 12000)
        self.assertEqual(c.normalize(transaction(), "202401")["juso_jibun"], "A1-2Apartment")
        for row in (transaction(sggCd="11110"), transaction(dealMonth="2"), transaction(excluUseAr="nan")):
            with self.assertRaises(c.CollectionError):
                c.normalize(row, "202401")

    def test_cancellation_flag_date_and_unknown_schema(self):
        self.assertFalse(c.is_cancelled(transaction()))
        self.assertTrue(c.is_cancelled(transaction(cdealType="O")))
        self.assertTrue(c.is_cancelled(transaction(cdealDay="2024.01.31")))
        with self.assertRaises(c.CollectionError):
            c.is_cancelled(transaction(cdealType="NEW"))
        with self.assertRaises(c.CollectionError):
            c.is_cancelled({})

    def test_api_errors_and_page_mismatch_are_rejected(self):
        for payload in (b"not xml", response([], code="30"), response([], page=2)):
            with self.assertRaises(c.CollectionError):
                c.parse_page(payload, 1)

    def test_pagination_excludes_cancelled_but_preserves_real_duplicate_rows(self):
        with tempfile.TemporaryDirectory() as temp, patch.object(c.time, "sleep"):
            path = Path(temp)
            def request(key, month, page):
                return response([transaction(), transaction()] if page == 1 else [transaction(cdealType="O")], total=3, page=page)
            result = c.collect("202401", "202401", path, "neverlogged", requester=request)
            self.assertEqual((result["source_total_rows"], result["cancelled_rows"], result["active_rows"]), (3, 1, 2))
            lines = (path / "transactions.csv").read_text().splitlines()
            self.assertEqual(lines[1], lines[2])
            self.assertNotIn("neverlogged", (path / "manifest.json").read_text())
            def no_request(*args):
                self.fail("resume should verify the completed cache without network calls")
            resumed = c.collect("202401", "202401", path, "neverlogged", resume=True, requester=no_request)
            self.assertEqual(resumed["completed_at_utc"], result["completed_at_utc"])
            (path / "monthly/202401.csv").write_text("corrupted")
            with self.assertRaises(c.CollectionError):
                c.collect("202401", "202401", path, "neverlogged", resume=True, requester=no_request)

    def test_changing_counts_do_not_publish_partial_collection(self):
        with tempfile.TemporaryDirectory() as temp, patch.object(c.time, "sleep"):
            path = Path(temp)
            def request(key, month, page):
                return response([transaction()], total=2 if page == 1 else 3, page=page)
            with self.assertRaises(c.CollectionError):
                c.collect("202401", "202401", path, "key", requester=request)
            self.assertFalse((path / "transactions.csv").exists())
            self.assertFalse((path / "transactions.metadata.json").exists())


if __name__ == "__main__":
    unittest.main()
