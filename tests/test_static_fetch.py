import hashlib
import importlib.util
import json
from pathlib import Path
import tempfile
import unittest

ROOT=Path(__file__).resolve().parents[1]
spec=importlib.util.spec_from_file_location("static_fetch",ROOT/"scripts/fetch-static-data.py")
module=importlib.util.module_from_spec(spec);spec.loader.exec_module(module)

class StaticFetchTests(unittest.TestCase):
    def fixture(self):
        data=json.dumps(dict(schemaVersion=1,rows=[[0,"2026-11-27",84,10,50000,1967,2020]],apartments=[dict(id="a")],grids=[dict(id="g")])).encode()
        filename=f"snapshot.{hashlib.md5(data).hexdigest()}.json"
        manifest=dict(file=filename,boundaryFile="boundary.geojson",rows=1,apartments=1,grids=1)
        return {"manifest.json":json.dumps(manifest).encode(),filename:data,"boundary.geojson":b'{"type":"FeatureCollection","features":[{}]}',"BOUNDARY_SOURCE.md":b"Attribution"}
    def test_verified_complete_download_promotes_manifest_last(self):
        with tempfile.TemporaryDirectory() as folder:
            files=self.fixture();output=Path(folder);old=output/"snapshot.old.json";old.write_text("old")
            result=module.reuse(output,files.__getitem__)
            self.assertEqual(json.loads((output/"manifest.json").read_text()),result)
            self.assertTrue((output/result["file"]).exists());self.assertFalse(old.exists())
    def test_bad_checksum_preserves_previous_output(self):
        with tempfile.TemporaryDirectory() as folder:
            files=self.fixture();output=Path(folder);(output/"manifest.json").write_text("last good")
            name=json.loads(files["manifest.json"])["file"];files[name]+=b" "
            with self.assertRaises(ValueError):module.reuse(output,files.__getitem__)
            self.assertEqual((output/"manifest.json").read_text(),"last good")
    def test_unsafe_manifest_path_stops_before_followup_download(self):
        with tempfile.TemporaryDirectory() as folder:
            calls=[]
            def fetch(name):
                calls.append(name)
                return b'{"file":"../private","boundaryFile":"boundary.geojson"}'
            with self.assertRaises(ValueError):module.reuse(folder,fetch)
            self.assertEqual(calls,["manifest.json"])

if __name__=="__main__":unittest.main()
