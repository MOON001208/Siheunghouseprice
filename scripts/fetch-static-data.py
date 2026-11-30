"""Reuse the last published verified dataset for code-only deployments."""
import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import tempfile
import time
import urllib.request

ROOT=Path(__file__).resolve().parents[1]
BASE="https://moon001208.github.io/Siheunghouseprice/data/"

def fetch_bytes(name):
    url=BASE+name+("?refresh="+str(time.time_ns()) if name=="manifest.json" else "")
    request=urllib.request.Request(url,headers={"Cache-Control":"no-cache","Pragma":"no-cache"})
    with urllib.request.urlopen(request,timeout=30) as response:
        payload=response.read(24_000_001)
    if len(payload)>24_000_000:raise ValueError("Published data exceeded the expected size")
    return payload

def reuse(output,fetcher=fetch_bytes):
    manifest_raw=fetcher("manifest.json")
    manifest=json.loads(manifest_raw)
    filename=manifest.get("file","")
    if not re.fullmatch(r"snapshot\.[a-f0-9]{32}\.json",filename) or manifest.get("boundaryFile")!="boundary.geojson":
        raise ValueError("Unexpected published manifest paths")
    files={filename:fetcher(filename),"boundary.geojson":fetcher("boundary.geojson"),"BOUNDARY_SOURCE.md":fetcher("BOUNDARY_SOURCE.md")}
    if hashlib.md5(files[filename]).hexdigest()!=filename.split(".")[1]:raise ValueError("Published snapshot checksum mismatch")
    data=json.loads(files[filename])
    if data.get("schemaVersion")!=1 or len(data["rows"])!=manifest["rows"] or len(data["apartments"])!=manifest["apartments"] or len(data["grids"])!=manifest["grids"]:
        raise ValueError("Published snapshot counts do not match its manifest")
    boundary=json.loads(files["boundary.geojson"])
    if boundary.get("type")!="FeatureCollection" or len(boundary.get("features",[]))!=1:raise ValueError("Unexpected published city boundary")
    output=Path(output);output.mkdir(parents=True,exist_ok=True)
    # Validate the entire download before touching any existing output.
    for name,payload in [*files.items(),("manifest.json",manifest_raw)]:
        descriptor,stage=tempfile.mkstemp(dir=output,prefix="reuse-",suffix=".tmp")
        try:
            with os.fdopen(descriptor,"wb") as stream:stream.write(payload)
            os.replace(stage,output/name)
        finally:
            if os.path.exists(stage):os.unlink(stage)
    for previous in output.glob("snapshot.*.json"):
        if previous.name!=filename:previous.unlink()
    return manifest

if __name__=="__main__":
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output",type=Path,default=ROOT/"static/data")
    args=parser.parse_args()
    try:
        m=reuse(args.output)
        print(f"Reused published verified data: {m['rows']} rows / {m['apartments']} apartments; zero MOLIT/Kakao requests")
    except Exception:
        raise SystemExit("Could not verify the last published dataset; existing data left intact") from None
