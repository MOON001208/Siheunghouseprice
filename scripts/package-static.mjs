import { mkdir, copyFile, cp, readFile, readdir } from "node:fs/promises";
import { fileURLToPath } from "node:url";
import path from "node:path";
const root = fileURLToPath(new URL("../", import.meta.url));
const output = path.resolve(root, process.argv[2] || "artifacts/static-site");
if (!output.startsWith(path.resolve(root,"artifacts")+path.sep)) throw new Error("Site output must stay inside artifacts");
const names=["index.html","styles.css","main.mjs","plots.mjs","engine.mjs","worker.mjs","icon.svg",".nojekyll"];
const manifest=JSON.parse(await readFile(`${root}static/data/manifest.json`,"utf8"));
if (!/^snapshot\.[a-f0-9]{32}\.json$/.test(manifest.file)) throw new Error("Invalid snapshot path");
await mkdir(output,{recursive:true});
// A fresh directory prevents accidentally publishing stale or non-allowlisted assets.
if ((await readdir(output)).length) throw new Error("Package output must be empty; choose a fresh directory");
for(const name of names)await copyFile(`${root}static/${name}`,path.join(output,name));
await cp(`${root}static/vendor`,path.join(output,"vendor"),{recursive:true});
await mkdir(path.join(output,"data"));
for(const name of[manifest.file,"manifest.json","boundary.geojson","BOUNDARY_SOURCE.md"])await copyFile(`${root}static/data/${name}`,path.join(output,"data",name));
console.log(`Packaged static site: ${manifest.rows} rows, ${manifest.apartments} apartments; credentials and development files excluded`);
