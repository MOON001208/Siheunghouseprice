import { mkdir, copyFile, cp, readFile } from "node:fs/promises";
import { fileURLToPath } from "node:url";
const root = fileURLToPath(new URL("../", import.meta.url));
const files = [
  ["leaflet/dist/leaflet.js", "leaflet.js"], ["leaflet/dist/leaflet.css", "leaflet.css"],
  ["leaflet/LICENSE", "LEAFLET-LICENSE"],
  ["leaflet.markercluster/dist/leaflet.markercluster.js", "markercluster.js"],
  ["leaflet.markercluster/dist/MarkerCluster.css", "MarkerCluster.css"],
  ["leaflet.markercluster/dist/MarkerCluster.Default.css", "MarkerCluster.Default.css"],
  ["leaflet.markercluster/MIT-LICENCE.txt", "MARKERCLUSTER-LICENSE"]
];
for (const [name, version] of [["leaflet", "1.9.4"], ["leaflet.markercluster", "1.5.3"]]) {
  const pkg = JSON.parse(await readFile(`${root}static/node_modules/${name}/package.json`, "utf8"));
  if (pkg.version !== version) throw new Error(`Unexpected ${name} version`);
}
await mkdir(`${root}static/vendor`, { recursive: true });
for (const [from, to] of files) await copyFile(`${root}static/node_modules/${from}`, `${root}static/vendor/${to}`);
await cp(`${root}static/node_modules/leaflet/dist/images`, `${root}static/vendor/images`, { recursive: true });
console.log("Prepared pinned local Leaflet and markercluster assets, including licenses");
