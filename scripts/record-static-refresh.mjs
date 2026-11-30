// A small weekly audit record also keeps successful data-refresh activity visible.
import { readFile, writeFile, mkdir } from "node:fs/promises";
import { fileURLToPath } from "node:url";
const root=fileURLToPath(new URL("../",import.meta.url));
const manifest=JSON.parse(await readFile(`${root}static/data/manifest.json`,"utf8"));
const record={validatedAt:new Date().toISOString(),dataGeneratedAt:manifest.updatedAt,
  snapshot:manifest.file,rows:manifest.rows,apartments:manifest.apartments,grids:manifest.grids,
  sourceRows:manifest.sourceRows,missingCoordinates:manifest.missingCoordinates,dateMax:manifest.dateMax};
if(process.env.GITHUB_RUN_ID)record.workflowRun=`https://github.com/${process.env.GITHUB_REPOSITORY}/actions/runs/${process.env.GITHUB_RUN_ID}`;
await mkdir(`${root}automation`,{recursive:true});
await writeFile(`${root}automation/last-validated-refresh.json`,JSON.stringify(record,null,2)+"\n");
console.log("Recorded validated refresh metadata; public site promotion remains the final workflow step");
