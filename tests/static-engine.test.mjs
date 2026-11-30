import test from "node:test";
import assert from "node:assert/strict";
import fs from "node:fs";
import path from "node:path";
import crypto from "node:crypto";
import { performance } from "node:perf_hooks";

import {
  analyze,
  monthlySeries,
  linearFit,
  apartmentPca,
  densitySeries,
} from "../static/engine.mjs";

const ROOT = path.resolve(import.meta.dirname, "..");
const STATIC_DATA_DIR = path.join(ROOT, "static", "data");
const GOLDEN_PATH = path.join(ROOT, "artifacts", "static-parity", "r-golden.json");

const manifest = JSON.parse(fs.readFileSync(path.join(STATIC_DATA_DIR, "manifest.json"), "utf8"));
const snapshotPath = path.join(STATIC_DATA_DIR, manifest.file);
const snapshotRaw = fs.readFileSync(snapshotPath);
const tParseStart = performance.now();
const snapshot = JSON.parse(snapshotRaw.toString("utf8"));
const parseMs = performance.now() - tParseStart;
const golden = JSON.parse(fs.readFileSync(GOLDEN_PATH, "utf8"));

function md5Hex(buf) {
  return crypto.createHash("md5").update(buf).digest("hex");
}

function assertClose(actual, expected, tol, label) {
  assert.ok(
    typeof actual === "number" && Number.isFinite(actual),
    `${label}: actual is not finite (${actual})`
  );
  assert.ok(
    Math.abs(actual - expected) <= tol,
    `${label}: |${actual} - ${expected}| = ${Math.abs(actual - expected)} > ${tol}`
  );
}

test("exported static manifest, checksums, boundary copy, and public-only metadata", () => {
  const actualMd5 = md5Hex(snapshotRaw);
  assert.equal(manifest.file, `snapshot.${actualMd5}.json`);
  assert.equal(snapshot.schemaVersion, 1);
  assert.equal(manifest.rows, 85544);
  assert.equal(manifest.apartments, 326);
  assert.equal(manifest.grids, 123);
  assert.equal(manifest.sourceRows, 85662);
  assert.equal(manifest.missingCoordinates, 118);
  assert.equal(manifest.dateMin, "2013-01-02");
  assert.equal(manifest.dateMax, "2026-11-27");
  assert.equal(manifest.builtMin, 1984);
  assert.equal(manifest.builtMax, 2026);
  assert.equal(manifest.areaMin, 13);
  assert.equal(manifest.areaMax, 204);
  assert.equal(manifest.boundaryFile, "boundary.geojson");
  assert.equal(typeof manifest.updatedAt, "string");
  assert.equal(typeof manifest.source, "string");

  assert.equal(snapshot.rows.length, 85544);
  assert.equal(snapshot.apartments.length, 326);
  assert.equal(snapshot.grids.length, 123);

  // Boundary & attribution exact byte copy
  const srcBnd = fs.readFileSync(path.join(ROOT, "app", "data", "siheung-boundary.geojson"));
  const dstBnd = fs.readFileSync(path.join(STATIC_DATA_DIR, "boundary.geojson"));
  assert.equal(md5Hex(dstBnd), md5Hex(srcBnd));

  const srcDoc = fs.readFileSync(path.join(ROOT, "app", "data", "BOUNDARY_SOURCE.md"));
  const dstDoc = fs.readFileSync(path.join(STATIC_DATA_DIR, "BOUNDARY_SOURCE.md"));
  assert.equal(md5Hex(dstDoc), md5Hex(srcDoc));

  // Public metadata only: no local filesystem paths or secret patterns
  const metaText = JSON.stringify(snapshot.metadata);
  assert.equal(snapshot.metadata.source_type, "molit_api");
  assert.equal(snapshot.metadata.collection.api_name, "RTMSDataSvcAptTradeDev");
  assert.equal(snapshot.metadata.geocoding.provider, "kakao_local_address");
  assert.equal(snapshot.metadata.snapshot_rds_md5, golden.snapshot_rds_md5);
  assert.ok(!/[A-Za-z]:\\/.test(metaText), "metadata must not leak Windows paths");
  assert.ok(!/monthly\/|raw\/|review-evidence\.md|\.rds|\.csv/i.test(metaText), "metadata must not leak local filenames");
  assert.ok(!/KAKAO_REST_API_KEY|DATA_GO_KR/i.test(metaText), "metadata must not leak key names/values");
});

test("stable apartment IDs, row schema, numeric precision, and raw duplicate preservation", () => {
  const ids = new Set();
  const gridSet = new Set(snapshot.grids.map((g) => g.id));
  for (const a of snapshot.apartments) {
    assert.ok(!ids.has(a.id), `duplicate apt id: ${a.id}`);
    ids.add(a.id);
    assert.ok(gridSet.has(a.gridId), `missing gridId: ${a.gridId}`);
    assert.ok(Number.isFinite(a.lon) && Number.isFinite(a.lat));
    assert.ok(typeof a.source === "string" && a.source.length > 0);
  }
  assert.equal(ids.size, 326);

  const SQM_PER_PYEONG = 3.305785;
  const seenRows = new Set();
  let dupCount = 0;
  for (const r of snapshot.rows) {
    assert.equal(r.length, 7);
    assert.ok(Number.isInteger(r[0]) && r[0] >= 0 && r[0] < 326);
    assert.ok(/^\d{4}-\d{2}-\d{2}$/.test(r[1]));
    const expectedPy = r[4] / (r[2] / SQM_PER_PYEONG);
    assertClose(r[5], expectedPy, 1e-6, "py precision");
    const key = r.join("|");
    if (seenRows.has(key)) dupCount++;
    else seenRows.add(key);
  }
  // Exact raw duplicates must not be dropped (204 retained in snapshot metadata; key-level check >= 204)
  assert.ok(dupCount >= snapshot.metadata.quality.duplicate_source_rows_retained);
});

test("full parity against independent R golden fixture across all 7 real scenarios", () => {
  for (const sc of golden.scenarios) {
    const res = analyze(snapshot, sc.filters);

    assert.equal(res.baseline.length, sc.counts.baseline, `${sc.name}: baseline count`);
    assert.equal(res.candidates.length, sc.counts.candidates, `${sc.name}: candidates count`);
    assert.equal(res.selected.length, sc.counts.selected, `${sc.name}: selected count`);
    assert.equal(res.summary.count, sc.counts.selected, `${sc.name}: summary.count`);
    assert.equal(res.summary.apartments, sc.counts.selectedApartments, `${sc.name}: summary.apartments`);

    if (sc.counts.selectedMean === null) {
      assert.equal(res.summary.mean, null, `${sc.name}: mean null`);
    } else {
      assertClose(res.summary.mean, sc.counts.selectedMean, 1e-9, `${sc.name}: summary.mean`);
    }

    // apartmentCounts must match R candidate counts verbatim
    assert.deepEqual(
      Object.keys(res.apartmentCounts).sort(),
      Object.keys(sc.apartmentCounts).sort(),
      `${sc.name}: apartmentCounts keys`
    );
    for (const [k, v] of Object.entries(sc.apartmentCounts)) {
      assert.equal(res.apartmentCounts[k], v, `${sc.name}: apartmentCounts[${k}]`);
    }

    // Monthly series parity
    const ms = monthlySeries(snapshot, res.selected);
    assert.equal(ms.length, sc.monthly.length, `${sc.name}: monthly length`);
    for (let i = 0; i < ms.length; i++) {
      assert.equal(ms[i].month, sc.monthly[i].month, `${sc.name}: month[${i}]`);
      assert.equal(ms[i].n, sc.monthly[i].n, `${sc.name}: month n[${i}]`);
      assertClose(ms[i].price, sc.monthly[i].price, 1e-9, `${sc.name}: month price[${i}]`);
    }

    // Linear fit OLS parity
    const lf = linearFit(ms);
    assert.equal(lf.length, sc.linearFit.length, `${sc.name}: linearFit length`);
    for (let i = 0; i < lf.length; i++) {
      assert.equal(lf[i].month, sc.linearFit[i].month, `${sc.name}: linearFit month[${i}]`);
      assertClose(lf[i].price, sc.linearFit[i].price, 1e-8, `${sc.name}: linearFit price[${i}]`);
    }

    // Exact sign-invariant PCA + biplot loading scale parity
    const pca = apartmentPca(snapshot, res.selected);
    if (sc.pca === null) {
      assert.equal(pca, null, `${sc.name}: pca should be null`);
    } else {
      assert.ok(pca !== null, `${sc.name}: pca should not be null`);
      assert.equal(pca.points.length, sc.pca.points.length, `${sc.name}: pca point count`);
      assert.equal(pca.loadings.length, sc.pca.loadings.length, `${sc.name}: pca loading count`);
      assertClose(pca.variance[0], sc.pca.variance[0], 1e-10, `${sc.name}: variance[0]`);
      assertClose(pca.variance[1], sc.pca.variance[1], 1e-10, `${sc.name}: variance[1]`);

      // Match points by apt_id and determine global axis sign s1, s2 in {-1, +1}
      const rMap = new Map(sc.pca.points.map((p) => [p.id, p]));
      const rLoadMap = new Map(sc.pca.loadings.map((l) => [l.feature, l]));

      let s1 = 1;
      let s2 = 1;
      let maxAbs1 = 0;
      let maxAbs2 = 0;
      for (const p of pca.points) {
        const rp = rMap.get(p.id);
        assert.ok(rp, `${sc.name}: missing PCA apt ${p.id}`);
        if (Math.abs(rp.PC1) > maxAbs1) {
          maxAbs1 = Math.abs(rp.PC1);
          s1 = Math.sign(p.PC1 * rp.PC1) || 1;
        }
        if (Math.abs(rp.PC2) > maxAbs2) {
          maxAbs2 = Math.abs(rp.PC2);
          s2 = Math.sign(p.PC2 * rp.PC2) || 1;
        }
      }

      for (const p of pca.points) {
        const rp = rMap.get(p.id);
        assertClose(p.PC1 * s1, rp.PC1, 1e-8, `${sc.name}: PC1(${p.id})`);
        assertClose(p.PC2 * s2, rp.PC2, 1e-8, `${sc.name}: PC2(${p.id})`);
      }
      for (const l of pca.loadings) {
        const rl = rLoadMap.get(l.feature);
        assert.ok(rl, `${sc.name}: missing loading ${l.feature}`);
        assertClose(l.x * s1, rl.x, 1e-8, `${sc.name}: loading.x(${l.feature})`);
        assertClose(l.y * s2, rl.y, 1e-8, `${sc.name}: loading.y(${l.feature})`);
      }

      // Check disambiguated labels on duplicate_names_pca
      if (sc.name === "duplicate_names_pca") {
        const names = pca.points.map((p) => p.name);
        assert.equal(new Set(names).size, names.length, "PCA duplicate names must be unique");
        const dongjinLabels = names.filter((nm) => nm.startsWith("동진"));
        assert.ok(
          dongjinLabels.some((nm) => nm.includes("신천동") && nm.includes("858")),
          `cross-dong duplicate should include dong+jibun: ${dongjinLabels}`
        );
        const supsokLabels = names.filter((nm) => nm.startsWith("숲속마을"));
        assert.ok(
          supsokLabels.some((nm) => nm.includes("806")) && supsokLabels.some((nm) => nm.includes("807")),
          `same-dong duplicate should disambiguate jibun: ${supsokLabels}`
        );
      }
    }

    // KDE density parity vs R stats::density(py, bw="nrd0", n=256, cut=3)
    const dens = densitySeries(snapshot, res.selected);
    if (sc.density.points.length === 0) {
      assert.equal(dens.points.length, 0, `${sc.name}: empty density`);
    } else {
      assertClose(dens.mean, sc.density.mean, 1e-9, `${sc.name}: density mean`);
      assert.equal(dens.points.length, 256, `${sc.name}: density grid length`);
      assertClose(dens.points[0].x, sc.density.minX, 1e-7, `${sc.name}: density minX`);
      assertClose(dens.points[255].x, sc.density.maxX, 1e-7, `${sc.name}: density maxX`);

      // Compute relative L2 difference against R's exact density grid & check integral ~ 1
      let sqDiff = 0;
      let sqRef = 0;
      let area = 0;
      for (let i = 0; i < 256; i++) {
        const diff = dens.points[i].y - sc.density.points[i].y;
        sqDiff += diff * diff;
        sqRef += sc.density.points[i].y * sc.density.points[i].y;
        if (i > 0) {
          area += 0.5 * (dens.points[i].y + dens.points[i - 1].y) * (dens.points[i].x - dens.points[i - 1].x);
        }
      }
      const relL2 = Math.sqrt(sqDiff / sqRef);
      assert.ok(relL2 < 0.005, `${sc.name}: KDE relative L2 error ${relL2} >= 0.005`);
      assertClose(area, 1.0, 0.01, `${sc.name}: KDE integral`);
    }
  }
});

test("edge cases: date/area/built bounds, empty results, multiple IDs, duplicate rows, constant PCA", () => {
  const synth = {
    apartments: [
      { id: "A1", seq: "1", name: "동일단지", dong: "은행동", jibun: "10", year: 2020, lon: 126.8, lat: 37.4, gridId: "g1", source: "legacy_cache" },
      { id: "A2", seq: "2", name: "동일단지", dong: "은행동", jibun: "20", year: 2020, lon: 126.8, lat: 37.4, gridId: "g1", source: "legacy_cache" },
      { id: "A3", seq: "3", name: "동일단지", dong: "배곧동", jibun: "30", year: 2020, lon: 126.7, lat: 37.3, gridId: "g2", source: "kakao_verified" },
    ],
    grids: [
      { id: "g1", ring: [[126.8, 37.4], [126.81, 37.4], [126.81, 37.41], [126.8, 37.41], [126.8, 37.4]] },
      { id: "g2", ring: [[126.7, 37.3], [126.71, 37.3], [126.71, 37.31], [126.7, 37.31], [126.7, 37.3]] },
    ],
    // Includes exact duplicate row on A1 (rows 0 and 1 identical)
    rows: [
      [0, "2024-01-15", 84, 10, 50000, 1967.73, 2020],
      [0, "2024-01-15", 84, 10, 50000, 1967.73, 2020],
      [1, "2024-02-10", 84, 15, 60000, 2361.27, 2020],
      [2, "2024-03-05", 84, 20, 70000, 2754.82, 2020],
    ],
  };

  // Invalid ranges -> empty
  assert.equal(analyze(synth, { area: [90, 80], built: [2000, 2025], dates: ["2024-01-01", "2024-12-31"] }).selected.length, 0);
  assert.equal(analyze(synth, { area: [10, 100], built: [2025, 2020], dates: ["2024-01-01", "2024-12-31"] }).selected.length, 0);
  assert.equal(analyze(synth, { area: [10, 100], built: [2000, 2025], dates: ["2024-05-01", "2024-01-01"] }).selected.length, 0);
  assert.equal(analyze(synth, { area: [10, 100], built: [2000, 2025], dates: ["2024-02-30", "2024-03-01"] }).selected.length, 0);

  // Inclusive exact date bound + duplicate row preservation
  const exactDay = analyze(synth, { area: [84, 84], built: [2020, 2020], dates: ["2024-01-15", "2024-01-15"] });
  assert.deepEqual(exactDay.selected, [0, 1]);
  assert.equal(exactDay.summary.count, 2);
  assert.equal(exactDay.summary.apartments, 1);
  assert.equal(linearFit(monthlySeries(synth, exactDay.selected)).length, 0);
  assert.equal(densitySeries(synth, exactDay.selected).points.length, 0);
  assert.equal(apartmentPca(synth, exactDay.selected), null);

  // Multiple IDs + dong: apartmentCounts reflects candidates (both A1 and A2 in 은행동)
  const dongSel = analyze(synth, {
    area: [10, 100],
    built: [2000, 2025],
    dates: ["2024-01-01", "2024-12-31"],
    dong: "은행동",
    apartmentIds: ["A1"],
  });
  assert.deepEqual(dongSel.apartmentCounts, { A1: 2, A2: 1 });
  assert.deepEqual(dongSel.selected, [0, 1]);

  // Constant PCA: con_year and area are constant (2020, 84), floor and py vary -> 2 loadings!
  const all = analyze(synth, { area: [10, 100], built: [2000, 2025], dates: ["2024-01-01", "2024-12-31"] });
  const pca2 = apartmentPca(synth, all.selected);
  assert.ok(pca2 !== null);
  assert.deepEqual(pca2.loadings.map((l) => l.feature), ["floor", "py"]);
  assert.equal(new Set(pca2.points.map((p) => p.name)).size, 3);

  // Only 1 varying feature -> null
  const oneVar = {
    ...synth,
    rows: [
      [0, "2024-01-15", 84, 10, 50000, 1967.73, 2020],
      [1, "2024-02-10", 84, 10, 60000, 2361.27, 2020],
      [2, "2024-03-05", 84, 10, 70000, 2754.82, 2020],
    ],
  };
  assert.equal(apartmentPca(oneVar, [0, 1, 2]), null);

  // Empty indices
  assert.deepEqual(monthlySeries(synth, []), []);
  assert.deepEqual(linearFit([]), []);
  assert.equal(apartmentPca(synth, []), null);
  assert.deepEqual(densitySeries(synth, []), { points: [], mean: null });
});

test("performance benchmark on real 85,544-row snapshot", () => {
  const fullFilters = {
    area: [13, 204],
    built: [1984, 2026],
    dates: ["2013-01-02", "2026-11-27"],
    dong: "",
    apartmentIds: [],
    gridIds: [],
  };

  // Warmup
  const warm = analyze(snapshot, fullFilters);
  monthlySeries(snapshot, warm.selected);
  apartmentPca(snapshot, warm.selected);
  densitySeries(snapshot, warm.selected);

  const runs = 5;
  const bench = (fn) => {
    const t0 = performance.now();
    let res;
    for (let i = 0; i < runs; i++) res = fn();
    return { ms: (performance.now() - t0) / runs, res };
  };

  const bAnalyze = bench(() => analyze(snapshot, fullFilters));
  const bMonthly = bench(() => monthlySeries(snapshot, bAnalyze.res.selected));
  const bFit = bench(() => linearFit(bMonthly.res));
  const bPca = bench(() => apartmentPca(snapshot, bAnalyze.res.selected));
  const bDens = bench(() => densitySeries(snapshot, bAnalyze.res.selected));

  console.log(
    JSON.stringify(
      {
        rows: snapshot.rows.length,
        jsonSizeMB: Number((snapshotRaw.length / (1024 * 1024)).toFixed(2)),
        jsonParseMs: Number(parseMs.toFixed(2)),
        analyzeMs: Number(bAnalyze.ms.toFixed(2)),
        monthlySeriesMs: Number(bMonthly.ms.toFixed(2)),
        linearFitMs: Number(bFit.ms.toFixed(3)),
        apartmentPcaMs: Number(bPca.ms.toFixed(2)),
        densitySeriesMs: Number(bDens.ms.toFixed(2)),
      },
      null,
      2
    )
  );

  // Generous regression ceilings for CI stability while verifying interactive speed
  assert.ok(bAnalyze.ms < 100, `analyze too slow: ${bAnalyze.ms}ms`);
  assert.ok(bMonthly.ms < 100, `monthlySeries too slow: ${bMonthly.ms}ms`);
  assert.ok(bPca.ms < 100, `apartmentPca too slow: ${bPca.ms}ms`);
  assert.ok(bDens.ms < 150, `densitySeries too slow: ${bDens.ms}ms`);
});
