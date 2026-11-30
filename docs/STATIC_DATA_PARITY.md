# Static Data Export & Pure JS Analysis Engine Parity Report

**Date:** 2026-11-30  
**Source Snapshot:** `app/data/snapshot.rds` (MD5 `8194d3e0fe255a05c7f7c6eeb0af3dfe`, `85,544` rows / `326` apartments / `123` grids)  
**Exporter:** `scripts/export-static.R`  
**Analysis Engine:** `static/engine.mjs` (pure ES module, zero dependencies, zero DOM access)  
**Test Suite:** `tests/static-engine.test.mjs` (`node --test`, Node `v24.12.0`, `5/5` passed)  
**Golden R Parity Fixture:** `artifacts/static-parity/r-golden.json` (generated via `artifacts/static-parity/generate-golden.R` calling `app/R/data.R` + `app/R/charts.R`)  

---

## 1. Static Data Contract & Export Verification

Command: `Rscript scripts/export-static.R [snapshot.rds outputDirectory]` (defaults: `app/data/snapshot.rds`, `static/data`; offline only, zero external API calls).

### Generated Files (`static/data/`)

| File | Size | MD5 / Verification | Notes |
|---|---:|---|---|
| `snapshot.2b7e3a2f4126e729ce4a0705f5c5c8da.json` | `5,981,521 B` (`5.70 MB` raw; `1,626.8 KB` gzip-9) | Content MD5 matches filename (`2b7e3a2f4126e729ce4a0705f5c5c8da`); deterministic across repeat/CLI runs | Compact `schemaVersion: 1` JSON; `85,544` rows (including all `204` retained exact duplicates), `326` apartments, `123` grids |
| `manifest.json` | `471 B` | Published **last** via atomic write after offline JSON & checksum verification | Contains `file`, `rows`, `apartments`, `grids`, `dateMin`, `dateMax`, `builtMin`, `builtMax`, `areaMin`, `areaMax`, `updatedAt`, `source`, `missingCoordinates`, `sourceRows`, `boundaryFile` |
| `boundary.geojson` | `9,314 B` | Exact byte copy of `app/data/siheung-boundary.geojson` (MD5 verified) | SGIS / `vuski/admdongkor` 2026-10-01 display boundary |
| `BOUNDARY_SOURCE.md` | `1,337 B` | Exact byte copy of `app/data/BOUNDARY_SOURCE.md` (MD5 verified) | CC BY 4.0 / KOGL Type 1 attribution |

### Schema Details
- **`apartments` (`326` entries, 0-based stable index `0..325`):** Ordered deterministically by `(dong, name, jibun, id)` matching `app/R/server.R` `apartment_choices()`. Each item: `{ id, seq, name, dong, jibun, year, lon, lat, gridId, source }` (full IEEE-754 precision via `digits = NA`).
- **`grids` (`123` entries):** Sorted by `id`; each item: `{ id, ring: [[lng, lat], ...] }`.
- **`rows` (`85,544` entries):** Compact 7-element tuples `[apartmentIndex, dateISO, area, floor, price, py, con_year]` serialized at full `%.17g` precision (`abs(py - price / (area / 3.305785)) <= 1e-6` across all `85,544` rows).
- **`metadata`:** Preserves public MOLIT API collection provenance, Kakao geocoding provenance, `source_hashes`, `snapshot_rds_md5`, and `quality` counts while stripping bulky local `monthly`/`raw_pages` file paths and `evidence_path` so **zero local filesystem paths or credentials** appear anywhere in static JSON.
- **`manifest.json` slider bounds:** `areaMin = floor(min(area))` (`13`), `areaMax = ceiling(max(area))` (`204`), `builtMin = 1984`, `builtMax = 2026`, `dateMin = "2013-01-02"`, `dateMax = "2026-11-27"` — matching `app/R/ui.R` defaults so initial inclusive filters select all `85,544` rows.

---

## 2. Engine API Contract (`static/engine.mjs`)

All functions run identically in Node.js and modern browsers with zero external imports and zero DOM access (internal read-only lookup arrays are memoized per `data` object via `WeakMap` without mutating `data`):

- **`analyze(data, filters)`**
  - `filters`: `{ area: [min, max], built: [min, max], dates: [ISO, ISO], dong: '', apartmentIds: [], gridIds: [] }`
  - Returns `{ baseline, candidates, selected, apartmentCounts, summary: { count, apartments, mean } }`.
  - Exact inclusive semantics matching `app/R/data.R` `filter_transactions()`: invalid/reversed ranges or invalid calendar dates return empty arrays and `mean: null`. `baseline` applies `area/built/dates`; `candidates` adds `dong`; `apartmentCounts` counts `candidates` by `apt.id` (keeping unselected markers clickable); `selected` adds `apartmentIds` and `gridIds`; `summary.mean` is mean `py` of `selected` (`null` if empty).
- **`monthlySeries(data, indices)`**
  - Returns `[{ month: 'YYYY-MM-01', price, n }]` sorted ascending by `month`, matching `app/R/data.R` `monthly_prices()`.
- **`linearFit(series)`**
  - Equal-weight OLS over observed monthly means on UTC day numbers (identical to R's `as.numeric(as.Date(month))` in `ggplot2::geom_smooth(method = "lm", formula = y ~ x)`). Returns endpoint pair `[{ month, price }, { month, price }]` or `[]` for `< 2` distinct months.
- **`apartmentPca(data, indices)`**
  - Real standardized PCA over per-apartment mean `["con_year", "floor", "py", "area"]` using sample SD (`n - 1`) and exact cyclic Jacobi eigendecomposition on the `p × p` (`p <= 4`) correlation matrix.
  - Returns `null` for `< 3` apartments, `< 2` varying features, or non-finite values (exact match to `app/R/data.R` `apartment_pca()`).
  - Returns `{ points: [{ id, name, PC1, PC2 }], loadings: [{ feature, x, y }], variance: [f1, f2] }`.
  - Biplot loading multiplier matches `app/R/charts.R` lines 122–126 verbatim: `0.65 * min(max|PC1|/max(max|v1|, 1e-10), max|PC2|/max(max|v2|, 1e-10))`.
- **`densitySeries(data, indices)`**
  - Returns `{ points: [{ x, y }], mean }` (`points: []` when `< 2` finite rows or zero variance; `mean: null` when empty).

### Documented Intentional Algorithmic Differences vs R
1. **KDE (`densitySeries` vs R `stats::density`):** Uses R's exact **`bw.nrd0`** bandwidth (`0.9 * min(sd, IQR/1.34) * n^(-0.2)` with exact R Type-7 quartiles) and exact `cut = 3` domain `[min - 3*bw, max + 3*bw]`, evaluated via linear binning + discrete Gaussian kernel convolution (`±4.5 bw`) on **`M = 256`** points (instead of R's `n = 512` FFT). This avoids FFT complexity and keeps runtime under `10 ms` on `85,544` rows while matching R's `stats::density(py, bw = "nrd0", n = 256, cut = 3)` to **`< 0.032%` relative L2 error** across all scenarios.
2. **PCA Duplicate Name Disambiguation:** Matches `app/R/data.R` `name (jibun)` for same-dong duplicate names (e.g. `숲속마을 (806)`, `숲속마을 (807)`), and extends cross-dong duplicate names to `name (dong jibun)` (e.g. `동진 (신천동 858)`, `동진 (포동 13-2)`) so multi-dong selections remain unambiguous.
3. **PCA Axis Sign Convention:** As with any SVD/eigendecomposition, principal component axes are unique up to global sign flip `±1`. `static/engine.mjs` enforces a deterministic sign convention (largest-magnitude loading entry positive) and applies the same sign to both scores and loadings, preserving exact biplot geometry.

---

## 3. R-vs-JS Golden Parity Results (Real 85,544-Row Snapshot)

All 7 real scenarios in `artifacts/static-parity/r-golden.json` achieved **100% exact count & `apartmentCounts` parity** and near-machine-precision numeric parity:

| Scenario | Selected Rows | Apts | Max Monthly Err | Max OLS Err | Max PCA Score Err *(sign-inv)* | Max PCA Loading Err *(sign-inv)* | Max Variance Err | KDE Rel L2 Err *(vs R `density`)* |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| `full_city` (`13..204`, `1984..2026`) | 85,544 | 326 | `7.50e-12` | `2.16e-12` | `7.10e-14` | `4.66e-15` | `9.99e-16` | `0.0319%` (`3.19e-4`) |
| `baegot_dong` (`dong="배곧동"`) | 6,726 | 17 | `5.00e-12` | `4.55e-12` | `4.13e-14` | `2.29e-14` | `2.55e-15` | `0.0187%` (`1.87e-4`) |
| `multi_apt_mixed` (`2026+2025+2017+1998`) | 1,178 | 4 | `5.23e-12` | `4.32e-12` | `1.42e-14` | `5.52e-15` | `1.89e-15` | `0.0146%` (`1.46e-4`) |
| `multi_grid` (2 grids, `1990..2025`) | 4,070 | 18 | `5.23e-12` | `3.18e-12` | `3.61e-14` | `1.17e-14` | `4.44e-16` | `0.0133%` (`1.33e-4`) |
| `dong_with_apt_selection` (`장현동` + 2 apts) | 812 | 2 | `5.00e-12` | `1.25e-12` | `null` (exact) | `null` (exact) | `null` (exact) | `0.0108%` (`1.08e-4`) |
| `single_day_exact_bound` (`2026-11-27`) | 5 | 5 | `3.41e-12` | `[]` (exact) | `5.33e-15` | `1.55e-15` | `8.88e-16` | `0.0038%` (`3.80e-5`) |
| `duplicate_names_pca` (`우남·숲속·동진`) | 2,435 | 6 | `5.00e-12` | `1.02e-12` | `1.73e-14` | `1.47e-14` | `5.11e-15` | `0.0140%` (`1.40e-4`) |

---

## 4. Performance Benchmark (Real 85,544 Rows, Node `v24.12.0`)

Averaged over 5 warmed runs on the full `85,544`-row / `326`-apartment snapshot:

| Operation | Measured Time (ms) | Notes |
|---|---:|---|
| `JSON.parse(snapshot)` (`5.70 MB` raw / `1.59 MB` gzip) | **31.51 ms** | One-time load |
| `analyze(data, fullFilters)` | **4.59 ms** | Single pass over 85,544 rows |
| `monthlySeries(data, all85544)` | **5.56 ms** | 167 monthly buckets |
| `linearFit(167Months)` | **0.133 ms** | Exact UTC-day OLS |
| `apartmentPca(data, all85544)` | **2.16 ms** | 326 apartments, exact Jacobi eigen + biplot scale |
| `densitySeries(data, all85544)` | **9.90 ms** | 256-pt `bw.nrd0` linear-binned Gaussian KDE |
| **Total full-city recompute (`analyze` -> all 3 charts)** | **~22.3 ms** | Interactive (~45 FPS) with zero backend round-trips |

---

## 5. Verification Commands

```sh
Rscript scripts/export-static.R
Rscript artifacts/static-parity/generate-golden.R
node --test tests/static-engine.test.mjs
```

All 5 test blocks in `tests/static-engine.test.mjs` pass (`5 pass, 0 fail`, `~404 ms` total), covering export/manifest/checksum/public-metadata integrity, stable IDs and duplicate preservation, 7-scenario R golden parity, edge cases (invalid/reversed/single-day bounds, empty sets, multi-ID/dong candidate counting, constant PCA features), and real 85,544-row performance ceilings.
