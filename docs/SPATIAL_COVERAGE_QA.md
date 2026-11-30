# Siheung Spatial Coverage, New-Build Completeness, and `ego-browser` QA Report

**Audit Date:** 2026-11-30  
**Target Data Snapshot:** `app/data/snapshot.rds` (schema v2, generated `2026-11-30T09:08:41Z`)  
**Active API Run:** `data/api/current.json` -> `data/api/refresh-20261130` (`RTMSDataSvcAptTradeDev`, `LAWD_CD=41390`, `201301..202611`, completed `2026-11-30T09:04:46Z`)  
**Coordinate Cache Audited:** `아파트위도경도할당.csv` (MD5 `77ad0fd6f8a1070f25965e30f7dde592`)  
**City Boundary Asset Audited:** `app/data/siheung-boundary.geojson` (SGIS / `vuski/admdongkor` 2026-10-01, commit `078ef4ac13b8bfeb215d2eabace49f4fdea71d5e`)  
**Browser QA Engine:** `ego-browser` (`ego-lite` v2.2.1 / Ego Lite `0.6.4.22`) against `http://127.0.0.1:3838/`  

---

## Executive Summary

1. **Snapshot Coverage & Exact Accounting (PASS on math, HIGH-IMPACT COVERAGE GAP):**
   - All checksums, row counts, and exclusion totals match `app/data/snapshot.json` and `data/api/refresh-20261130/transactions.metadata.json` with **zero discrepancies**:
     - `87,726` total MOLIT API rows − `2,064` cancelled rows = **`85,662` active rows** across **`330` distinct complexes** (`juso_jibun` maps **1-to-1** to `apt_seq`; `0` cancelled-only complexes).
     - **`64,761` rows (`75.60%`) / `227` complexes (`68.79%`)** are mapped into `app/data/snapshot.rds` across `95` synthetic 500m EPSG:5179 grids.
     - **`20,901` active rows (`24.40%`) / `103` complexes (`31.21%`)** are excluded solely due to the legacy coordinate cache (`18,414` rows / `95` complexes missing from cache; `2,487` rows / `8` complexes mis-geocoded outside Siheung to Seongnam-si and Ulsan).
2. **Root Causes of Missing Coverage:**
   - **Baegot-dong (`배곧동`) is 0.00% mapped (`0 / 17` complexes, `0 / 6,726` rows):** `배곧동` became a separate legal dong on `2021-07-05`, and every single Baegot complex is missing from `아파트위도경도할당.csv` — accounting for **36.5% of all missing-coordinate rows** and causing `2010–2019` build-year row coverage to collapse to **`38.59%`** (`2015` build year is **`0.00%`**).
   - **4 포동 complexes (`1,140` rows) are pure naming/alias mismatches:** All 4 unused rows in `아파트위도경도할당.csv` are valid in-boundary Siheung coordinates for the exact same `(dong_nm, jibun)` under legacy names (`태현` vs `태헌`, `산과우리들포동태산` vs `태산아파트`).
   - **8 complexes (`2,487` rows) were mis-geocoded outside Siheung:** 7 `은행동` complexes (including 2020 `은계파크자이` 398 rows and `제일풍경채더숲` 109 rows) were geocoded to **Seongnam-si Jungwon-gu Eunhaeng-dong** (`26.7–27.0 km` east), and 1 `신천동` complex (`동진1`) was geocoded to **Ulsan Buk-gu Sincheon-dong** (`292.2 km` southeast), because the legacy geocoder omitted `"시흥시"`.
   - **2020–2026 New-Build Gaps:** For `con_year >= 2020`, `23 / 32` complexes (`2,973 / 3,705` rows, `80.24%`) are mapped, while `9` complexes (`732` rows) are excluded (`2` outside-envelope `은행동`, `7` missing-coordinate). For **`2024–2026`**, only **`1 / 3` complexes (`2 / 13` rows, `15.38%`)** are mapped (`장곡동 942 시흥장현데시앙`, 2 rows), while **2025 `신천역에피트아파트`** (`1,297` units, 8 active sales) and **2026 `시화MTV푸르지오디오션`** (`400` apt units, 3 active sales) are excluded due to missing coordinates.
   - **Important Scope Distinction ("No Recorded Sales" vs "Pipeline Exclusion"):** MOLIT `RTMSDataSvcAptTradeDev` contains **recorded sale transactions only**, NOT an exhaustive municipal apartment inventory. Several newly completed/occupied 2023–2026 Siheung complexes (e.g., `e편한세상 시흥장현 퍼스트베뉴` [2024.07, 431 units], `효성해링턴플레이스 목감역` [2023.11, 145 units], `e편한세상 시흥 더블스퀘어` [2026.06–07, 1,026 units], `시흥 은계 에피트` [2026.10, 218 units]) have **0 rows** in the entire MOLIT XML archive (even cancelled rows) due to resale restrictions or zero recorded resales to date.
3. **Spatial / CRS / Grid / Boundary Validation (PASS — 100% geometric integrity):**
   - **227 / 227 mapped apartments** match independent `EPSG:4326 -> EPSG:5179` 500m grid assignment (`floor(xy / 500) * 500`), sit strictly inside their stored WGS84 and reprojected EPSG:5179 grid polygons (`95 / 95` valid closed `500m × 500m` quads), and fall strictly inside **`app/data/siheung-boundary.geojson`** (`64,761 / 64,761` rows; closest apartment `86.7 m` inside).
   - Across all `239` entries in `아파트위도경도할당.csv`, the coarse envelope (`126.65..126.90 E, 37.28..37.50 N`) has **100% classification agreement** with the real city boundary (`231` inside both, `8` outside both, `0` false positives/negatives).
   - `88 / 95` 500m grids lie wholly within the city boundary and **`7 / 95` straddle** the municipal/coastal edge (`10.8%–93.0%` inside), confirming that grids are synthetic 500m analysis cells rather than official boundaries.
4. **`ego-browser` (`ego-lite`) Real-Pointer Browser QA (PASS with 1 minor UX note + 1 host-DPI screenshot note):**
   - Verified via native pointer events (`mouse.click`, `mouse.move`, `mouse.wheel`, `click`) on a dedicated `ego-browser` tab (TaskSpace `2`, page `p1`): desktop initial load with purple-haloed `시흥시 경계 · 2026.10` + SGIS/vuski CC BY 4.0 attribution, boundary toggle (`2 -> 0 -> 2`), multi-grid selection, apartment cluster expansion, multi-apartment circle-marker selection (`apartments_pane` zIndex `460` beats `grids_pane` `410` with `0` grid bleed-through), auto-switched per-apartment monthly trend + legend + enlarged modal, true same-coordinate spiderfy on `장현동 540`, OSM footprint cross-check on 시화MTV 거북섬 & 장현동 new-builds, and `390×844` mobile layout (`overflowX: false`).
   - **Minor UX finding (from native spiderfy QA):** Selecting one leg of a spiderfied same-coordinate pair triggers `shiny::observe()` to clear and re-add `apt_clusters`, collapsing the spiderfy immediately so picking the second overlapping complex via map requires one extra click on the `2`-cluster (or using the `비교할 아파트` dropdown).
5. **Actionable Path to ~100% MOLIT Coverage:**
   - **103 / 103 (`100%`)** unresolved complexes ALREADY have complete road addresses (`경기도 시흥시 <roadNm> <bonbun>[-<bubun>]`) archived locally in `data/api/refresh-20261130/raw/*.xml`.
   - **`KAKAO_REST_API_KEY` boolean presence check:** `.Renviron` = **`True`** (non-empty), process environment = **`False`** (no secret values inspected or printed).
   - **Minimum geocoding batch:** **99** unique `(dong_nm, jibun)` complexes (or **103** if re-geocoding the 4 포동 aliases uniformly).

---

## 1. Full API-to-Snapshot & Coordinate Cache Reconciliation

### 1.1 Provenance & Checksum Verification

| Artifact | Value / Path | Verified Match |
|---|---|---|
| Active pointer | `data/api/current.json` -> `refresh-20261130` | Yes |
| Active API CSV MD5 | `e72767a04f2a3713708195f60048df40` (`transactions.csv`, `snapshot.json`, `current.json`) | Exact 3-way match |
| Coordinate cache MD5 | `77ad0fd6f8a1070f25965e30f7dde592` (`아파트위도경도할당.csv`, `snapshot.json`) | Exact match |
| Active API date range | `2013-01-02` .. `2026-11-27` (`202611` marked provisional) | Exact match |
| Snapshot date range | `2013-01-02` .. `2026-11-27` | Exact match |

### 1.2 End-to-End Row & Distinct-Complex Funnel

Reproduced independently from `data/api/refresh-20261130/transactions.csv`, `transactions.metadata.json`, `아파트위도경도할당.csv`, and `app/data/snapshot.rds` using exact `scripts/build-functions.R` join logic (`match(raw$juso_jibun, geo[["price_juso.juso_jibun"]])`):

| Pipeline Stage / Status | Rows | % of Active | Distinct `juso_jibun` | Distinct `apt_seq` | % of Active Complexes |
|---|---:|---:|---:|---:|---:|
| MOLIT API total responses (`201301..202611`) | 87,726 | — | — | 330 | — |
| Excluded: Cancelled (`cdealType` / `cdealDay`) | −2,064 | — | — | 0 cancelled-only | — |
| **Active API input (`transactions.csv`)** | **85,662** | **100.00%** | **330** | **330** | **100.00%** |
| Excluded: Invalid date/numeric/text fields | 0 | 0.00% | 0 | 0 | 0.00% |
| Excluded: `missing_not_in_cache` (absent from old CSV) | −18,414 | −21.50% | −95 | −95 | −28.79% |
| &nbsp;&nbsp;↳ *Sub-cause A: 포동 alias/rename already in old cache* | *(−1,140)* | *(−1.33%)* | *(−4)* | *(−4)* | *(−1.21%)* |
| &nbsp;&nbsp;↳ *Sub-cause B: Genuinely absent from old cache* | *(−17,274)* | *(−20.17%)* | *(−91)* | *(−91)* | *(−27.58%)* |
| Excluded: `outside_envelope` (wrong-city mis-geocodes) | −2,487 | −2.90% | −8 | −8 | −2.42% |
| **Included in `app/data/snapshot.rds`** | **64,761** | **75.60%** | **227** | **227** | **68.79%** |

**Join & Key Integrity Findings:**
- Across all `85,662` active rows, `juso_jibun` (`paste0(dong_nm, jibun, apt_nm)`) and `apt_seq` form a **strict 1-to-1 bijection** (`330` unique `juso_jibun`, `330` unique non-empty `apt_seq`, `0` multi-`apt_seq` per `juso_jibun`, `0` multi-`juso_jibun` per `apt_seq`, `0` multi-`con_year` per `juso_jibun`).
- Zero whitespace/punctuation normalization mismatches exist (`0` matches by normalized `juso_jibun`, `0` whitespace characters in `아파트위도경도할당.csv` keys).
- Duplicate source transaction rows: `204` exact duplicate rows in active API (`161` retained in mapped snapshot; intentionally retained because MOLIT lacks a unique per-transaction key).

### 1.3 Audit of All 239 Entries in `아파트위도경도할당.csv`

- **Total rows / unique keys:** `239` (`0` duplicates, `0` NA/non-finite coordinates).
- **Matched to active API & inside Siheung:** `227` complexes (`64,761` rows) -> **included**.
- **Matched to active API & outside coarse envelope (wrong city):** `8` complexes (`2,487` rows) -> **excluded**.
- **Unused in active API (`0` exact-key matches):** **`4` complexes — 100% of which are valid Siheung coordinates for 포동 complexes whose names differ between MOLIT API and the legacy CSV!**

#### Table 1.3a — All 4 Alias / Rename Mismatches (100% of Unused Cache Entries)

| MOLIT Active Complex (`dong_nm`, `jibun`, `apt_nm`) | `apt_seq` | `con_year` | Active Rows | Matching Old Cache Key (same `dong_nm` + `jibun`) | Old Cache `(lon, lat)` | Inside Boundary |
|---|---|---:|---:|---|---|---|
| 포동 `13-3` 태산아파트 | `41390-42` | 1993 | 750 | `포동13-3산과우리들포동태산` | `(126.78310, 37.40738)` | Yes (`0 m` outside) |
| 포동 `1-71` 태헌3차아파트 | `41390-48` | 1992 | 179 | `포동1-71태현아파트3차` | `(126.78630, 37.40852)` | Yes (`0 m` outside) |
| 포동 `1-36` 신관1차아파트 | `41390-40` | 1991 | 128 | `포동1-36태현신관1차아파트` | `(126.78690, 37.40746)` | Yes (`0 m` outside) |
| 포동 `2` 태헌신관2차아파트 | `41390-41` | 1991 | 83 | `포동2태현2` | `(126.78650, 37.40796)` | Yes (`0 m` outside) |
| **Total** | | | **1,140** | | | **4 / 4 inside** |

#### Table 1.3b — All 8 Wrong-City Mis-Geocodes (`outside_envelope`)

| Complex (`dong_nm` `jibun` `apt_nm`) | `apt_seq` | `con_year` | Active Rows | Date Range | Bad Cache `(lon, lat)` | Distance Outside Siheung | Mis-Geocoded City | Archived XML Road Address |
|---|---|---:|---:|---|---|---:|---|---|
| 은행동 `619` 은계센트럴타운 | `41390-2376` | 2017 | 652 | `2018-02-10..2026-11-26` | `(127.16934, 37.46215)` | 26.71 km | 성남시 중원구 은행동 | 경기도 시흥시 은계중앙로 97 |
| **은행동 `647` 은계파크자이** | `41390-2714` | **2020** | **398** | `2021-02-21..2026-11-27` | `(127.17014, 37.46158)` | 26.76 km | 성남시 중원구 은행동 | 경기도 시흥시 은계중앙로 65 |
| 은행동 `546` 대우푸르지오1차 | `41390-57` | 1996 | 380 | `2013-01-24..2026-11-08` | `(127.17236, 37.46198)` | 26.96 km | 성남시 중원구 은행동 | 경기도 시흥시 은행로 122 |
| 은행동 `620` 은계브리즈힐 | `41390-2583` | 2019 | 359 | `2019-04-01..2026-11-23` | `(127.16949, 37.46227)` | 26.73 km | 성남시 중원구 은행동 | 경기도 시흥시 은계중앙로 118 |
| 은행동 `543-1` 대우2차 | `41390-55` | 1997 | 306 | `2013-02-16..2026-11-27` | `(127.17216, 37.46250)` | 26.96 km | 성남시 중원구 은행동 | 경기도 시흥시 은행로144번길 21-1 |
| 신천동 `832-2` 동진1 | `41390-179` | 1990 | 146 | `2013-01-04..2026-10-31` | `(129.34324, 35.64622)` | 292.20 km | 울산광역시 북구 신천동 | 경기도 시흥시 수인로3409번길 48 |
| 은행동 `621` 시흥은계우미린더퍼스트 | `41390-2502` | 2018 | 137 | `2019-04-03..2026-11-03` | `(127.16904, 37.46179)` | 26.67 km | 성남시 중원구 은행동 | 경기도 시흥시 은계중앙로 115 |
| **은행동 `625` 제일풍경채더숲** | `41390-2639` | **2020** | **109** | `2020-05-18..2026-11-14` | `(127.16906, 37.46167)` | 26.67 km | 성남시 중원구 은행동 | 경기도 시흥시 은계중앙로 151 |
| **Total** | | | **2,487** | | | | | **8 / 8 road addresses archived** |

### 1.4 Legal-Dong Coverage Breakdown & Baegot-dong (`배곧동`) Blind Spot

| Legal Dong (`dong_nm`) | Active Rows | Mapped Rows | Missing Rows | Outside Env Rows | Row Cov % | Active Complexes | Mapped | Missing | Outside Env |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| **배곧동** | **6,726** | **0** | **6,726** | 0 | **0.00%** | **17** | **0** | **17** | 0 |
| **은행동** | 8,903 | 4,356 | 2,206 | 2,341 | 48.93% | 36 | 19 | 10 | 7 |
| **거모동** | 3,564 | 1,381 | 2,183 | 0 | 38.75% | 19 | 8 | 11 | 0 |
| **하중동** | 1,860 | 598 | 1,262 | 0 | 32.15% | 7 | 3 | 4 | 0 |
| **포동** | 1,489 | 304 | 1,185 | 0 | 20.42% | 7 | 2 | 5 | 0 |
| 신천동 | 3,749 | 2,579 | 1,024 | 146 | 68.79% | 45 | 29 | 15 | 1 |
| 월곶동 | 7,218 | 6,488 | 730 | 0 | 89.89% | 12 | 8 | 4 | 0 |
| 정왕동 | 26,290 | 25,587 | 703 | 0 | 97.33% | 63 | 60 | 3 | 0 |
| 장현동 | 2,309 | 1,610 | 699 | 0 | 69.73% | 15 | 6 | 9 | 0 |
| 대야동 | 6,306 | 5,689 | 617 | 0 | 90.22% | 26 | 21 | 5 | 0 |
| 조남동 | 2,699 | 2,138 | 561 | 0 | 79.21% | 16 | 13 | 3 | 0 |
| 매화동 | 1,172 | 898 | 274 | 0 | 76.62% | 14 | 10 | 4 | 0 |
| 장곡동 | 4,578 | 4,353 | 225 | 0 | 95.09% | 14 | 11 | 3 | 0 |
| 하상동 | 2,031 | 2,016 | 15 | 0 | 99.26% | 5 | 4 | 1 | 0 |
| 산현동 | 798 | 794 | 4 | 0 | 99.50% | 4 | 3 | 1 | 0 |
| 8 fully covered dongs (`광석·군자·논곡·능곡·도창·목감·미산·죽율`) | 5,568 | 5,568 | 0 | 0 | 100.00% | 30 | 30 | 0 | 0 |
| **Total (23 dongs)** | **85,662** | **64,761** | **18,414** | **2,487** | **75.60%** | **330** | **227** | **95** | **8** |

**Why `배곧동` is 0% mapped:** `배곧동` was officially separated from `정왕동` as a new legal dong on **2021-07-05** (following administrative split on 2018-10-08 and MOIS approval on 2021-04-01). Although `price_last.csv` (`2013..2024`) already contained `14` of the `17` `배곧동` complexes under `배곧동`, `아파트위도경도할당.csv` contains **zero** `배곧동` entries. As a result, major Baegot New Town complexes (`한라비발디캠퍼스` 1–3차 `1,874` rows, `시흥배곧SK뷰` `789` rows, `호반베르디움센트럴파크` `785` rows, `호반베르디움센트로하임` `597` rows, `호반베르디움더프라임` `551` rows, `시흥배곧한신더휴` `403` rows, etc.) are completely absent from the map (visibly appearing as a blank coastal strip inside the purple boundary in `01-desktop-initial-boundary.png`).

### 1.5 Duplicate IDs, Shared Addresses, and Coordinate Collisions

- **Duplicate `(dong_nm, jibun)` across all 330 active complexes:** `2` pairs (both mapped in snapshot):
  1. `장곡동 828` -> `진말대우아파트` (`41390-122`, 194 rows) & `진말우성아파트` (`41390-124`, 218 rows)
  2. `장현동 540` -> `새재마을대동` (`41390-116`, 395 rows) & `새재마을청구` (`41390-117`, 417 rows)
- **Duplicate `(dong_nm, apt_nm)` across all 330 active complexes:** `2` pairs (both mapped in snapshot; cleanly disambiguated by jibun in app picker/labels):
  1. `능곡동 우남퍼스트빌` -> `493` (`41390-1994`, 2011, 173 rows) & `802` (`41390-1926`, 2008, 176 rows)
  2. `장곡동 숲속마을` -> `806` (`41390-120`, 1999, 916 rows) & `807` (`41390-2490`, 1999, 865 rows)
- **Duplicate `apt_nm` across different dongs in snapshot:** `6` names (`극동`, `동진`, `숲속마을`, `영남2`, `우남퍼스트빌`, `장미`) — PCA labels append `(jibun)` and dropdown labels prepend `dong_nm` + `(jibun)`.
- **Exact same-coordinate `(lon, lat)` collisions in snapshot:** **`3` pairs (`6` complexes)** (`0` near-collisions between `0 m` and `25 m`):
  1. `(126.7866, 37.38036)` (`g_936500_1931000`): `장곡동 828 진말대우아파트` & `장곡동 828 진말우성아파트`
  2. `(126.7971, 37.43513)` (`g_937500_1937500`): `은행동 241 동경5차` & `은행동 241-1 산호아파트`
  3. `(126.7993, 37.37986)` (`g_937500_1931000`): `장현동 540 새재마을청구` & `장현동 540 새재마을대동`

---

## 2. Construction-Year Coverage & New-Build Focus (`con_year >= 2020`, `2024–2026`)

### 2.1 Construction-Year Coverage Table (Buckets & Recent Years)

| Build-Year Bucket / Year | Active Rows | Mapped Rows | Missing Coord Rows | Outside Env Rows | Row Cov % | Active Complexes | Mapped Complexes | Missing Complexes | Outside Env Complexes | Complex Cov % |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| `< 2000` | 51,028 | 42,666 | 7,530 | 832 | 83.61% | 176 | 147 | 26 | 3 | 83.52% |
| `2000–2009` | 15,348 | 13,109 | 2,239 | 0 | 85.41% | 59 | 30 | 29 | 0 | 50.85% |
| `2010–2019` | 15,581 | 6,013 | 8,420 | 1,148 | **38.59%** | 63 | 27 | 33 | 3 | **42.86%** |
| **`>= 2020` (All New-Builds)** | **3,705** | **2,973** | **225** | **507** | **80.24%** | **32** | **23** | **7** | **2** | **71.88%** |
| `2020–2023` | 3,692 | 2,971 | 214 | 507 | 80.47% | 29 | 22 | 5 | 2 | 75.86% |
| **`2024–2026` (Newest)** | **13** | **2** | **11** | **0** | **15.38%** | **3** | **1** | **2** | **0** | **33.33%** |
| **ALL (`1984–2026`)** | **85,662** | **64,761** | **18,414** | **2,487** | **75.60%** | **330** | **227** | **95** | **8** | **68.79%** |

**Year-by-Year Zoom (`2015–2026`):**

| `con_year` | Active Rows | Mapped Rows | Missing Rows | Outside Env Rows | Row Cov % | Active Cx | Mapped Cx | Missing Cx | Outside Env Cx | Cx Cov % |
|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| 2015 | 2,097 | 0 | 2,097 | 0 | 0.00% | 3 | 0 | 3 | 0 | 0.00% |
| 2016 | 1,547 | 617 | 930 | 0 | 39.88% | 10 | 5 | 5 | 0 | 50.00% |
| 2017 | 3,941 | 1,172 | 2,117 | 652 | 29.74% | 13 | 7 | 5 | 1 | 53.85% |
| 2018 | 2,782 | 1,134 | 1,511 | 137 | 40.76% | 13 | 5 | 7 | 1 | 38.46% |
| 2019 | 2,180 | 790 | 1,031 | 359 | 36.24% | 14 | 3 | 10 | 1 | 21.43% |
| 2020 | 2,231 | 1,724 | 0 | 507 | 77.27% | 12 | 10 | 0 | 2 | 83.33% |
| 2021 | 640 | 640 | 0 | 0 | 100.00% | 5 | 5 | 0 | 0 | 100.00% |
| 2022 | 415 | 329 | 86 | 0 | 79.28% | 6 | 4 | 2 | 0 | 66.67% |
| 2023 | 406 | 278 | 128 | 0 | 68.47% | 6 | 3 | 3 | 0 | 50.00% |
| 2024 | 2 | 2 | 0 | 0 | 100.00% | 1 | 1 | 0 | 0 | 100.00% |
| 2025 | 8 | 0 | 8 | 0 | 0.00% | 1 | 0 | 1 | 0 | 0.00% |
| 2026 | 3 | 0 | 3 | 0 | 0.00% | 1 | 0 | 1 | 0 | 0.00% |

*Coverage drift by transaction year:* Mapped row coverage fell from `85.50%` in `2013` to **`67.91%` in `2025`** and **`70.38%` in `2026`** (`1,296` missing-coord + `328` outside-envelope = `1,624` excluded rows in `2026` alone) as post-2015 Baegot, Eun-gye, Janghyeon, and Sihwa MTV transactions grew.

### 2.2 Ranked Excluded New-Build Complexes (`con_year >= 2020`, ALL 9 Complexes)

| Rank | Complex (`dong_nm` `jibun` `apt_nm`) | `apt_seq` | `con_year` | Active Rows | Sales Window | Exclusion Cause | Archived XML Road Address |
|---:|---|---|---:|---:|---|---|---|
| 1 | 은행동 `647` 은계파크자이 | `41390-2714` | 2020 | 398 | `2021-02-21..2026-11-27` | `outside_envelope` (Seongnam) | 경기도 시흥시 은계중앙로 65 |
| 2 | 은행동 `625` 제일풍경채더숲 | `41390-2639` | 2020 | 109 | `2020-05-18..2026-11-14` | `outside_envelope` (Seongnam) | 경기도 시흥시 은계중앙로 151 |
| 3 | 거모동 `1859` 군자서희스타힐스 | `41390-2869` | 2023 | 107 | `2023-12-17..2026-10-29` | `missing_not_in_cache` | 경기도 시흥시 군자로253번길 20 |
| 4 | 장현동 `580` 엘에이치트리플센텀 | `41390-2783` | 2022 | 48 | `2025-03-24..2026-11-19` | `missing_not_in_cache` | 경기도 시흥시 시청로 79 |
| 5 | 장현동 `588` 포레미엘더파크 | `41390-2817` | 2022 | 38 | `2025-09-27..2026-10-24` | `missing_not_in_cache` | 경기도 시흥시 장현순환로 20 |
| 6 | 장곡동 `913` 장현더포레마제 | `41390-2863` | 2023 | 17 | `2026-09-29..2026-11-22` | `missing_not_in_cache` | 경기도 시흥시 황고개로 469 |
| 7 | **은행동 `694` 신천역에피트아파트** | `41390-3624` | **2025** | **8** | `2025-12-27..2026-11-19` | `missing_not_in_cache` | 경기도 시흥시 시흥대로 1110 |
| 8 | 신천동 `954` MS스타리움아파트1단지 | `41390-2876` | 2023 | 4 | `2024-07-13..2026-03-04` | `missing_not_in_cache` | 경기도 시흥시 수인로3325번길 51 |
| 9 | **정왕동 `2715` 시화MTV푸르지오디오션** | `41390-3642` | **2026** | **3** | `2026-09-06..2026-10-21` | `missing_not_in_cache` | 경기도 시흥시 거북섬남로 8 |
| | **Total Excluded (`>= 2020`)** | | | **732** | | `2` outside + `7` missing | **9 / 9 road addresses archived** |

*(For completeness, the 23 included `con_year >= 2020` complexes comprise 10 from `2020`, 5 from `2021`, 4 from `2022`, 3 from `2023` [all 3 on 시화MTV 거북섬], and 1 from `2024` [`장곡동 942 시흥장현데시앙`, 2 rows], totaling `2,973` mapped rows.)*

### 2.3 External Cross-Check of Newly Completed / Occupied Siheung Complexes (2020–2026)

To separate **"no recorded sales in MOLIT"** from **"pipeline/coordinate exclusion"**, a representative sample of 2020–2026 Siheung complexes was cross-checked against public municipal/LH/developer/property records:

| Complex | Address (Jibun / Road) | Completion / Occupancy & Scale | MOLIT API Rows (`refresh-20261130`) | Snapshot Status | Classification & Root Cause | Primary / Public Evidence |
|---|---|---|---:|---|---|---|
| **은계파크자이** | 은행동 647 / 은계중앙로 65 | 2020-12-03, 1,719 units | 398 | Excluded | **Pipeline defect (`outside_envelope`)**: mis-geocoded to Seongnam 은행동 | MOLIT XML + public completion records (`knowingasset` / `apartsearcher`) |
| **시흥센트럴헤센** | 월곶동 1064-1 / 월동중앙로 55 (월동지구 B-1BL) | 2022-09-27, 494 units | 45 | **Included** | **Mapped accurately**: `(126.7666, 37.38053)` sits in eastern 월곶동 (월동지구), not a wrong-dong outlier | Road address registry (`dorojuso.kr`) + `khba.or.kr` |
| **엘에이치트리플센텀** | 장현동 580 / 시청로 79 (장현 A-8BL) | 2022-04, 546 units (LH) | 48 | Excluded | **Pipeline defect (`missing_not_in_cache`)**; sales began `2025-03` after public-sale resale lockup expired | LH 청약플러스 (`https://apply.lh.or.kr`) + MOLIT XML |
| **포레미엘더파크** | 장현동 588 / 장현순환로 20 (장현 A-12BL) | 2022-11, 413 units (LH 신혼희망타운) | 38 | Excluded | **Pipeline defect (`missing_not_in_cache`)**; sales began `2025-09` after lockup expiry | LH 청약플러스 (`https://apply.lh.or.kr`) + MOLIT XML |
| **군자서희스타힐스** | 거모동 1859 / 군자로253번길 20 | 2023-08~10, 916 units | 107 | Excluded | **Pipeline defect (`missing_not_in_cache`)**; active sales since `2023-12` | MOLIT XML + `disco.re` / `namu.wiki` |
| **장현더포레마제** | 장곡동 913 / 황고개로 469 (장현 A-9BL) | 2023-09, 1,232 units (LH) | 17 | Excluded | **Pipeline defect (`missing_not_in_cache`)**; sales began `2026-09` after 3-yr lockup; building visible on OSM in `06` with no marker | LH 청약플러스 (`https://apply.lh.or.kr`) + `foremaje.com` |
| **파라곤센트럴오션시티 / 시화MTV 3단지** | 정왕동 2711, 2712, 2732, 2737 (거북섬) | 2022–2023, 4 complexes | 354 combined | **Included** | **Mapped accurately**: all 4 sit dead-center on 거북섬 residential blocks inside city boundary (`07`) | MOLIT XML + OSM verification (`07-desktop-newbuild-location-check.png`) |
| **시흥장현데시앙** | 장곡동 942 (장현 B-3BL) | 2024-02-06, 534 units (태영/LH) | 2 | **Included** | **Mapped accurately**: only 2024 complex currently shown in app (only 2 recorded sales `2024-08..2026-07`) | KB부동산 (`kbland.kr`) + MOLIT XML |
| **신천역에피트아파트** *(분양명: 신천역 한라비발디)* | 은행동 694 / 시흥대로 1110 | 2025-09-25 (입주 2025-09-30), 1,297 units | **8** | Excluded | **Pipeline defect (`missing_not_in_cache`)**: major 2025 complex with active sales (`2025-12..2026-11`) omitted from old cache | HL디앤아이한라 (`hldni.com`) + MOLIT XML |
| **시화MTV푸르지오디오션** | 정왕동 2715 / 거북섬남로 8 (주상-1BL) | 2026-05, 400 apt units (+584 officetel) | **3** | Excluded | **Pipeline defect (`missing_not_in_cache`)**: newest 2026 complex with recorded sales (`2026-09..10`) omitted from old cache | MOLIT XML + `housingwatch.co.kr` / `namu.wiki` |
| **효성해링턴플레이스 목감역** | 논곡동 378 | 2023-11-29, 145 units | **0** *(0 even cancelled)* | Absent | **No recorded sales in MOLIT**: genuine absence from sale history, not a geocoding bug | Developer (`hyosung-harrington.kr`) + raw XML scan |
| **e편한세상 시흥장현 퍼스트베뉴** | 군자동 821 / 장현천로 155 (장현 B-10BL) | 2024-07-29, 431 units | **0** *(0 even cancelled)* | Absent | **No recorded sales in MOLIT**: public-land resale restriction / no resales yet | `bunyangi.com` / `disco.re` + raw XML scan |
| **e편한세상 시흥 더블스퀘어** *(대야3 영남재건축)* | 대야동 1122 | 2026-06~07, 1,026 units | **0** *(0 even cancelled)* | Absent | **No recorded sales in MOLIT**: recently completed/occupying reconstruction complex, no resales yet | Gyeonggi Province (`gg.go.kr`) + `mt.co.kr` + raw XML scan |
| **시흥 은계 에피트** *(신극동 가로주택)* | 은행동 289-31 | 2026-10, 218 units | **0** *(0 even cancelled)* | Absent | **No recorded sales in MOLIT**: just reaching occupancy in late 2026 | `reby24.com` / `bunyangi.com` + raw XML scan |

---

## 3. Spatial, CRS, 500m Grid, Marker, and City-Boundary Validation

### 3.1 CRS & Synthetic 500m EPSG:5179 Grid Validation (ALL 227 Mapped Complexes)

- **1-to-1 coordinate consistency:** Max distinct `(lon, lat, grid_id)` per `apt_id` across all `64,761` rows = **`1`**.
- **Independent EPSG:5179 projection check (`sf::st_transform(..., 5179)`):**
  - `grid_id == paste0("g_", floor(x/500)*500, "_", floor(y/500)*500)`: **`227 / 227` (`100%`)**.
  - Point `sf::st_covered_by` stored WGS84 grid polygon (spherical s2): **`227 / 227` (`100%`)**.
  - Point `sf::st_covered_by` reprojected EPSG:5179 grid polygon (planar): **`227 / 227` (`100%`)**.
  - Minimum distance of any apartment point to its 500m grid edge: `0.181 m` (`대야동 567-2 우성1` in `g_937000_1938500`); `10` apartments sit within `5 m` of a grid edge and still pass exact containment.
- **Stored Grid Polygon Geometry (`95` grids):**
  - All `95 / 95` are valid closed 5-vertex WGS84 quadrilaterals; reprojected to EPSG:5179, every grid has exact width `500.0 m`, height `500.0 m`, and area `250,000.0 m²`.
  - Density distribution: min `1`, median `2`, mean `2.39`, max `12` apartments per grid (`g_937000_1937500` in 신천동). Only `3 / 95` grids span multiple legal dongs.

### 3.2 Real Siheung City Boundary Validation (`app/data/siheung-boundary.geojson`)

- **Boundary Geometry, Raw-vs-Simplified Fidelity & Provenance (`app/data/BOUNDARY_SOURCE.md` + `artifacts/boundary-source/`):**
  - `artifacts/boundary-source/` retains both `korea-20261001.geojson` (MD5 `9f5d4fb791bd6bba2bca03c87828354e`, exact match to `source_md5` in GeoJSON properties) and `upstream-license.txt`.
  - Filtering `sgg == "41390"` yields exactly `20` administrative dongs; dissolving in EPSG:5179 gives raw area **`143.1110 km²`**.
  - After topology-preserving `5 m` simplification, `app/data/siheung-boundary.geojson` is `1` valid single-part `POLYGON` (`SIG_CD = 41390`, `SIG_KOR_NM = 시흥시`, `282` vertices, valid in both WGS84 s2 and EPSG:5179), WGS84 bbox `[126.671064, 37.307516, 126.881912, 37.472409]`, area **`143.1216 km²`** (`+0.0106 km²` / `+0.0074%`), symmetric difference `30,407.2 m²` (`0.0304 km²`), and **Hausdorff boundary deviation `4.960 m`** (strictly within the `5.0 m` simplification tolerance).
  - Source pinned to SGIS / `vuski/admdongkor` `2026-10-01` commit `078ef4ac13b8bfeb215d2eabace49f4fdea71d5e`, CC BY 4.0 / KOGL Type 1; correctly documented as a display boundary, not a legal survey or automatic transaction filter.
- **Point-in-Boundary & Near-Edge Distance Classification (All 227 Mapped Apartments & All 239 Cache Entries):**
  - Covered by BOTH raw dissolved and 5m-simplified boundaries (WGS84 s2 & EPSG:5179): **`227 / 227` (`100%`)** (`64,761 / 64,761` rows; **`0` classification differences** between raw and simplified across all `239` cache entries).
  - **Near-edge classification relative to `5 m` simplification tolerance:** **`0 / 227`** within `5 m` of boundary edge, **`0 / 227`** within `50 m`, **`1 / 227`** within `100 m` (`월곶동 1016 풍림아이원3차` at **`86.69 m`** inside on both raw and simplified edges — zero near-edge ambiguity).
  - All `4` reclaimed 시화MTV 거북섬 complexes (`정왕동 2711, 2712, 2732, 2737`) are strictly inside (closest is `2737` at **`225.6 m` inside**).
- **Coarse-Envelope (`126.65..126.90 E, 37.28..37.50 N`) vs Official City Boundary Cross-Tab (All 239 Cache Entries):**

| Coarse Envelope \ City Boundary | Outside Boundary (`FALSE`) | Inside Boundary (`TRUE`) |
|---|---:|---:|
| **Outside Coarse Envelope (`FALSE`)** | **8** | **0** |
| **Inside Coarse Envelope (`TRUE`)** | **0** | **231** *(227 mapped + 4 unused 포동 aliases)* |

- **95 Synthetic 500m Grids vs City Boundary:**
  - Completely within boundary: **`88 / 95`**
  - Straddling boundary: **`7 / 95`** (`g_933500_1926000` `10.8%` inside; `g_928000_1924500` `44.1%`; `g_932000_1932000` `47.2%`; `g_932000_1932500` `52.6%`; `g_932500_1932000` `63.5%`; `g_933000_1932000` `83.3%`; `g_933500_1926500` `93.0%`).
  - Completely outside boundary: **`0 / 95`**.
  - *Note:* Straddling grids visibly overhang into Sihwa Lake and bordering Ansan/Incheon edges (confirmed in `07-desktop-newbuild-location-check.png`), reinforcing that 500m grids are synthetic analysis cells, not municipal boundaries.

### 3.3 Inside-Envelope Wrong-Dong / Outlier Audit & Marker Pane Architecture

- **Per-dong centroid outlier audit:** Every one of the `227` mapped apartments lies in its authentic legal dong. The largest intra-dong distances are geometrically legitimate (`정왕동 2711..2737` at `5.1–5.3 km` SW of older 정왕동 = 시화MTV 거북섬; `월곶동 1064-1 시흥센트럴헤센` at `2.49 km` SE of 월곶포구 = 시흥월동지구 B-1BL).
- **Leaflet pane z-index & interactivity check (`app/R/server.R`):**
  - `grids_pane` (`zIndex = 410`, interactive in grid mode) < `city_boundary_pane` (`zIndex = 430`, `interactive = FALSE`) < `selection_pane` (`zIndex = 450`, `interactive = FALSE`) < `apartments_pane` (`zIndex = 460`, `interactive = TRUE`, `bubblingMouseEvents = FALSE`).

---

## 4. `ego-browser` (`ego-lite`) Native Pointer Browser QA

All interactive browser checks were executed exclusively through **`ego-browser`** (`ego-browser` skill v2.2.1 / Ego Lite `0.6.4.22`) on a dedicated TaskSpace (`spaceId = 2`, tab `p1`, closed cleanly via `task.finish({ keep: [] })`) against `http://127.0.0.1:3838/`. All map, cluster, spiderfy, and marker interactions used **real native pointer actions** (`page.mouse.click`, `page.mouse.move`, `page.mouse.wheel`, `page.click`) — zero DOM `.click()` or Leaflet `fire('click')` substitution.

| # | Check Scenario | Native Action & Exact Observed Result | Status | Screenshot Evidence |
|---|---|---|---|---|
| 1 | Desktop initial load, city boundary & attribution | Loaded `http://127.0.0.1:3838/`; `95` grid paths, `2` boundary paths (white halo + `#6650a4` outline), legend `시흥시 경계 · 2026.10`, attribution `Leaflet \| © OpenStreetMap contributors \| 경계: SGIS · vuski (CC BY 4.0)`, summary `시흥시 전체 · 거래 64,761건 · 아파트 227개 · 평균 평당가격 1,231만원`, `overflowX: false`. Blank coastal strip inside boundary visually confirms `배곧동` 0% gap. | **PASS** | [01-desktop-initial-boundary.png](file:///C:/Users/USER/Documents/Siheung_house_price_predict/artifacts/spatial-qa/01-desktop-initial-boundary.png) |
| 2 | Multi-grid native pointer selection | Native `mouse.click` at `(370, 338)` and `(459, 189)` toggled 2 distinct 500m grids (`2 개 격자 선택 · 거래 3,785건 · 아파트 8개 · 평균 평당가격 1,238만원`, `selectedOverlayCount: 2`, PCA active with `8개 단지`). | **PASS** | [02-desktop-multi-grid.png](file:///C:/Users/USER/Documents/Siheung_house_price_predict/artifacts/spatial-qa/02-desktop-multi-grid.png) |
| 3 | Apartment mode & cluster rendering | Clicked `아파트 선택`; rendered `22` numbered marker clusters + standalone circle markers inside boundary. | **PASS** | [03-desktop-apt-mode-clusters.png](file:///C:/Users/USER/Documents/Siheung_house_price_predict/artifacts/spatial-qa/03-desktop-apt-mode-clusters.png) |
| 4 | Cluster zoom + multi-apartment native circle-marker clicks + per-apartment trend + PCA | Native `mouse.click` on `8`-cluster in 거모동 `(413, 364)` + wheel zoom expanded markers; 3 native `mouse.click`s on circle markers (`(318,320)`, `(305,217)`, `(246,195)`) selected `거모동 보우 (1741-1)`, `거모동 아주1 (1470-1)`, `거모동 아주2 (1731-1)` (`selectedGridOverlays: 0`, proving `apartments_pane` 460 beats `grids_pane` 410). Auto-switched `trend_mode` to `apartments` with 4-swatch legend (`#a9b0b6`, `#d55e00`, `#0072b2`, `#009e73`) + 3-apartment PCA. Markers sit directly on OSM `아주아파트`/`한우물로` beside the purple `시흥시 \| 안산시 단원구` border. | **PASS** | [04-desktop-multi-apt-map.png](file:///C:/Users/USER/Documents/Siheung_house_price_predict/artifacts/spatial-qa/04-desktop-multi-apt-map.png), [05-desktop-multi-apt-trend-pca.png](file:///C:/Users/USER/Documents/Siheung_house_price_predict/artifacts/spatial-qa/05-desktop-multi-apt-trend-pca.png) |
| 5 | Exact same-coordinate spiderfy (`장현동 540`) & OSM footprint check | Filtered `동네 = 장현동` via dropdown, native `mouse.click` on `2`-cluster at `(474, 125)` spiderfied `장현동 540` (`새재마을청구` & `새재마을대동`, identical `126.7993, 37.37986`) into 2 separated clickable markers with spiderfy legs; native click selected `장현동 새재마을청구 (540)`. Visually confirmed `장현호반써밋` & `시흥능곡역모아미래도에듀포레` sit dead-center on OSM footprints while missing `시흥장현 더포레마제` shows empty across `황고개로`. | **PASS (minor UX note)** | [06-desktop-spiderfy-collision.png](file:///C:/Users/USER/Documents/Siheung_house_price_predict/artifacts/spatial-qa/06-desktop-spiderfy-collision.png) |
| 6 | New-build (`>= 2020`) authoritative location cross-check & enlarged trend modal | Native click on SW `4`-cluster (`시화MTV 거북섬`) + 3 native marker clicks selected `시화MTV호반써밋더퍼스트오션 (2712)`, `파라곤센트럴오션시티 (2711)`, `시흥금강펜테리움오션베이 (2737)` (`273` rows, avg `1,779만원/평`). Markers visually verified dead-center on OSM `거북섬둘레길`/`시화호수1로` blocks inside purple boundary; overhanging bottom grid cell confirms synthetic grid nature. Enlarged `월별 가격 흐름` modal rendered cleanly with 4-item swatch legend and closed via `Escape`. | **PASS** | [07-desktop-newbuild-location-check.png](file:///C:/Users/USER/Documents/Siheung_house_price_predict/artifacts/spatial-qa/07-desktop-newbuild-location-check.png), [08-desktop-trend-modal.png](file:///C:/Users/USER/Documents/Siheung_house_price_predict/artifacts/spatial-qa/08-desktop-trend-modal.png) |
| 7 | City boundary layer control toggle | Native hover on `.leaflet-control-layers-toggle` + checkbox clicks cleanly toggled `city_boundary_pane` paths `2 -> 0 -> 2`. | **PASS** | Logged in `round-07.mjs` |
| 8 | Mobile `390×844` layout + multi-apartment new-build trend | Emulated `390×844` (`mobile: true`): `scrollWidth = 390` (`overflowX: false`), stacked controls & boundary map crisp; selected 2024 `장곡동 시흥장현데시앙 (942)` + 2020 `대야동 시흥센트럴푸르지오 (693)` (`400` rows, `2,935만원/평`), `trend_mode = apartments`, wrapped color legend + honest PCA 3-complex guard cleanly legible. | **PASS** | [09-mobile-layout.png](file:///C:/Users/USER/Documents/Siheung_house_price_predict/artifacts/spatial-qa/09-mobile-layout.png), [10-mobile-apt-trend.png](file:///C:/Users/USER/Documents/Siheung_house_price_predict/artifacts/spatial-qa/10-mobile-apt-trend.png) |

**Observed Minor UX & Tooling Notes (Honest Disclosure):**
1. **Spiderfy collapse on selection (`app/R/server.R` lines 418–454):** Clicking a spiderfied circle marker updates `selected_apartments()`, which triggers `shiny::observe()` to call `clearMarkerClusters()` and re-add all markers — immediately collapsing the spiderfy back into a `2`-badge (`reSpider: true` observed in `round-07.mjs`). Selecting both complexes of an identical-coordinate pair via map therefore requires clicking the `2`-cluster again (or adding the second complex via `비교할 아파트`). Updating only marker styling (or preserving spiderfy state) would smooth this edge case.
2. **New-build x-axis compression under default date range (`08-desktop-trend-modal.png`):** When comparing only `2022–2024` new-builds under the default `2013–2026` date filter, the new-build series sit in the rightmost ~25% of the x-axis alongside the full 2013–2026 grey city baseline. Expected behavior (narrowing `거래 기간` zooms cleanly), noted for awareness.
3. **Host display DPI note in `ego-browser` desktop screenshots:** Because the Windows host runs at `dpr = 1.25`, `ego-browser`'s `page.screenshot()` cropped the rightmost ~20% of the desktop window frame even though DOM `overflowX` was strictly `false`; mobile `390×844` screenshots (`09`, `10`) had zero clipping.

---

## 5. Actionable Counts, Blockers & Minimum Next Actions

### 5.1 Exact Counts & Credential Status

| Metric | Exact Count / Status | Notes |
|---|---|---|
| Total unresolved active complexes (`juso_jibun` = `apt_seq`) | **103 complexes (`20,901` rows / `24.40%`)** | `95` missing from cache (`18,414` rows) + `8` wrong-city mis-geocodes (`2,487` rows) |
| Recoverable via 포동 alias/rename (already in old cache, in-boundary) | **4 complexes (`1,140` rows)** | `포동 13-3`, `1-71`, `1-36`, `2` (`태산`/`태헌` vs `태현`) |
| Unresolved complexes requiring fresh Kakao geocoding | **99 unique `(dong_nm, jibun)`** *(or **103** for uniform canonical provenance)* | Includes **17 배곧동** (`6,726` rows), **8 wrong-city** (`2,487` rows), **7 missing `con_year >= 2020`** (`225` rows, incl. 2025 `신천역에피트` & 2026 `시화MTV푸르지오디오션`) |
| Unresolved complexes with archived road address in `raw/*.xml` | **103 / 103 (`100.0%`)** | Full `경기도 시흥시 <roadNm> <bonbun>[-<bubun>]` ready locally — zero extra MOLIT API calls needed |
| `KAKAO_REST_API_KEY` in process environment | **`False`** (absent) | Boolean check only; no values read or printed |
| `KAKAO_REST_API_KEY` in `.Renviron` | **`True`** (present, non-empty) | Ready for offline geocoding script when authorized |
| External inventory needed for 100% MOLIT sale-history mapping? | **No** | Geocoding the 99–103 archived addresses resolves 100% of MOLIT exclusions |
| External inventory needed for zero-sale new complexes? | **Yes (optional scope expansion)** | Requires official `경기도 시흥시 아파트현황` (`data.go.kr`) + `K-apt` (`k-apt.go.kr`); repo's legacy `sih_info.csv` is stale (`2024-09-19..21`, 315 rows) |

### 5.2 Minimum Prioritized Next Actions

1. **Build an offline, audited Kakao geocoding script (`scripts/geocode-missing.R` or `.py`)** that reads `KAKAO_REST_API_KEY` from `.Renviron`, queries `"경기도 시흥시 <roadNm> <bonbun>[-<bubun>]"` first (falling back to `"경기도 시흥시 <dong_nm> <jibun>"` — **always prefixing `경기도 시흥시`** so Seongnam/Ulsan collisions can never recur), validates every returned coordinate via **`sf::st_covered_by(..., app/data/siheung-boundary.geojson)`** (plus legal-dong cross-check against Kakao `region_3depth_name`), and writes a versioned coordinate supplement keyed by `apt_seq` + `juso_jibun` for all **103** unresolved complexes (`+20,901` active rows -> **~100% MOLIT coverage, 330/330 complexes**).
2. **Key future coordinate joins on `apt_seq` (with `juso_jibun` fallback)** in `scripts/build-functions.R` so future MOLIT apartment renames (like the 4 포동 complexes) never silently drop coordinates.
3. **Rebuild `app/data/snapshot.rds` and re-verify** that `배곧동` (`17` complexes), `은계파크자이` / `제일풍경채더숲` (`2020`), `신천역에피트아파트` (`2025`), and `시화MTV푸르지오디오션` (`2026`) all appear in-boundary and pass `Rscript scripts/check.R`.
4. **Optional UX polish:** Avoid calling `clearMarkerClusters()` on every `selected_apartments()` change (or preserve spiderfy state) so users can select both complexes of an identical-coordinate pair (`장현동 540`, `장곡동 828`, `은행동 241`) without re-opening the `2`-cluster.
5. **Keep honest inventory copy in UI:** Even after reaching `330 / 330` MOLIT-recorded complexes, retain explicit disclosure that the app reflects **recorded MOLIT apartment sales** and excludes zero-sale newly occupied or non-sale rental complexes unless an official municipal/K-apt registry is added.

---

## Reproducibility Reference

All quantitative tables above were generated directly from workspace files without modifying any project data or source files:
- Reconciliation & grid validation: `audit_spatial_coverage.R` (verified against `data/api/refresh-20261130/transactions.csv`, `아파트위도경도할당.csv`, `app/data/snapshot.rds`)
- XML road-address & zero-sale check: `audit_part2.py` (scanned all `data/api/refresh-20261130/raw/*/*.xml`)
- City-boundary validation: `audit_boundary.R` (verified against `app/data/siheung-boundary.geojson`)
- Browser QA artifacts: `artifacts/spatial-qa/01-desktop-initial-boundary.png` through `10-mobile-apt-trend.png`
