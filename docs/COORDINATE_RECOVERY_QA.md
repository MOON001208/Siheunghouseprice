# Coordinate Recovery & 11 Unresolved Cases Forensic QA Report

**Audit Date:** 2026-11-30  
**Geocoding Run Audited:** `data/geocoding/refresh-20261130/manifest.json` (`kakao_local_address`, policy `siheung-city-code-road-and-parcel-exact-v1`)  
**Unresolved Bundle Inspected:** `artifacts/coordinate-recovery/unresolved-details.json` (`11` cases)  
**Active MOLIT Run:** `data/api/refresh-20261130/transactions.csv` (`85,662` active rows, `330` distinct `apt_seq` / `juso_jibun`, MD5 `e72767a04f2a3713708195f60048df40`)  
**City Boundary Assets:** `app/data/siheung-boundary.geojson` (5m simplified) & `artifacts/boundary-source/korea-20261001.geojson` (raw 20-dong dissolve)  

---

## 1. Executive Summary & Coverage Recovery Funnel

Root's live Kakao geocoding batch (`103` unresolved targets) cleanly resolved **`92 / 103` complexes (`+18,555` active rows)** with exact `city + b_code (41390) + legal dong + parcel + archived road` verification. Independent forensic review of the remaining **`11` unresolved complexes (`2,346` rows)** establishes:

| Stage / Decision Category | Complexes | Cumulative Complexes | Active Rows | Cumulative Rows | % of Active MOLIT Rows |
|---|---:|---:|---:|---:|---:|
| Baseline mapped (`아파트위도경도할당.csv`, legacy preserved) | 227 | 227 / 330 | 64,761 | 64,761 | 75.60% |
| Live Kakao exact verified (`manifest.json`, `state=verified`) | +92 | 319 / 330 | +18,555 | 83,316 | 97.26% |
| **Approved Group A — 6 surviving multi-parcel / dual-entrance complexes** | **+6** | **325 / 330** | **+1,830** | **85,146** | **99.40%** |
| **Approved Group B — 1 demolished complex with exact surviving cadastral parcel (`41390-8`)** | **+1** | **326 / 330** | **+398** | **85,544** | **99.86%** |
| **Keep Safe Unresolved — 4 demolished & parcel-merged historical complexes** | **4** | *(excluded)* | **118** | *(excluded)* | **0.14%** |

**Core Conclusions:**
1. **All 6 surviving road-match exceptions (`41390-179`, `41390-18`, `41390-28`, `41390-29`, `41390-44`, `41390-56`; `+1,830` rows) are 100% defensible.** Every one is an actively trading (`..2026`), surviving multi-parcel / multi-entrance complex where the saved Kakao road-query document (`doc[0]`) matches the archived MOLIT road address, returns the exact Siheung legal-dong `b_code` (`41390xxxxx`) and exact apartment `building_name`, is corroborated by Siheung's municipal apartment registry (`sih_info.csv`), falls strictly inside `siheung-boundary.geojson` (`678 m–2,658 m` inside), has zero coordinate collisions, and lands in the **exact same 500m EPSG:5179 grid** as its parcel-query counterpart.
2. **1 of the 5 demolished historical cases (`41390-8`, `대야동 274-3 영남1`, `+398` rows, `2013-01-30..2023-05-24`) is defensibly recoverable via its exact surviving cadastral parcel** (`responses/60da4c0fc3212e0e331d2f37.json` `doc[0]`, `경기 시흥시 대야동 274-3`, `b_code=4139010100`, strictly rejecting `doc[1]` `계수동 274-3`). The 1986 building was demolished for 대야3구역 redevelopment (`e편한세상 시흥 더블스퀘어`, June 2026), which extinguished its road address (`복지로120번길 15-4`), but the original cadastral parcel `대야동 274-3` remains valid in Kakao API `162 m` due south of sister complex `대야동 274-24 영남2`.
3. **4 demolished & parcel-merged historical complexes (`41390-12`, `41390-198`, `41390-7`, `41390-24`; `118` rows total, `0.14%`) MUST remain safely unresolved.** All 4 stopped trading in `2017–2018` after demolition for urban redevelopment (`대야역 두산위브 더 파크` [`대야동 694`] and `MS스타리움` [`신천동 954`]), extinguishing both their road addresses and old parcels. Three returned zero Kakao documents; `41390-7` (`대야동 307-3 연진`) returned a **false wrong-legal-dong hit** (`계수동 307-3`, `b_code=4139011300`, `~2.0 km` NE) that **must be rejected**. Recovering exact pre-demolition footprints for these 4 requires **historical cadastral archive data (`폐쇄지적도` / `토지대장 연혁`)** unavailable from current Kakao/MOLIT APIs.
4. **All 92 Kakao-verified complexes (`18,555` rows) pass spatial validation:** `92 / 92` lie strictly inside BOTH raw dissolved and 5m-simplified Siheung boundaries (minimum edge distance `126.6 m`), raising **`배곧동` to `17 / 17` (`100%`)**, **`con_year >= 2020` to `32 / 32` (`100%`)**, and **`2024–2026` to `3 / 3` (`100%`)**.

---

## 2. Forensic Audit of the 6 Surviving Multi-Parcel / Dual-Entrance Road Exceptions

All coordinates below come verbatim from saved Kakao API JSON files in `data/geocoding/refresh-20261130/responses/` (zero invented or nudged coordinates).

### Summary Approval Table (Group A — All 6 Approved, `+1,830` Active Rows)

| `apt_seq` | MOLIT Complex (`dong_nm` `jibun` `apt_nm`, `con_year`) | Active Rows (`Date Range`) | Recommended Saved Response Path & Doc Index | Exact Coordinates `(x, y)` | 500m Grid (`EPSG:5179`) | Boundary Edge Dist | Verdict |
|---|---|---:|---|---|---|---|---|
| `41390-179` | 신천동 `832-2` 동진1 (`1990`) | 146 (`2013-01..2026-10`) | `responses/928232bb69c42dcee32caa4a.json` **`doc[0]`** *(alt: `responses/3f2f53beefc695365a8a4a5f.json` `doc[0]`)* | `(126.779240324001, 37.4377070486649)` *(alt: `126.778786673858, 37.4383504254129`)* | `g_936000_1937500` *(same for both)* | 731.3 m *(alt 705.3 m)* | **APPROVE** |
| `41390-18` | 신천동 `869-1` 뉴월드 (`1997`) | 175 (`2013-01..2026-11`) | `responses/50d8626f9bc1a3662207e7bb.json` **`doc[0]`** | `(126.790477730103, 37.4335752676223)` | `g_937000_1937000` *(same as `869-1`)* | 1,697.3 m | **APPROVE** |
| `41390-28` | 신천동 `827-1` 상아 (`1996`) | 90 (`2013-02..2026-10`) | `responses/15bece7d80adc77ef16850e8.json` **`doc[0]`** | `(126.778903403037, 37.4360829718952)` | `g_936000_1937500` *(same as `827-1`)* | 678.6 m | **APPROVE** |
| `41390-29` | 신천동 `275` 연희아파트 (`1986`) | 232 (`2013-01..2026-10`) | `responses/0b46a267fd068de603618472.json` **`doc[0]`** *(alt: `responses/16f0ce5b55a1cca23ad76345.json` `doc[0]`)* | `(126.784185145569, 37.4375030006246)` *(alt: `126.784130156979, 37.4372923332377`)* | `g_936500_1937500` *(same for both)* | 1,162.2 m | **APPROVE** |
| `41390-44` | 포동 `1-76` 무궁화 (`1988`) | 45 (`2013-01..2026-09`) | `responses/64c177b0e9315443e44fdefe.json` **`doc[0]`** | `(126.787360835983, 37.4086737136267)` | `g_936500_1934500` *(same as `1-76`)* | 2,630.9 m | **APPROVE** |
| `41390-56` | 은행동 `549-1` 대우푸르지오3차 (`1998`) | 1,142 (`2013-01..2026-11`) | `responses/aee0805eb1203cee2cf50664.json` **`doc[0]`** *(alt: `responses/0b2dba299ede85c4de0bfce3.json` `doc[0]`)* | `(126.796862071347, 37.4431531986779)` *(alt: `126.797293769388, 37.4418040415113`)* | `g_937500_1938000` *(same for both)* | 1,846.4 m | **APPROVE** |

### Per-Case Evidence & Disagreement Explanation

1. **`41390-179` — `신천동 832-2 동진1` (`146` rows, `1990`, surviving multi-parcel complex)**
   - **Recommended Document:** `data/geocoding/refresh-20261130/responses/928232bb69c42dcee32caa4a.json` (SHA-256 `3aa9f722b3c8...`), **`doc[0]`** (`road_address`: `경기 시흥시 수인로3409번길 48`, `building_name`: `"동진아파트"`, `b_code`: `4139010200`, `x=126.779240324001`, `y=37.4377070486649`).
   - **Equally valid parcel-exact alternative:** `data/geocoding/refresh-20261130/responses/3f2f53beefc695365a8a4a5f.json` (SHA-256 `de543fd02084...`), **`doc[0]`** (`address`: `경기 시흥시 신천동 832-2`, `road_address`: `경기 시흥시 신흥마을1길 13`, `building_name`: `"동진아파트"`, `x=126.778786673858`, `y=37.4383504254129`) — `82.0 m` NW in the same 500m grid (`g_936000_1937500`) and matches `sih_info.csv` (`동진아파트 | 신천동 832-2 | 신흥마을1길 13 | 196세대 | 1990-12-30`).
   - **Reason for parcel/road disagreement:** Multi-parcel/multi-entrance 1990 complex (`196` units) spanning `신천동 832-2` (`신흥마을1길 13`) and `신천동 830-3` (`수인로3409번길 48`). Distinct from sister complex `신천동 829 동진2` (`수인로3409번길 54`, `168` units, built `1991-06-21`, legacy coord `126.779152, 37.437131`, `64.3 m` south) and `신천동 858 동진` (`240` units).
   - **Supporting Sources:** Local municipal registry `sih_info.csv` (2024-09 Siheung Housing Dept); road-address/property records (`dorojuso.kr`, `kbland.kr`, `zippoom.com`, `zaritalk.com`).

2. **`41390-18` — `신천동 869-1 뉴월드` (`175` rows, `1997`, surviving multi-parcel complex)**
   - **Recommended Document:** `data/geocoding/refresh-20261130/responses/50d8626f9bc1a3662207e7bb.json` (SHA-256 `3660e587899e...`), **`doc[0]`** (`road_address`: `경기 시흥시 신천로25번길 1-1`, `address`: `경기 시흥시 신천동 869-2`, `building_name`: `"뉴월드아파트"`, `b_code`: `4139010200`, `x=126.790477730103`, `y=37.4335752676223`).
   - **Reason for parcel/road disagreement:** Complex (`216` units, built `1997-07-26`) sits on adjoining parcels `869-1` and `869-2` (`36.5 m` apart, same grid `g_937000_1937000`). MOLIT uses `869-1` as jibun + `신천로25번길 1-1` as road; Siheung's municipal `sih_info.csv` registers the complex under `신천동 869-2 | 신천로25번길 1-1 | 216세대`, matching `doc[0]` verbatim.
   - **Supporting Sources:** `sih_info.csv`, `kbland.kr`, `dorojuso.kr`, `zippoom.com`.

3. **`41390-28` — `신천동 827-1 상아` (`90` rows, `1996`, surviving 2-building multi-parcel complex)**
   - **Recommended Document:** `data/geocoding/refresh-20261130/responses/15bece7d80adc77ef16850e8.json` (SHA-256 `feb6a841dca5...`), **`doc[0]`** (`road_address`: `경기 시흥시 신흥마을1길 37`, `address`: `경기 시흥시 신천동 827-2`, `building_name`: `"상아아파트"`, `b_code`: `4139010200`, `x=126.778903403037`, `y=37.4360829718952`).
   - **Reason for parcel/road disagreement:** 2-building complex (`120` units, built `1996-11-13`) spanning `827-1` (`신천8길 19`) and `827-2` (`신흥마을1길 37`), only `24.5 m` apart in `g_936000_1937500`. Both Kakao responses return `building_name="상아아파트"`; `sih_info.csv` registers `상아아파트 | 신천동 827-2 | 신흥마을1길 37 | 120세대`, matching `doc[0]` verbatim.
   - **Supporting Sources:** `sih_info.csv`, `disco.re`, `naezipscan.com`, `bigvalue.ai`.

4. **`41390-29` — `신천동 275 연희아파트` (`232` rows, `1986`, surviving multi-parcel complex)**
   - **Recommended Document:** `data/geocoding/refresh-20261130/responses/0b46a267fd068de603618472.json` (SHA-256 `8d95abeaa891...`), **`doc[0]`** (`road_address`: `경기 시흥시 신천천동로25번길 10`, `address`: `경기 시흥시 신천동 280-1`, `building_name`: `"연희아파트"`, `b_code`: `4139010200`, `x=126.784185145569`, `y=37.4375030006246`). *(Equally valid parcel-exact alternative: `responses/16f0ce5b55a1cca23ad76345.json` `doc[0]` at `신천동 275 / 신천천동로25번길 14`, `building_name="연희아파트"`, `23.9 m` south in same grid `g_936500_1937500`.)*
   - **Reason for parcel/road disagreement:** Older 1986–1987 multi-building complex (`245` units) spread across adjacent parcels `275`, `277-4` (`sih_info.csv`), and `280-1` along `신천천동로25번길` (`10`, `14`, `17`). Both Kakao queries independently return `building_name="연희아파트"`.
   - **Supporting Sources:** `sih_info.csv`, `kbland.kr`, `zippoom.com`, `zaritalk.com`.

5. **`41390-44` — `포동 1-76 무궁화` (`45` rows, `1988`, surviving multi-parcel complex)**
   - **Recommended Document:** `data/geocoding/refresh-20261130/responses/64c177b0e9315443e44fdefe.json` (SHA-256 `d00f4b95b12d...`), **`doc[0]`** (`road_address`: `경기 시흥시 신현로12번길 6`, `address`: `경기 시흥시 포동 1-74`, `building_name`: `"무궁화아파트"`, `b_code`: `4139010400`, `x=126.787360835983`, `y=37.4086737136267`).
   - **Reason for parcel/road disagreement:** Complex (`75` units, built `1988-09-23`) spans `포동 1-74` and `1-76` (`35.9 m` apart, same grid `g_936500_1934500`). Parcel `1-76` carries no standalone road address (`road_address: null`), while `sih_info.csv` registers `무궁화 | 포동 1-74 | 신현로12번길 6 | 75세대`, matching `doc[0]` verbatim.
   - **Supporting Sources:** `sih_info.csv`, `dorojuso.kr`.

6. **`41390-56` — `은행동 549-1 대우푸르지오3차` (`1,142` rows, `1998`, surviving 2-block major complex)**
   - **Recommended Document:** `data/geocoding/refresh-20261130/responses/aee0805eb1203cee2cf50664.json` (SHA-256 `bc5976953dc4...`), **`doc[0]`** (`road_address`: `경기 시흥시 대은로 62`, `address`: `경기 시흥시 은행동 550`, `building_name`: `"대우3차아파트"`, `b_code`: `4139010600`, `x=126.796862071347`, `y=37.4431531986779`). *(Parcel-exact alternative: `responses/0b2dba299ede85c4de0bfce3.json` `doc[0]` at `은행동 549-1 / 은행로 107`, `building_name="대우3차아파트"`, `154.8 m` south in same grid `g_937500_1938000`; strictly reject `doc[1]` `안현동 549-1`.)*
   - **Reason for parcel/road disagreement:** `1,272`-unit complex built `1998-10-26` explicitly split into Complex 1 (`은행로 107`, `은행동 549-1`) and Complex 2 (`대은로 62`, `은행동 550`). Siheung's `sih_info.csv` states verbatim: `대우3차 | 은행동 550 | 은행로107(1단지) 대은로 62(2단지) | 1272세대`.
   - **Supporting Sources:** `sih_info.csv`, `dorojuso.kr`, `modueapt.com`, `zippoom.com`.

---

## 3. Forensic Audit of the 5 Historic / Demolished-for-Redevelopment Cases (`516` Rows)

All 5 complexes have **no current road-address match** (`responses[0].documents = []`) because their 1984–2001 buildings were **demolished for redevelopment/reconstruction** and no longer exist as active road-address buildings. However, they split cleanly into **1 defensible surviving-parcel historical site** and **4 parcel-extinguished sites requiring historical cadastral archives**:

| `apt_seq` | Complex (`con_year`) | Active Rows (`Last Sale`) | Redevelopment / Demolition History | Saved Kakao Response Audit | Verdict & Required Data |
|---|---|---:|---|---|---|
| **`41390-8`** | **대야동 `274-3` 영남1 (`1986`)** | **398** (`2023-05-24`) | Demolished in 2023–2024 for **시흥대야3 영남아파트 주택재건축정비사업** -> `e편한세상 시흥 더블스퀘어` (`1,026` units, completed June 2026; `eum.go.kr`, `kbland.kr`, `housingherald.co.kr`). | Road `복지로120번길 15-4` (`c8f8c1a4...json`): `0` docs. Parcel `대야동 274-3` (`responses/60da4c0fc3212e0e331d2f37.json`, SHA-256 `1d3d5ce80bdd...`): **`doc[0]`** returns exact legal dong `경기 시흥시 대야동 274-3`, `b_code=4139010100`, **`(126.794398722444, 37.4483487748149)`** (`g_937500_1939000`, `1,427.9 m` inside boundary, `162 m` due south of sister `대야동 274-24 영남2`, `70.8 m` from `우성2`). *(Strictly reject `doc[1]` `계수동 274-3`, `b_code=4139011300`.)* | **APPROVE (`60da4c0fc3212e0e331d2f37.json` `doc[0]`, `+398` rows)** — exact surviving cadastral parcel of historical `영남1` site (`road_address=null` strictly due to demolition). |
| `41390-12` | 대야동 `303-3` 진양3차 (`1987`) | 45 (`2017-12-29`) | Demolished in 2018 for **대야동 주택재개발정비사업** -> parcel-merged into `대야동 694` (`대야역 두산위브 더 파크`, `1,382` units, completed Aug 2020; `eum.go.kr`, `khba.or.kr`, `jaegebal.com`). | Road `호현로133번길 15` (`0b44ff62...json`): `0` docs. Parcel `대야동 303-3` (`c2733c6f...json`): `0` docs. | **KEEP SAFE UNRESOLVED** — zero Kakao docs; do NOT assign successor `대야동 694`. **Requires historical cadastral archive (`폐쇄지적도` / `토지대장 연혁`).** |
| `41390-198` | 대야동 `306-11` 소래산 (`2001`) | 13 (`2017-12-28`) | Demolished in 2018 in the same **대야동 주택재개발정비사업** -> parcel-merged into `대야동 694` (`대야역 두산위브 더 파크`; `eum.go.kr`, `khba.or.kr`). | Road `호현로121번길 28` (`f8c19d7c...json`): `0` docs. Parcel `대야동 306-11` (`986961cc...json`): `0` docs. | **KEEP SAFE UNRESOLVED** — zero Kakao docs; do NOT assign successor `대야동 694`. **Requires historical cadastral archive (`폐쇄지적도`).** |
| `41390-7` | 대야동 `307-3` 연진 (`1985`) | 41 (`2018-01-18`) | Demolished in 2018 in the same **대야동 주택재개발정비사업** -> parcel-merged into `대야동 694` (`대야역 두산위브 더 파크`; `eum.go.kr`, `khba.or.kr`). | Road `호현로133번길 7` (`d227731b...json`): `0` docs. Parcel `대야동 307-3` (`responses/13a209da068c2f7add2d5fd9.json`): `doc[0]` is a **WRONG LEGAL DONG FALSE MATCH** (`경기 시흥시 계수동 307-3`, `b_code=4139011300`, `126.809707, 37.457655`, `~2.0 km` NE of `대야동 307`; matched only because `계수동` shares administrative dong `h_name="대야동"`). | **REJECT `doc[0]` & KEEP SAFE UNRESOLVED** — false wrong-dong hit (`계수동 307-3`). **Requires historical cadastral archive (`폐쇄지적도`).** |
| `41390-24` | 신천동 `69-2` 명성1 (`1984`) | 19 (`2017-02-17`) | Demolished after Feb 2017 for **명성아파트1단지 주택재건축정비사업** -> rebuilt & parcel-merged into `신천동 954` (`MS스타리움아파트1단지`, `수인로3325번길 51`, 2023; `shtimes.kr`, `disco.re`, `kbland.kr`). | Road `수인로3325번길 49` (`a9a0d131...json`): `0` docs. Parcel `신천동 69-2` (`f17f68e1...json`): `0` docs. | **KEEP SAFE UNRESOLVED** — zero Kakao docs; do NOT conflate with successor `41390-2876` (`MS스타리움`, different parcel `954`). **Requires historical cadastral archive (`폐쇄지적도`).** |

**Why keeping these 4 unresolved (`118` rows = `0.14%` of active MOLIT sales) is strictly better than guessing:**
- Every one of the 4 stopped trading in `2017–2018` (`8+` years ago) and no longer exists in current road or cadastral APIs.
- Assigning `41390-7` to `계수동 307-3` would silently inject a `2.0 km` wrong-dong coordinate error.
- Reassigning `41390-12 / 198 / 7` to `대야역 두산위브 더 파크` (`694`) or `41390-24` to `MS스타리움` (`954`) would fabricate synthetic coordinates not present in any saved API response for those `apt_seq` values and would create artificial exact-coordinate collisions with distinct post-2020 successor complexes.

---

## 4. Independent Spatial Audit of the 92 Live Kakao-Verified Batch (`+18,555` Rows)

- **Boundary Containment:** **`92 / 92` (`100%`)** fall strictly inside BOTH `artifacts/boundary-source/korea-20261001.geojson` (raw 20-dong dissolve) AND `app/data/siheung-boundary.geojson` (5m simplified). Minimum distance to city boundary edge is **`126.6 m`** (`41390-2570 배곧동 7 센텀베이1차`); **`0 / 92`** fall within `5 m` or `50 m` of the boundary edge.
- **Baegot-dong (`배곧동`) Recovery:** **`17 / 17` complexes (`6,726` rows) verified** -> `배곧동` coverage rises from **`0.00%` to `100.00%`**.
- **New-Build (`con_year >= 2020` and `2024–2026`) Recovery:** All **`9 / 9`** previously excluded `con_year >= 2020` complexes (`732` rows) are verified in the `92`-complex batch, including:
  - `41390-3642` `정왕동 2715 시화MTV푸르지오디오션` (`2026`, `3` rows) -> `(126.6832, 37.32444)`, `g_927500_1925000`, `493.8 m` inside boundary (`building_name="시화MTV푸르지오디오션"`).
  - `41390-3624` `은행동 694 신천역에피트아파트` (`2025`, `8` rows) -> `(126.7936, 37.43665)`, `g_937500_1937500`, `1,975.1 m` inside boundary (`building_name="신천역 에피트 아파트"`).
  - `41390-2869` `거모동 1859 군자서희스타힐스` (`2023`, `107` rows), `41390-2863` `장곡동 913 장현더포레마제` (`2023`, `17` rows), `41390-2876` `신천동 954 MS스타리움아파트1단지` (`2023`, `4` rows), `41390-2783` `장현동 580 엘에이치트리플센텀` (`2022`, `48` rows), `41390-2817` `장현동 588 포레미엘더파크` (`2022`, `38` rows), `41390-2714` `은행동 647 은계파크자이` (`2020`, `398` rows), `41390-2639` `은행동 625 제일풍경채더숲` (`2020`, `109` rows).
  - Result: **`con_year >= 2020` reaches `32 / 32` (`100.00%`)** and **`2024–2026` reaches `3 / 3` (`100.00%`)** of MOLIT-recorded sales.
- **Legitimate Sister-Building Same-Coordinate Pairs in the 92 Batch (`2` pairs):**
  1. `(126.815190, 37.414220)` (`매화로 57-9`, `대성아파트`): `41390-76` (`매화동 265-1 대성101동`) & `41390-2254` (`매화동 265-6 대성102동`)
  2. `(126.783399, 37.443090)` (`호현로27번길 11`, `그랜드아파트`): `41390-309` (`신천동 705-2 그랜드102동`) & `41390-310` (`신천동 705-3 그랜드103동`)
  - Both are authentic same-road-address sister buildings; Leaflet `markerClusterOptions(spiderfyOnMaxZoom = TRUE)` handles them alongside the 3 legacy pairs (`5` total exact-coordinate pairs after merge).

---

## 5. Independent Verification of Unpublished 319-Complex Candidate Snapshot

Independently audited `artifacts/coordinate-recovery/candidate.rds` (MD5 `a7695a4a3d3343267fd81107157b8871`), `artifacts/coordinate-recovery/candidate.json`, and `artifacts/coordinate-recovery/geometry-validation.json` without modifying any project code, cache, or live snapshot:

### 5.1 Schema, Provenance & Zero-Regression Checks — **PASS**
- **`validate_snapshot(candidate)`:** **`TRUE`** (`schema_version = 2`, `source_type = "molit_api"`, `source = "MOLIT apartment sale API, legacy coordinates and verified Kakao address recovery"`).
- **Exact Exclusion Arithmetic:** `source_rows = 85,662`, `invalid_rows = 0`, `missing_coordinates = 2,346` (exact `11` unresolved `apt_seq`s), `outside_envelope = 0`, `included_rows = 83,316`, `apartments = 319`, `grids = 123`, `duplicate_source_rows_raw = 204`, `duplicate_source_rows_retained = 201`, all **`23 / 23` legal dongs** represented.
- **Zero-Regression Preservation vs Baseline (`app/data/snapshot.rds`, `227` complexes / `64,761` rows):**
  - `227 / 227` baseline `apt_id`s present; `227 / 227` exact row-count match; **`0.0` max absolute longitude diff**; **`0.0` max absolute latitude diff**; `227 / 227` exact `grid_id` match.
  - Net recovered addition: **`+92` complexes / `+18,555` rows**.

### 5.2 Full 319-Point CRS, 500m Grid & Raw-vs-Simplified Boundary Validation — **PASS**
- **CRS & 500m EPSG:5179 Grid Integrity:**
  - `max distinct (lon, lat, grid_id)` per `apt_id` = **`1`**.
  - Independent `EPSG:4326 -> EPSG:5179` `floor(xy / 500) * 500` match: **`319 / 319` (`100%`)** (min grid-edge distance `0.181 m`).
  - Point `sf::st_covered_by` stored WGS84 grid polygon (s2): **`319 / 319` (`100%`)**.
  - Point `sf::st_covered_by` reprojected EPSG:5179 grid polygon: **`319 / 319` (`100%`)**.
  - All **`123 / 123`** stored grid polygons are valid closed 5-vertex WGS84 quads with exact `500.0 m × 500.0 m = 250,000.0 m²` area in EPSG:5179.
- **City Boundary Containment (`korea-20261001.geojson` raw 20-dong dissolve & `app/data/siheung-boundary.geojson` 5m simplified):**
  - Mapped apartments inside simplified boundary (WGS84 s2 & EPSG:5179): **`319 / 319` (`100%`)**.
  - Mapped apartments inside raw dissolved boundary (EPSG:5179): **`319 / 319` (`100%`)**.
  - Minimum distance to boundary edge (raw & simplified): **`86.69 m`**; **`0 / 319`** within `5 m` (simplification tolerance) or `50 m`; `1 / 319` within `100 m`.
  - Synthetic 500m grids (`123`) vs city boundary: `113` wholly within, `10` straddling, `0` outside.

### 5.3 Collisions, Outliers & Coverage Jump — **PASS**
- **Exact same-coordinate pairs (`5` total, all legitimate):** `3` legacy pairs (`장곡동 828`, `은행동 241/241-1`, `장현동 540`) + `2` new sister-building pairs (`매화동 265-1/265-6 대성101/102동`, `신천동 705-2/705-3 그랜드102/103동`). Zero unintended legacy-vs-new collisions. `3` legitimate adjacent sister-building near-pairs (`14.22 m–23.55 m`: `거모동 하이얀` & `해오름 101/102동`).
- **Duplicate `(dong_nm, apt_nm)`:** Remains `2` groups (`능곡동 우남퍼스트빌`, `장곡동 숲속마을`), both already disambiguated by jibun in UI/PCA.
- **Per-dong centroid outlier audit (all `23` dongs):** Zero wrong-dong or wrong-city outliers; largest intra-dong distances are geometrically authentic (`정왕동 2715 시화MTV푸르지오디오션` `5,429 m` = 거북섬, `거모동 1859 군자서희스타힐스` `2,457 m` = 군자/거모 북부).
- **Construction-Year & Baegot Coverage in `319`-Complex Candidate:**

| Bucket / Region | Active Rows | Candidate Mapped Rows | Row Cov % | Active Complexes | Candidate Mapped | Complex Cov % |
|---|---:|---:|---:|---:|---:|---:|
| `< 2000` | 51,028 | 48,695 | 95.43% | 176 | 166 | 94.32% |
| `2000–2009` | 15,348 | 15,335 | 99.92% | 59 | 58 | 98.31% |
| **`2010–2019`** | **15,581** | **15,581** | **100.00%** | **63** | **63** | **100.00%** |
| **`>= 2020`** | **3,705** | **3,705** | **100.00%** | **32** | **32** | **100.00%** |
| **`2024–2026`** | **13** | **13** | **100.00%** | **3** | **3** | **100.00%** |
| **`배곧동` (all years)** | **6,726** | **6,726** | **100.00%** | **17** | **17** | **100.00%** |
| **ALL (`1984–2026`)** | **85,662** | **83,316** | **97.26%** | **330** | **319** | **96.67%** |

### 5.4 Recommended Next Step for Promotion
1. Apply the **6 approved surviving multi-parcel road exceptions** (Section 2, `+1,830` rows -> `325 / 330` = `99.40%` rows) and optionally the **1 surviving-parcel historical exception `41390-8`** (Section 3, `+398` rows -> `326 / 330` = `99.86%` rows) using their exact saved Kakao response paths and `doc[0]` indices.
2. Keep the **4 demolished & parcel-merged historical complexes** (`41390-12`, `41390-198`, `41390-7`, `41390-24`; `118` rows = `0.14%`) safely unresolved unless official historical cadastral archives (`폐쇄지적도`) are obtained.
3. Once promoted and the shared `3838` Shiny server is restarted by root, run a brief post-promotion `ego-browser` visual spot-check on `배곧동` (`17` complexes), `2025 신천역에피트아파트`, and `2026 시화MTV푸르지오디오션`.

---

## 6. Final 326-Complex Candidate & `ego-browser` Promotion Gate — **PASS**

Independently verified the final 326-complex snapshot (`artifacts/coordinate-recovery/candidate.rds`, MD5 **`8194d3e0fe255a05c7f7c6eeb0af3dfe`**, matching `app/data/snapshot.rds` post-promotion) and `data/geocoding/refresh-20261130/review-overrides.json`, plus executed full `ego-browser` (`ego-lite`) native pointer QA.

### 6.1 Final 326-Complex Geometry, Zero-Regression & Provenance Verification — **PASS**
- **Checksum & Schema:** MD5 `8194d3e0fe255a05c7f7c6eeb0af3dfe` exact match; `validate_snapshot(candidate)` = **`TRUE`** (`schema_version = 2`).
- **Exact Accounting (`85,662` active MOLIT rows, `330` complexes):**
  - **Included:** **`85,544` rows (`99.86%`) / `326` complexes (`98.79%`) / `123` grids** (`0` `invalid_rows`, `0` `outside_envelope`, `204 / 204` duplicate source rows retained).
  - **Coordinate Provenance Breakdown (`coordinate_source`):**
    - `legacy_cache`: `227` complexes / `64,761` rows (exact zero-regression preservation: `0.0` max lon/lat diff, `227/227` exact row counts and `grid_id`s).
    - `kakao_verified`: `92` complexes / `18,555` rows.
    - `kakao_reviewed_road`: `5` complexes / `1,684` rows (`41390-18`, `41390-28`, `41390-29`, `41390-44`, `41390-56`).
    - `kakao_reviewed_parcel`: `1` complex / `146` rows (`41390-179` `신천동 832-2 동진1`, using our approved parcel-exact municipal alternative `responses/3f2f53beefc695365a8a4a5f.json` `doc[0]` at `126.778787, 37.438350`).
    - `kakao_historical_parcel`: `1` complex / `398` rows (`41390-8` `대야동 274-3 영남1`, `responses/60da4c0fc3212e0e331d2f37.json` `doc[0]` at `126.794399, 37.448349`).
  - **Deliberately Unresolved:** **`118` rows (`0.14%`) / `4` demolished historic complexes** (`41390-12`, `41390-198`, `41390-7`, `41390-24`).
- **CRS, Grid & Raw-vs-Simplified Boundary Validation (All 326 Complexes):**
  - Independent `EPSG:4326 -> EPSG:5179` `floor(xy / 500) * 500` match: **`326 / 326` (`100%`)**.
  - Point `sf::st_covered_by` stored WGS84 grid polygon (s2) & reprojected EPSG:5179 grid polygon: **`326 / 326` (`100%`)** (`123 / 123` valid closed 5-vertex quads).
  - Point `sf::st_covered_by` BOTH `artifacts/boundary-source/korea-20261001.geojson` (raw 20-dong dissolve) AND `app/data/siheung-boundary.geojson` (5m simplified): **`326 / 326` (`100%`)**; minimum edge distance **`86.69 m`** (`0 / 326` within `5 m` or `50 m`, `1 / 326` within `100 m`).
  - Exact `(lon, lat)` collision groups remain the `5` legitimate sister/shared-parcel pairs (`0` new collisions introduced by the 7 reviewed overrides).

### 6.2 `ego-browser` (`ego-lite`) Live Native Pointer QA — **PASS**

Executed in dedicated `ego-browser` TaskSpaces (closed cleanly via `task.finish({ keep: [] })`): initial DOM/provenance/tooltip checks on root's unpublished `http://127.0.0.1:3842/` preview (prior to Orca restart; note `:3842` served without `app/www/app.css`), followed by full-CSS (`app.css` verified loaded) visual and native-pointer verification against the identical promoted `8194d3e0fe255a05c7f7c6eeb0af3dfe` bundle on an isolated read-only preview (`:3845`, stopped immediately after QA; neither `3838` nor `3842` was touched).

| # | Gate Check | Observed Live Evidence | Status | Screenshot |
|---|---|---|---|---|
| 1 | 326-complex summary, `123` grids, `시흥시 경계`, & updated `자료 안내` provenance | Header `2013.01–2026.11 · 지도 연결 거래 85,544건`; summary `시흥시 전체 · 거래 85,544건 · 아파트 326개 · 평균 평당가격 1,312만원`; `123` grids (`배곧동` coastal strip fully populated inside purple `시흥시 경계 · 2026.10`); `overflowX: false`. `자료 안내` accurately reports `카카오 주소 확인으로 복구한 단지: 99개 (개별 검토 7개 포함)`, `기존 좌표 유지: 227개 · 미해결: 4개`, `과거 단지의 지번 위치 표시: 1개 · 좌표 연결: 국토부 단지 고유번호`, and explicitly warns `거래 이력이 없는 신축 등 전체 아파트 재고를 뜻하지는 않습니다.` | **PASS** | [recovery-01-desktop-326-boundary.png](file:///C:/Users/USER/Documents/Siheung_house_price_predict/artifacts/spatial-qa/recovery-01-desktop-326-boundary.png) |
| 2 | Selectable/filterable `배곧동` 17 complexes + zero grid bleed-through | Filtered `동네 = 배곧동`: `배곧동 · 거래 6,726건 · 아파트 17개 · 평균 평당가격 2,124만원` (`9` standalone markers + `4` clusters of `2` = `17` complexes, all inside coastal purple boundary). Native `mouse.click(224, 257)` selected `배곧동 시흥배곧SK뷰 (135)` (`789` rows, `2,083만원/평`) with **`selectedGridOverlays: 0`** (`apartments_pane` 460 cleanly beats `grids_pane` 410). | **PASS** | [recovery-02-baegot-17.png](file:///C:/Users/USER/Documents/Siheung_house_price_predict/artifacts/spatial-qa/recovery-02-baegot-17.png) |
| 3 | 3+ mixed new/old complexes (`2026` + `2025` + `2017` + `1998`) -> per-apartment trends & PCA | Selected `정왕동 시화MTV푸르지오디오션 (2715)` (`2026`), `은행동 신천역에피트아파트 (694)` (`2025`), `배곧동 한라비발디캠퍼스 (243)` (`2017`), and `은행동 대우푸르지오3차 (549-1)` (`1998`). Confirmed `trend_mode = "apartments"` with individual colored monthly lines + dashed regression + grey citywide baseline + swatch legend, and active PCA with apartment labels (`density`, `trend`, `pca` all rendered). | **PASS** | [recovery-03-mixed-new-old-trend-pca.png](file:///C:/Users/USER/Documents/Siheung_house_price_predict/artifacts/spatial-qa/recovery-03-mixed-new-old-trend-pca.png) |
| 4 | Historical parcel tooltip & OSM footprint verification (`41390-8` `영남1`) | Native `mouse.move(233, 280)` rendered live `.leaflet-tooltip`: **`대야동 영남1 (274-3) · 398건 · 과거 단지 지번 위치`**, sitting directly on the OSM **`영남1차아파트`** (`복지로120번길`) footprint. Native `mouse.click(233, 280)` selected `대야동 영남1 (274-3)` (`398` rows, `1,490만원/평`) with **`selectedGridOverlays: 0`**. | **PASS** | [recovery-04-yeongnam1-historical-tooltip.png](file:///C:/Users/USER/Documents/Siheung_house_price_predict/artifacts/spatial-qa/recovery-04-yeongnam1-historical-tooltip.png) |
| 5 | Newest `2026` marker inside city boundary (`41390-3642` `시화MTV푸르지오디오션`) | Native hover rendered live tooltip **`정왕동 시화MTV푸르지오디오션 (2715) · 3건`** directly on its `거북섬둘레길`/`시화호수1로` block strictly inside the purple `시흥시 경계 · 2026.10` (zero marker bleed-through outside boundary). | **PASS** | [recovery-05-mtv-2026-prugio-boundary.png](file:///C:/Users/USER/Documents/Siheung_house_price_predict/artifacts/spatial-qa/recovery-05-mtv-2026-prugio-boundary.png) |

*(Note: Host Windows display scaling `dpr = 1.25` clips the rightmost ~20% of desktop `ego-browser` screenshots even though DOM `overflowX` is `false`; all map, boundary, tooltip, and chart elements were verified in both screenshots and live DOM state.)*

### 6.3 Explicit Scope Distinction: 4 Unsupported Demolished Locations vs Zero-Sale New-Build Inventory
- **Unsupported Historical Locations (`4` complexes / `118` rows = `0.14%` of MOLIT sales):** `41390-12` (`대야동 303-3 진양3차`, 45 rows), `41390-198` (`대야동 306-11 소래산`, 13 rows), `41390-7` (`대야동 307-3 연진`, 41 rows; false `계수동 307-3` match rejected), and `41390-24` (`신천동 69-2 명성1`, 19 rows) are **pre-2019 demolished and parcel-merged complexes** whose coordinates cannot be obtained from current Kakao/MOLIT APIs or legacy `지오코딩완성.rdata` and require official **historical cadastral archives (`폐쇄지적도` / `토지대장 연혁`)**.
- **Zero-Sale Newly Completed/Occupied Inventory (separate from coordinate recovery):** Newly built complexes with **zero recorded MOLIT sales to date** (e.g., `e편한세상 시흥장현 퍼스트베뉴` [2024.07, 431 units], `효성해링턴플레이스 목감역` [2023.11, 145 units], `e편한세상 시흥 더블스퀘어` [2026.06–07, 1,026 units], `시흥 은계 에피트` [2026.10, 218 units]) are absent because this app visualizes **recorded 2013–2026 MOLIT sale history** rather than a municipal building registry (`경기도 시흥시 아파트현황` / `K-apt`). All **`32 / 32` (`100%`)** `con_year >= 2020` and **`3 / 3` (`100%`)** `2024–2026` complexes with recorded MOLIT sales are now mapped and verified.

**Final Gate Verdict:** **APPROVED FOR PROMOTION / LIVE DEPLOYMENT ON `:3838`.**
