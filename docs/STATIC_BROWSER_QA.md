# Independent Static Web UI Browser QA Report

- **Target (Live Public Deployment):** `https://moon001208.github.io/Siheunghouseprice/` (supplemented by pre-restart local verification at `http://127.0.0.1:3846/`)
- **Date:** 2026-12-01
- **Scope:** Read-only independent browser QA via `ego-browser` native pointer events, keyboard interactions, and CDP `Emulation.setDeviceMetricsOverride` (`390×844` mobile & `1280×900` desktop `dpr=1`). Zero edits to source, data, workflows, or deployments.
- **Browser Isolation & Cleanup:** Executed exclusively in worker-owned `ego-browser` TaskSpaces; root's TaskSpace 2 was never inspected or operated. All owned TaskSpaces are closed (`listTaskSpaces()` shows only user Space 0).
- **Host DPI Disclosure:** Under Windows `devicePixelRatio = 2.5` (`1152×593` CSS viewport), default `ego-browser` screenshots clip ~20% on the right edge (visible in `02-desktop-multiapt-trends.png`). All live verification screenshots (`01`, `03`, `04`, `05`, `06`) were captured cleanly at `deviceScaleFactor: 1` via CDP `Emulation.setDeviceMetricsOverride`, with native pointer interactions verified against live DOM coordinates.

---

## Overall Verdict

**PASS for public release — 0 Critical / 0 High / 0 Medium defects; 3 Low/Cosmetic polish findings documented below.**

All core data counts (`85,544` rows / `326` apartments / `123` grids), Web Worker responsiveness (`28.6–68.3 ms`), native Leaflet map interactions (wheel zoom, boundary toggle, multi-grid toggles + `Esc`, cluster expansion, multi-apartment marker/list selection & removal, unselected candidate retention), historical & 2025/2026 new-build visibility, dense/low/empty PCA rendering (all 4 full untruncated Korean feature labels above points with `pointer-events: none`), enlarged modal `Escape` capture (from both `type="search"` and modal body), date filtering + UTF-8 BOM CSV exact parity, and `390×844` mobile responsiveness (including `13 px` clearance between the boundary key and OSM attribution after root's `margin-bottom: 44px` fix) passed with **zero console, page, worker, WebSocket, or HTTP 4xx/5xx errors** and **zero exposed API keys**.

---

## Verification Summary

| # | Area | Result | Live DOM / Measured Evidence |
|---|---|---|---|
| 1 | Initial load, Web Worker, security & errors | **PASS** | `85,544` rows / `326` apartments / `123` grids (`2013-01-02..2026-11-27`), compute `68.3 ms` live (`28.6 ms` local). Hosts strictly `moon001208.github.io` + `a/b/c.tile.openstreetmap.org`. `0` console/page/worker/WS/4xx errors; `0` matches for `DATA_GO_KR_SERVICE_KEY`, `KAKAO_REST_API_KEY`, `KakaoAK`, `serviceKey=`, `apis.data.go.kr`, `dapi.kakao.com` across `index.html`, `main.mjs`, `plots.mjs`, `worker.mjs`, `engine.mjs`, `styles.css`, `data/manifest.json`. `hasShiny: false`, no Leaflet `L.Map` global exposed. |
| 2 | Native wheel zoom | **PASS** | Native `mouse.wheel` over `#map` center shifted live OSM tile `src` zoom & `.leaflet-proxy` scale: `z11 (scale 1024)` → wheel-in → `z13 (scale 4096)` → wheel-out → `z11 (scale 1024)`. |
| 3 | City boundary overlay toggle & Reset | **PASS** | Non-interactive boundary strokes (`leaflet-interactive: false`, `2` paths in `.leaflet-city-pane`). Native layer control checkbox toggled `2 → 0 → 2` paths cleanly. `#reset` restored full city (`85,544` rows, `mode=grid`, `trend-mode=scope`) with `0` stale dots, clusters, or chips. |
| 4 | Multiple grid native clicks + `Esc` | **PASS** | Two separate 500 m grids toggled natively with exact additive counts and zero grid-bleed: Grid 1 (`182` rows) → +Grid 2 (`1,236` rows) → Grid 1 off (`1,054` rows; `182 + 1,054 = 1,236`) → `Escape` restores `85,544` rows. |
| 5 | Multi-apartment marker/list selection, removal & candidate retention | **PASS** | `배곧동` (`6,726` rows / `17` complexes): expanded cluster natively, selected 2 dots natively (auto-switched `trend-mode` to `apartments`) + added 3rd via `#apartment-search` dropdown (`771` rows, 3 distinct stable colors + grey city baseline). Chip removal (`→ 174` rows, 2 complexes) preserved exact remaining colors and retained all unselected candidate dots (`12` unselected dots visible). Re-clicking a chosen map dot toggled it off cleanly (`→ 7` rows, `13` unselected dots). |
| 6 | 2025/2026 new builds & historical `영남1` tooltip | **PASS** | `built-min = 2025` filtered cleanly to `11` rows / `2` complexes: `은행동 신천역에피트아파트 (694)` (`8` rows) and `정왕동 시화MTV푸르지오디오션 (2715)` (`3` rows). Narrowing `대야동` + `built-max = 1986`, expanding cluster, and hovering `영남1` rendered exact historical tooltip: `"대야동 영남1 (274-3) · 398건 · 과거 단지 지번 위치"`. |
| 7 | Dense (`63`), Medium (`17`), Low (`3`), Sparse & Empty PCA | **PASS** | `정왕동` (`63` points, `PC1 69.5%`, `PC2 26.0%`), `배곧동` (`17` points), and 3 Hanla complexes (`3` points) all rendered **all 4 full untruncated Korean feature labels** (`건축연도`, `평균 층수`, `평당가격`, `전용면적`), `0` label box overlaps, `labelLayer` appended last above dots (`lastChildTag: "g"`) with `pointer-events: none`, label cap on dense 63-point card (`labelCount: 4` while all `63` interactive dots remain), and `0` `NaN` SVG attributes. Invalid date range (`2026-06-01 > 2026-01-01`) displayed `#date-error` (`"시작일과 종료일을 확인해 주세요."`). Empty filter (`area >= 195`, `built >= 2025`) rendered informative messages across all 3 charts with `0` stale SVGs. |
| 8 | Enlarged modal (`PCA` & `Trend`) search, hover & `Escape` | **PASS** *(see Finding #1)* | Matching search `"푸르지오"` highlighted `1` dot (`r=6`, blue) and labeled `시화MTV푸르지오디오션`. Non-matching search `"존재하지않는단지XYZ"` with pointer on input displayed `"일치하는 아파트가 없습니다."`. Pressing `Escape` directly from focused `#pca-search` (`type="search"`), from modal body (`#dialog-close`), and from enlarged Trend modal closed `<dialog>` cleanly and preserved all selections (`정왕동 26,290` rows / `3` Hanla chips). |
| 9 | Date narrowing, table controls & UTF-8 BOM CSV parity | **PASS** | 3 Hanla complexes narrowed from `1,874` rows (`2013-01-02..2026-11-27`) to `428` rows (`2025-01-01..2026-11-30`). Table sorting (`price`), pagination, and search (`"한라비발디캠퍼스3차"` → `79` rows) worked cleanly. Intercepting real `#download` Blob bytes confirmed exact **UTF-8 BOM (`0xEF 0xBB 0xBF`)** and exact row-count parity: `428` CSV data rows before table search, `79` CSV data rows after table search. |
| 10 | `390×844` mobile layout, boundary-key clearance & resize zoom | **PASS** | CDP `Emulation.setDeviceMetricsOverride({ width: 390, height: 844, deviceScaleFactor: 1, mobile: true })`: `innerWidth = 390`, `scrollWidth = 390` (`overflowX: false`), `#date-min` & `#date-max` both `169×42 px` showing full ISO dates (`2013-01-02`, `2026-11-27`). `.city-boundary-key` (`bottom: 450`, `margin-bottom: 44px`) sits cleanly above `.leaflet-control-attribution` (`top: 464`) with **`keyOverlapAttr: false` and `13 px` vertical gap** (visually verified in `05-live-mobile-390-top.png`). Resize with no focus kept full city fitted (`bndFitsInMap: true`, `z11`); resizing `390 → 412 → 390` with `배곧동` selected preserved selection zoom (`z13`, `scale(4096)`). |

---

## Actionable Findings (Low / Cosmetic)

### Finding 1 (Low / Minor UX) — Enlarged PCA `#detail-inspect` status masked by `pointerenter` on recreated/dimmed dots
- **Where:** `static/plots.mjs` (`renderPca`) & `static/main.mjs` (`plot("pca", ...)`)
- **Reproduction:**
  1. Select `정왕동` (`63` apartments) and click `크게 보기` on the PCA chart.
  2. Click `#pca-search` to focus it, then move the pointer over any PCA dot (e.g., `건영4`) so `#detail-inspect` shows `아파트: 건영4`.
  3. Type a non-matching query (`존재하지않는단지XYZ`) via keyboard without moving the pointer (or, after seeing `"일치하는 아파트가 없습니다."`, move the pointer across any dimmed `opacity: 0.2` non-matching dot).
- **Observed:** `renderPca()` calls `container.replaceChildren()` and appends fresh `<circle>` elements under the stationary pointer, triggering `pointerenter` on the dimmed dot and immediately overwriting `"일치하는 아파트가 없습니다."` with `"아파트: 건영4"` (or `"아파트: 영남4"`). (When the pointer stays on `#pca-search` away from the SVG, `"일치하는 아파트가 없습니다."` displays properly.)
- **Suggested Fix:** Keep search status (`N개 단지 일치` / `일치하는 아파트가 없습니다.`) separate from hover inspection (or preserve the prefix when inspecting), and optionally disable `pointerenter` updates on dimmed non-matching dots (`hit === false`) or gate hover updates on `pointermove` after redraw.

### Finding 2 (Very Minor / Cosmetic) — Rotated Y-axis title slightly touches 5–6 character Y-axis tick labels
- **Where:** `static/plots.mjs` (`frame()`, `p.l = 55`, rotated Y-axis title at `x = 14`)
- **Observed:** Visible in `06-live-mobile-390-charts.png` and `03-live-desktop-dense-pca.png`: on the density chart (`0.0008`, `0.0015`) and trend chart (`1,904`, `2,579`), right-aligned tick text ending at `x = 47` extends left into `x ≈ 10–16`, slightly touching/overlapping `"분포 밀도"` and `"평당가격 (만원/평)"`.
- **Suggested Fix:** Increase left padding `p.l` from `55` to `~66` (or shift the rotated Y-axis label slightly left / move the Y-axis unit above the top tick).

### Finding 3 (Very Minor / Cosmetic) — Uppercase ASCII substrings in PCA pill labels slightly touch the right border
- **Where:** `static/plots.mjs` (`label()` character width heuristic: `12` for Hangul, `6.5` for non-Hangul)
- **Observed:** Visible in `04-live-modal-pca-search.png`: `"시화MTV푸르지오디오션"` renders slightly wider than predicted because uppercase Latin letters (`M`, `T`, `V`) exceed `6.5 px` at `13 px` Malgun Gothic, causing the final character `"션"` to touch/clip the right border of the label `<rect>` near the right edge of the SVG.
- **Suggested Fix:** Use `8.5–9.5 px` for uppercase ASCII `[A-Z]` (or add `+4–6 px` horizontal padding in the pill width formula).

---

## Evidence Artifacts (`artifacts/static-browser-qa/`)

- `01-live-desktop-initial.png` — Live public site desktop initial view (`1280×900`, `dpr=1`)
- `03-live-desktop-dense-pca.png` — Live `정왕동` (`63` complexes) dense PCA with all 4 full Korean feature labels & zero overlaps (`1280×900`, `dpr=1`)
- `04-live-modal-pca-search.png` — Live enlarged PCA modal with `"푸르지오"` search highlighting `시화MTV푸르지오디오션` (`1280×900`, `dpr=1`)
- `05-live-mobile-390-top.png` — Live `390×844` mobile top viewport showing zero overflow, full `169 px` ISO dates, full-city fit, and `13 px` vertical gap between `.city-boundary-key` and OSM attribution
- `06-live-mobile-390-charts.png` — Live `390×844` mobile stacked charts (`배곧동`)
- `live-round-01.json`, `live-round-02-pca-modal-csv.json`, `live-round-03-mobile-390.json` — Raw DOM, tile zoom, PCA SVG, CSV Blob parity, mobile geometry, and zero-error telemetry snapshots
- `01-desktop-initial.png`, `02-desktop-multiapt-trends.png`, `round-01-initial.json`, `round-02-map-filters.json` — Pre-restart local `127.0.0.1:3846` evidence (including Windows `2.5x` DPI right-edge screenshot clipping reference)
