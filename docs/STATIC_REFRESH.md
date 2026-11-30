# Periodic Static Data Refresh Pipeline

This document specifies the offline-first periodic data refresh pipeline for the static Siheung apartment price viewer. It is designed to be wired into `.github/workflows/static-pages.yml` by the repository maintainer.

> **Schedule Status:** A weekly refresh schedule is proposed by root for GitHub Actions and is **not** activated by these scripts or this task. Running `scripts/refresh-static.py` without `--execute` is strictly plan-only (zero network calls, zero file mutations).

---

## 1. Architecture & Components

The refresh pipeline orchestrates existing repository scripts without modifying them:

| Component | Role | Status |
|---|---|---|
| `scripts/seed-coordinate-registry.py` | Seeds `automation/coordinate-registry.json` from audited local `data/api/current.json` + `data/geocoding/current.json` runs | New |
| `automation/coordinate-registry.json` | Committed, public-safe registry of approved complex coordinates, review provenance, known historical unresolved IDs, and canonical archived road-address fingerprints | New |
| `scripts/refresh-static.py` | Offline-first refresh orchestrator (plan-only by default; full refresh + atomic promotion under `--execute`) | New |
| `scripts/check-static-refresh.R` | R spatial, preservation, coverage-regression, and 5 m boundary-edge gate using only committed `app/data/siheung-boundary.geojson` | New |
| `tests/test_static_refresh.py` | 10-case offline end-to-end test suite using mock MOLIT/Kakao requesters | New |
| `scripts/collect-transactions.py` | Delegated MOLIT collector (`201301..current KST`, excludes cancelled rows, retains duplicate active rows) | Existing (read-only) |
| `scripts/geocode-addresses.py` | Delegated strict Kakao exact road+parcel+city matcher (`unique_match`, `request_address`) | Existing (read-only) |
| `scripts/build-data.R` / `scripts/build-functions.R` | Delegated candidate snapshot builder (`apt_seq` join + metadata validation) | Existing (read-only) |
| `scripts/export-static.R` | Delegated static bundle exporter (`snapshot.<md5>.json`, `boundary.geojson`, `manifest.json`) | Existing (read-only) |

---

## 2. Committed Coordinate Registry (`automation/coordinate-registry.json`)

### Baseline Seed Counts

Seeded from audited `data/api/refresh-20261130` (`transactions_md5 = e72767a04f2a3713708195f60048df40`) and `data/geocoding/refresh-20261130` (`coordinates_md5 = 3169672745b3db1f7c708c139cbb72b2`):

- **Total entries:** `330`
- **Mapped complexes (`status = "mapped"`):** `326`
  - `legacy_cache`: `227`
  - `kakao_verified`: `92`
  - `kakao_reviewed_road`: `5` (`41390-18`, `41390-28`, `41390-29`, `41390-44`, `41390-56`)
  - `kakao_reviewed_parcel`: `1` (`41390-179`)
  - `kakao_historical_parcel`: `1` (`41390-8`)
- **Known historical unresolved (`status = "known_historical_unresolved"`):** `4` (`41390-12`, `41390-198`, `41390-7`, `41390-24`)

### Hygiene & Fingerprinting Rules

- Every entry records exact address identity (`apt_seq`, `juso_jibun`, `dong_nm`, `jibun`, `apt_nm`), exact coordinates and original `coordinate_source`, `latest_road`, sorted `observed_roads` (all distinct road addresses observed across non-cancelled archived XML rows), and `road_fingerprint` (SHA-256 of canonical `observed_roads`).
- Multi-entrance complexes (such as `41390-56` covering both `은행로 107` and `대은로 62`) store their full audited `observed_roads` set so normal new trades at any already-audited building entrance reuse the coordinate cleanly, while any brand-new, renamed, or missing road address changes `road_fingerprint` and halts release for manual review.
- `scripts/seed-coordinate-registry.py` and `scripts/refresh-static.py` run a public-safety scan before every atomic write and refuse to write if any token, `serviceKey=`, `KakaoAK`, `http(s)://` URL, or absolute local filesystem path appears in the serialized JSON.

To re-seed locally after a manual coordinate audit:

```bash
python scripts/seed-coordinate-registry.py
```

---

## 3. CLI Contracts

### `scripts/refresh-static.py`

#### Plan Mode (default — zero network, zero writes)

```bash
python scripts/refresh-static.py
```

Outputs a sanitized JSON plan containing target month range (`201301..current KST`), registry counts, boolean-only credential presence (`data_go_kr_service_key_present`, `kakao_rest_api_key_present`), and planned steps. Credential values are never printed or logged.

#### Execute Mode (`--execute`)

```bash
python scripts/refresh-static.py --execute \
  --registry automation/coordinate-registry.json \
  --output-directory static/data \
  --boundary app/data/siheung-boundary.geojson
```

| Flag | Default | Purpose |
|---|---|---|
| `--execute` | `False` | Run full collection, reconciliation, build, spatial gate, export, and atomic promotion |
| `--registry` | `automation/coordinate-registry.json` | Coordinate registry JSON path |
| `--output-directory` | `static/data` | Static bundle target directory (untouched unless all gates pass) |
| `--boundary` | `app/data/siheung-boundary.geojson` | Committed pinned Siheung city boundary GeoJSON |
| `--start` | `201301` | Contract start month (`YYYYMM`) |
| `--end` | Current KST `YYYYMM` | Contract end month (`YYYYMM`) |
| `--work-dir` | `artifacts/automation/refresh-<UTC>` | Isolated working directory for temporary API, geocoding, RDS, and staged static files |
| `--max-kakao-queries` | `100` | Safety cap on brand-new complexes geocoded in a single unattended run |
| `--kakao-delay` | `0.25` | Rate-limit delay in seconds between live Kakao requests |
| `--rscript` | `Rscript` | Path to `Rscript` executable |

#### Exit Codes

- `0`: Plan printed (plan mode) or full refresh passed all gates and promoted atomically (`--execute`).
- `2`: Release intentionally blocked by a review gate (`RefreshBlockedError`). Structured sanitized JSON (`status`, `code`, `message`, `items`) is written to `stderr`. `--output-directory` and `--registry` remain byte-identical.
- `1`: Configuration or unexpected local error (sanitized; no credentials or raw stack traces).
- `130`: Interrupted (`KeyboardInterrupt`).

#### Atomic Promotion Guarantees

1. All intermediate artifacts live in `--work-dir` (`artifacts/automation/refresh-<UTC>`), never mutating `data/api/current.json`, `data/geocoding/current.json`, or `app/data/snapshot.rds`.
2. `--output-directory` is updated **only** after `build-data.R`, `check-static-refresh.R`, and `export-static.R` all exit `0`.
3. Payload files (`snapshot.<md5>.json`, `boundary.geojson`, `BOUNDARY_SOURCE.md`) are atomically written first, `manifest.json` is atomically replaced **last**, and obsolete `snapshot.*.json` files are removed.
4. `--registry` is updated **only** if one or more brand-new `apt_seq` complexes passed strict Kakao matching and all R gates. When `0` new complexes are added, `automation/coordinate-registry.json` remains byte-identical so workflows do not create noisy commits.

### `scripts/check-static-refresh.R`

```bash
Rscript scripts/check-static-refresh.R <candidate.rds> <registry.json> [app/data/siheung-boundary.geojson] [report.json]
```

Depends only on committed `app/data/siheung-boundary.geojson` (no dependency on untracked national boundary files). Enforces six gates:

1. `validate_snapshot(bundle)` passes (`molit_api`, `apt_seq` join, `invalid_rows == 0`, `outside_envelope == 0`).
2. Every mapped apartment sits inside its assigned 500 m EPSG:5179 grid cell (both grid-ID formula and WGS84 + EPSG:5179 polygon `st_covered_by`).
3. Every mapped apartment sits strictly inside the pinned Siheung city boundary (`st_covered_by` in both WGS84/s2 and EPSG:5179).
4. **Coverage regression guard:** Zero previously `mapped` registry `apt_seq` complexes may disappear from the candidate snapshot.
5. **Preservation guard:** Every previously `mapped` registry complex retains exact coordinates (`<= 1e-12` deg), exact `coordinate_source`, and exact `apt_id`; known historical unresolved IDs cannot be silently mapped without review.
6. **5 m boundary-edge guard for NEW complexes:** Every newly verified `apt_seq` must sit strictly more than `5.0 m` inside the simplified boundary edge in EPSG:5179 (`> 5.0 m`), preventing false acceptance near the 5 m simplification tolerance without raw-boundary review.

---

## 4. Failure Modes & Manual Review Runbook

Whenever `scripts/refresh-static.py --execute` exits non-zero, the last-good static bundle and coordinate registry remain intact.

| Exit / Block Code | Meaning | Manual Resolution |
|---|---|---|
| `baseline_coverage_regression` | One or more previously `mapped` `apt_seq` entries are missing from the new MOLIT collection (e.g., cancellations or API truncation). | Verify the listed `apt_seq` IDs against MOLIT raw pages. If genuine full cancellation removed all historical trades, update the registry explicitly after review; if API outage, retry later. |
| `existing_complex_changed` | An existing `apt_seq` changed `(juso_jibun, dong_nm, jibun)` or its archived `observed_roads` / `road_fingerprint`. | Inspect the listed `apt_seq` in `work_dir/api/raw/`. Confirm whether MOLIT corrected an address or added a new building entrance, verify coordinates with `scripts/geocode-addresses.py` + spatial QA, and re-seed `automation/coordinate-registry.json`. |
| `new_complex_unresolved` | A brand-new `apt_seq` had no archived road address or failed strict Kakao exact road+parcel+city `unique_match`. | Inspect saved response under `work_dir/geocoding/responses/`. Perform independent address verification (see `docs/COORDINATE_RECOVERY_QA.md`), update local audited geocoding run / `review-overrides.json`, and re-seed `automation/coordinate-registry.json`. |
| `check_static_refresh_failed` (outside boundary or `<= 5.0m`) | A newly verified complex fell outside `app/data/siheung-boundary.geojson` or within `5.0 m` of its simplified edge. | Check the candidate point against the raw unsimplified Siheung municipal boundary and Kakao/municipal parcel records. Only admit after explicit spatial verification. |
| `new_complex_limit_exceeded` | More than `--max-kakao-queries` brand-new complexes appeared in one run. | Inspect whether MOLIT changed `aptSeq` formatting or bulk-added complexes before raising `--max-kakao-queries`. |
| `molit_collection_failed` / `kakao_request_failed` | Upstream HTTP/network/quota failure or invalid API key. | Check GitHub Actions secrets (`DATA_GO_KR_SERVICE_KEY`, `KAKAO_REST_API_KEY`) and upstream API status, then rerun. |

---

## 5. GitHub Actions Wiring Guide (`.github/workflows/static-pages.yml`)

This worker does not edit `.github/workflows/*` or activate schedules. When wiring the workflow on `main`:

1. **Repository Secrets:** Configure `DATA_GO_KR_SERVICE_KEY` (required on every execute run) and `KAKAO_REST_API_KEY` (required whenever a brand-new `apt_seq` appears; unused when all complexes match the registry).
2. **Environment:** Install Python 3.10+ (stdlib only; no pip installs required) and R with `renv` packages (`sf`, `jsonlite`, etc.).
3. **Refresh Step (before Pages upload/deploy):**
   ```yaml
   - name: Refresh static data bundle
     env:
       DATA_GO_KR_SERVICE_KEY: ${{ secrets.DATA_GO_KR_SERVICE_KEY }}
       KAKAO_REST_API_KEY: ${{ secrets.KAKAO_REST_API_KEY }}
     run: |
       python scripts/refresh-static.py --execute \
         --registry automation/coordinate-registry.json \
         --output-directory static/data \
         --boundary app/data/siheung-boundary.geojson
   ```
4. **Deploy Gate:** Only proceed to upload/deploy `static/` if the refresh step exits `0`. On exit `2` or `1`, fail the workflow without deploying so GitHub Pages continues serving the previous good static build.
5. **Persist Registry Only on New Verified Complexes:**
   - Only commit `automation/coordinate-registry.json` (never `artifacts/automation/*` or temporary API/geocoding work files) when `git diff --quiet automation/coordinate-registry.json` detects changes.
   - Weekly `schedule:` trigger (proposed by root) should be added only after verifying secrets and a manual `workflow_dispatch` dry run.

---

## 6. Offline Verification

Run the complete 10-case offline test suite (zero live API calls; isolated temp directories):

```bash
python -m unittest discover -s tests -p "test_static_refresh.py" -v
```

Covered scenarios:
1. Real `automation/coordinate-registry.json` counts (`330` total / `326` mapped / `4` known historical unresolved) and public-safety hygiene.
2. Plan mode (`--execute` omitted): zero network calls, boolean-only credential presence, zero secret leakage, untouched registry and static output.
3. Unchanged registry reuse across all 6 source classes (`legacy_cache`, `kakao_verified`, `kakao_reviewed_road` single & multi-road, `kakao_reviewed_parcel`, `kakao_historical_parcel`, `known_historical_unresolved`): `0` Kakao calls, duplicate active rows retained, cancelled rows excluded, authentic review metadata preserved, atomic promotion and obsolete snapshot cleanup.
4. Existing complex address identity change -> blocked (`existing_complex_changed`), outputs and registry untouched.
5. Existing complex road fingerprint change -> blocked (`existing_complex_changed`), outputs and registry untouched.
6. Brand-new complex with strict Kakao exact match well inside Siheung -> `1` Kakao call, passes R gate, promoted, persisted atomically to registry.
7. Brand-new complex failing strict Kakao match -> blocked (`new_complex_unresolved`), outputs and registry untouched.
8. Brand-new complex inside coarse envelope yet outside pinned Siheung boundary -> rejected by `check-static-refresh.R`, outputs and registry untouched.
9. Brand-new complex `2.0 m` inside simplified boundary edge (`<= 5.0 m`) -> rejected by `check-static-refresh.R`, outputs and registry untouched.
10. Missing baseline mapped complex -> blocked (`baseline_coverage_regression`), outputs and registry untouched.
