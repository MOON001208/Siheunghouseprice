# Antigravity UI·서버 안정화 수정 및 검증 보고서

- 작업 일시: 2026-11-30
- 작업 범위 (독점 편집 파일):
  - `app/R/server.R` (수정)
  - `app/R/ui.R` (수정)
  - `app/www/app.css` (수정)
  - `tests/testthat/test-ui-regressions.R` (신규)
  - `docs/ANTIGRAVITY_UI_FIXES.md` (신규)
- 미수정 원칙 준수: `app/R/data.R`, `scripts/*`, `DESCRIPTION`, `renv.lock`, `tests/testthat/helper-project.R`, 기존 테스트 및 자격 증명/원격 설정은 일절 수정·조회하지 않음.

---

## 1. 구현한 수정 사항

### M-1. 지번(`jibun`) 표시 및 최신 아파트명 기준 라벨링
- **파일**: `app/R/server.R`, `app/R/ui.R`
- `resolve_jibun()`·`latest_apartments()`·`format_apartment_labels()`·`apartment_choices()`를 추가해 스키마 v2의 `jibun` 컬럼을 직접 사용하고, 과거 v1 스냅샷에서도 `apt_id`에서 지번을 안전하게 추출하도록 호환 처리함.
- 같은 `apt_id`에 과거·현재 아파트명이 혼재하는 경우 최신 거래일 기준 명칭을 사용함.
- 드롭다운(`법정동 아파트명 (지번)`), 지도 마커 툴팁(`법정동 아파트명 (지번) · N건`), 거래 내역 표·CSV(`지번` 컬럼 추가) 모두에서 `능곡동 우남퍼스트빌 (493)/(802)`, `장곡동 숲속마을 (806)/(807)` 등 동명이아파트가 명확히 구별됨.

### M-2. 동일 좌표 아파트 클러스터링·스파이더파이(Spiderfy)
- **파일**: `app/R/server.R`, `app/www/app.css`
- 지리 좌표(`lon`, `lat`)를 전혀 변경하지 않은 채, `"아파트 선택"` 모드에서 `leaflet::addCircleMarkers(..., group = "apt_markers", clusterId = "apt_clusters", clusterOptions = leaflet::markerClusterOptions(spiderfyOnMaxZoom = TRUE, zoomToBoundsOnClick = TRUE, maxClusterRadius = 18, spiderfyDistanceMultiplier = 1.4, removeOutsideVisibleBounds = FALSE))`를 적용함.
- 동일 좌표 단지(`장곡동 828 진말대우아파트` / `진말우성아파트` 등)도 클러스터 클릭 시 스파이더파이로 펼쳐져 각각 호버·클릭 선택이 가능함.
- 필터 변경·빈 결과·모드 전환 시 매번 `clearMarkerClusters()`, `clearGroup("apt_markers")`, `clearMarkers()`를 모두 호출해 숨겨진 마커나 잔존 클러스터가 남지 않도록 보장함.

### M-3. 사이드바 `법정동`/`아파트` 변경 시 비호환 격자 선택 자동 정리
- **파일**: `app/R/server.R`
- `compatible_grids()`를 추가해:
  - 사이드바 `법정동` 변경 시 새 법정동과 겹치는 격자만 유지하고 비호환 격자는 자동 해제함(전체로 복원 시 기존 격자 유지).
  - 사이드바 `아파트` 선택 시 지도 마커 클릭과 일관되게 `selected_grids(character())`로 정리함.
  - 법정동과 아파트가 서로 불일치하는 조합에서는 기존과 동일하게 0건 빈 결과 상태를 유지함.

### M-4. 격자 선택 모드 마커 숨김 및 고대비 선택 하이라이트 레이어 분리
- **파일**: `app/R/server.R`, `app/R/ui.R`
- 지도 초기화 시 `grids_pane`(`zIndex = 410`)와 `selection_pane`(`zIndex = 450`)을 분리함.
- `"격자 선택"` 모드에서는 아파트 마커와 클러스터를 완전히 숨겨 500m 격자가 가려지지 않게 하고, 선택된 격자는 `selection_pane`에 고대비 주황색(`#c2410c` 테두리 / `#f97316` 채우기, `interactive = FALSE`)으로 강조해 다른 레이어 위에서 선명히 보이면서도 재클릭 토글 해제가 가능하도록 구현함.

### M-6. `거래 기간` 날짜 전체 표시 및 거래 내역 표 한국어화
- **파일**: `app/R/ui.R`, `app/R/server.R`, `app/www/app.css`
- `dateRangeInput`에 `separator = "~"`를 지정하고 `.input-daterange`에 반응형 flex wrap(`min-width: 112px`)을 적용해 좁은 데스크톱 사이드바(`900px`)에서도 `2013-01-02`와 `2026-11-27` 전체가 잘리지 않고 표시됨.
- `dt_korean_language()`로 DataTables의 검색(`표 내 검색:`), 페이지 길이(`_MENU_건씩 보기`), 정보(`전체 _TOTAL_건 중 _START_–_END_건 표시`), 빈 테이블, 페이지 이동 버튼을 모두 한국어화함.

### L-1. UTF-8 BOM CSV 내보내기 및 표/CSV 일치 유지
- **파일**: `app/R/server.R`
- `write_utf8_bom_csv()`가 `format_table_data()` 결과를 `0xEF 0xBB 0xBF` BOM 선두의 UTF-8 CSV로 저장해 Windows Excel에서도 한글이 깨지지 않으며, 0건 포함 모든 상태에서 표와 행 수·열·단위(`지번` 포함)가 100% 일치함.

### 키보드 접근성 (격자 선택 해제)
- **파일**: `app/R/ui.R`, `app/www/app.css`
- `#clear_grid` 버튼에 `aria-label`, `aria-keyshortcuts="Escape"` 및 선명한 `:focus-visible` 외곽선을 적용함.
- 입력 필드나 열린 드롭다운/달력 밖에서 `Escape` 키를 누르면 `#clear_grid`가 동작해 선택한 격자를 즉시 해제함.

### Schema v2 출처·취소·잠정 집계 고지 (`molit_api` / `legacy_csv`)
- **파일**: `app/R/server.R`, `app/R/ui.R`
- `format_notice_info()` 및 `format_metadata_text()`가 `metadata$source_type`과 `metadata$collection`을 읽어:
  - `molit_api`일 때 수집 완료 시각(UTC), 수집 요청 기간(`YYYY-MM ~ YYYY-MM`), 실제 지도 표시 기간(`date_min ~ date_max`), API 전체 응답 건수, 수집 시점 기준 취소·해제 제외 건수, 좌표 누락·범위 밖 제외 건수, `duplicate_source_rows_raw`와 `duplicate_source_rows_retained` 구분 수치, `current_month_provisional` 잠정 집계 경고를 모두 명확히 표시함.
  - 모든 거래가 지도에 매핑되었거나 최근 월이 확정 완료되었다고 오인시키지 않으며, `molit_api`는 "수집 시점 기준" 취소 제외임을, `legacy_csv`는 기존대로 "계약 취소/정정 미확인" 고지를 유지함.

---

## 2. 실행한 검증 결과

### 2.1 자동 회귀 및 실데이터 스냅샷 검증
- 실행 명령: `Rscript scripts/check.R`
- 실제 결과: **통과 (exit 0)**
  - `selection`: 20 passed
  - `snapshot`: 28 passed
  - `ui-regressions`: 49 passed (M-1 지번/최신명, M-2 동일좌표 유지/선택, M-3 비호환 격자 정리 및 0건 보존, M-6 한국어 UI/구분자/Esc 마크업, L-1 UTF-8 BOM 0건·유건 CSV, v2 `molit_api`·`legacy_csv` 출처 고지 및 `validate_snapshot()` 검증)
  - `Real snapshot validated: 64761 rows` (Codex가 생성한 실제 `molit_api` 스냅샷 v2: `2013-01-02 ~ 2026-11-27`, 64,761건, 227개 아파트)

### 2.2 라이브 브라우저 검증 (신규 로컬 프로세스 `http://127.0.0.1:3839/`, Orca 내장 브라우저)

| 검증 항목 | 실측 결과 |
|---|---|
| 좁은 데스크톱(`900×820`) 날짜·출처 배너·격자 모드 | `dateInputs` 잘림 0건(`clientW=scrollW=126/147`, 구분자 `~`). 상단 배너에 `2013-01-02 ~ 2026-11-27`, 수집 요청 `2013-01 ~ 2026-11`, 수집 시각 `2026-11-30T09:04:51Z`, 취소·해제 `2,064건`, 좌표 누락 `18,414건`, 잠정 집계 문구 표시 확인. 격자 모드에서 `aptMarkers=0`, `clusters=0`, `gridsCount=95`. |
| M-1 드롭다운 지번 구별 | 전체 227개 옵션 중 중복 라벨 `0건`. `능곡동 우남퍼스트빌 (493)` / `능곡동 우남퍼스트빌 (802)`, `장곡동 숲속마을 (806)` / `장곡동 숲속마을 (807)` 분리 확인. |
| M-4 실제 마우스 2개 격자 선택 및 주황 하이라이트 | 2개 격자 클릭 → `"2 개 격자 선택 · 거래 3,785건 · 아파트 8개 · 평균 평당가격 1,238만원"`, `aptMarkers=0`, `clusters=0`. 스크린샷에서 마커 가림 없이 주황색 선택 격자 2개 선명히 확인. |
| 2개 탭 세션 격리 | 탭 1에서 2개 격자 선택 중 탭 2는 독립적으로 `"전체 관심 지역 · 거래 64,761건 · 아파트 227개 · 평균 평당가격 1,231만원"` 유지. |
| 키보드 `Escape` 격자 해제 | `orca keypress --key Escape` 실행 시 즉시 `"전체 관심 지역 · 거래 64,761건 · 아파트 227개 · 평균 평당가격 1,231만원"`으로 복원. |
| M-3 비호환 법정동 변경 시 격자 자동 해제 | 1개 격자 선택(`1,737건`) 상태에서 `법정동 = 거모동` 선택 → 비호환 격자 자동 해제 후 `"전체 관심 지역 · 거래 1,381건 · 아파트 8개 · 평균 평당가격 822만원"` 정상 표시. |
| M-6 한국어 DT 표 & L-1 UTF-8 BOM CSV 일치 | 헤더 9열(`거래일, 법정동, 지번, 아파트, 건축연도, 전용면적(㎡), 층, 거래금액(만원), 평당가격(만원/평)`), `dtInfo="전체 1,381건 중 1–20건 표시"`, `dtSearch="표 내 검색:"`. CSV 응답 `hasBom=true`, `1,382줄`(헤더 1 + 1,381행), 첫 행(`2026-10-27, 거모동, 1765-5, 녹원, ...`) 표와 100% 일치. |
| M-2 `장곡동` 클러스터·스파이더파이 | `아파트 선택` 모드 + `장곡동`(11개 아파트)에서 클러스터 클릭 → 동일 좌표 `진말대우/진말우성아파트` 포함 11개 마커 전개 및 `spiderLegs=2` 확인(스크린샷 육안 확인). |
| 0건 빈 결과 & 모드 전환 시 잔존 마커/클러스터 0 | `장곡동` + `거모동1765-5녹원` 0건 상태에서 `aptMarkers=0`, `clusters=0`, DT `"조건에 해당하는 거래가 없습니다."`, CSV `hasBom=true`·`1줄`(헤더만). `격자 선택` 모드 복귀 후에도 `aptMarkers=0`, `clusters=0` 확인. |
| `데이터 정보` 탭 v2 출처 확인 | `RTMSDataSvcAptTradeDev (molit_api)`, 수집 완료 시각, 요청/표시 기간, `87,726건 / 취소 2,064건 / 입력 85,662건`, `좌표 누락 18,414건`, `분석 입력 중복 204건 / 유지 중복 161건`, 잠정 집계 및 사후 취소·정정 고지 모두 일치. |
| 모바일(`390×844`, `--mobile`) | 날짜 잘림 0건(`clientW=scrollW=150`), 지도 높이 `330px`, 격자 모드 `aptMarkers=0`·`clusters=0`·`gridsCount=95` 확인. (참고: Bootstrap `.row` 여백 영향으로 문서 수준 `overflowX=3px`가 남아 있음.) |

---

## 3. 남은 블로커 및 후속 과제 (UI 범위 외)

1. **깨끗한 Linux CI 및 스테이징 배포 미검증**: Ubuntu 22.04 GitHub Actions에서의 `renv::restore()` 및 `shinyapps.io` 스테이징 배포(특히 Linux 환경 `ggplot2` 한글 차트 폰트 렌더링 및 `terra`/`raster` 빌드)는 아직 실행되지 않음.
2. **좌표 누락 및 공식 시흥시 경계 미완료**: 현재 API 스냅샷 기준 85,662건 중 좌표 누락 `18,414건`, 주변 범위 밖 `2,487건`이 제외되어 있으며 공식 행정경계 공간 검증은 후속 과제임.
3. **기존 운영 롤백 자산 미확보**: 기존 `Siheunghouseprice` 앱의 누락된 4개 공간 RData 확보 및 스테이징 검증·동시접속 부하 측정이 완료되기 전에는 운영 교체를 진행하지 않아야 함.
4. **소소한 후속 UI 개선(비블로커)**: 모바일 `3px` 미세 가로 넘침 정리, PCA 탭 단지 라벨/분산 설명률(%) 표시, 격자 미선택 시 분포·추이 단일 선 처리.
