# Antigravity 독립 검토 보고서

- 검토 일시: 2026-11-30
- 검토 대상: `C:/Users/USER/Documents/Siheung_house_price_predict` (`app/`, `scripts/`, `tests/`, `DESCRIPTION`, `renv.lock`, `.github/`, `README.md`, `docs/`)
- 검토 방식: 코드·설정·문서 정적 검토, 실제 스냅샷(`app/data/snapshot.rds`) 및 원본 CSV 대조, `Rscript scripts/check.R` 실행, `Shiny testServer` 경계 조건 검증, Orca 내장 브라우저에서 실행 중인 로컬 앱(`http://127.0.0.1:3838/`) 데스크톱·모바일·다중 세션·CSV 다운로드·스크린샷 실측 검증.
- 편집 범위: 기존 파일 미수정, 원격 Git/배포/외부 API/비밀 설정 미접근. 본 문서(`docs/ANTIGRAVITY_REVIEW.md`)만 신규 작성.

---

## 1. 운영 교체 가능 여부 판정

**판정: 현재 상태로는 운영 교체 불가 (스테이징 검증 및 데이터·CI 선행 보완 필요).**

1차 안정화에서 과거 앱의 핵심 결함(필터된 행 인덱스로 원본 거래를 재선택하던 지역 혼입 버그, 10개 격자 제한, 빈 결과/소표본 크래시, 시작 시 불필요한 공간 연산)은 구조적으로 해소되었고, 로컬 자동 검증·스냅샷 무결성·실제 브라우저 마우스 격자 선택/해제·CSV 일치·세션 격리까지 정상 동작을 확인했다.

그러나 다음 두 갈래의 블로커 때문에 기존 운영 서비스(`Siheunghouseprice`)를 즉시 교체할 수 없다.

1. **데이터·자산·롤백 블로커 (문서화된 미해결 선행 조건)**
   - 기존 배포 앱의 누락된 4개 공간 RData(`grid_siheung.rdata`, `grid_price.rdata`, `siheung_boundary.rdata`, `circle_marker.rdata`)가 미확보되어 현 시점에서 교체 시 원복(롤백)이 불가능하다.
   - 기존 서비스 README 기준 74,369건 대비 현재 스냅샷은 62,111건으로, 좌표 누락 15,409건(77개 주소)과 범위 밖 제외 1,950건(8개 주소: 성남시 은행동·울산시 신천동 오지오코딩)이 빠져 있어 데이터 완전성과 동등성이 미충족이다.
   - 공식 시흥시 행정경계 공간 검증과 실거래 계약 취소·해제·정정 반영이 아직 적용되지 않았다.
2. **구현·CI·배포 검증 블로커 (이번 검토에서 확인)**
   - `.github/workflows/check.yml`의 Ubuntu 22.04 빌드가 `renv.lock`의 컴파일 의존성(`curl`/`openssl`/`PKI`/`s2`/`png` 등)용 시스템 개발 헤더를 모두 설치하지 않아 깨끗한 Linux CI 복원 실패 위험이 높다(실제 Linux 복원·CI·스테이징 배포 미검증).
   - `duplicate_source_rows_retained` 회계 불일치(4,074건 vs 실제 유지 3,360건), 동일 `(법정동, 아파트명)` 서로 다른 단지 2쌍 식별 불가, 동일 좌표 마커 완전 중첩 3쌍, 격자 선택 시 마커 시각 가림 및 사이드바 필터 변경 시 0건 트랩 등 사용자 대면 결함이 남아 있다.

---

## 2. 심각도 순 검토 결과

### [높음] H-1. Linux CI 시스템 라이브러리 누락 및 과거 고정 버전 소스 컴파일 실패/타임아웃 위험

- **파일/행**: `.github/workflows/check.yml:13-20`, `renv.lock` (`curl 6.0.1`, `openssl 2.3.0`, `PKI 0.1-14`, `s2 1.1.7`, `sf 1.0-19`, `terra 1.8-5`, `units 0.8-5`, `png 0.1-8`, `sass 0.4.9`, `httpuv 1.6.15`)
- **재현 조건**: 깨끗한 `ubuntu-22.04` GitHub Actions 러너에서 워크플로우를 실행해 `r-lib/actions/setup-renv@v2`로 `renv.lock` 복원을 시도할 때.
- **영향**:
  - 워크플로우는 `libudunits2-dev libgdal-dev libgeos-dev libproj-dev`만 설치한다. `renv.lock`은 2024년 말 R 4.4.2 기준 과거 고정 버전(`Repositories: https://cloud.r-project.org`)을 기록하고 있어, Posit Public Package Manager의 `latest` 바이너리 저장소에서 정확히 일치하는 바이너리를 찾지 못하고 CRAN Archive 소스 빌드로 떨어질 가능성이 높다.
  - 소스 컴파일 시 `openssl`/`PKI`/`s2`는 `libssl-dev`, `curl`은 `libcurl4-openssl-dev`, `png`는 `libpng-dev`가 필요하며, `sf`·`s2`·`terra`·`sass`·`httpuv`를 2코어 러너에서 동시 컴파일하면 `timeout-minutes: 25`를 초과하거나 헤더 누락으로 즉시 실패할 수 있다.
  - 또한 `leaflet 2.2.2` 의존성 때문에 `rsconnect::appDependencies("app")` 결과 68개 패키지에 `raster`·`sp`·`terra`가 포함되어 있어, shinyapps.io 리눅스 컨테이너 배포 시에도 공간 패키지 빌드 시간·메모리를 스테이징에서 반드시 실측해야 한다.
- **수정 제안**:
  - `.github/workflows/check.yml`의 apt 설치 목록에 `libssl-dev libcurl4-openssl-dev libpng-dev`를 추가하고, 가능하면 R 4.4.2 시점과 호환되는 날짜 고정 RSPM 바이너리 스냅샷 또는 `pak`/캐시 전략을 적용한 뒤 실제 GitHub Actions에서 1회 이상 녹색 빌드를 확인한다.
  - CI 전용 의존성(`sf`, `rsconnect`, `testthat`)과 런타임 앱 의존성(`app/`)의 분리를 검토하거나, `shinyapps.io` 스테이징 배포에서 `terra`/`raster` 빌드 성공 여부를 선행 검증한다.

### [높음] H-2. `duplicate_source_rows_retained` 제외 회계 불일치 (4,074건 vs 실제 유지 3,360건)

- **파일/행**: `scripts/build-functions.R:55-59`, `app/R/server.R:122`, `app/data/snapshot.json:22`, `docs/MODERNIZATION.md:24`
- **재현 조건**: `price_last.csv`(79,470건)와 `아파트위도경도할당.csv`(239개 주소)로 `build_snapshot()`을 실행하거나 앱의 `데이터 정보` 탭을 확인할 때.
- **영향**:
  - `scripts/build-functions.R:59`는 `duplicate_source_rows_retained = sum(duplicated(raw))`를 계산한다. 이는 좌표 누락(15,409건)과 범위 밖(1,950건)으로 **이미 제외된 행의 중복(714건)**까지 포함한 전체 원본 중복 건수(**4,074건**)이다.
  - 실제 최종 스냅샷(`data`, 62,111건)에 유지(retained)된 완전 동일 행은 `sum(duplicated(raw[keep, ]))` 기준 **3,360건**이다.
  - 메타데이터 탭(`app/R/server.R:121-122`)에서 `"최종 표시: 62111 건"` 바로 아래에 `"원본에서 완전히 동일한 행: 4074 건 (거래 고유번호가 없어 임의 삭제하지 않음)"`으로 표시되어, 감사·사용자 입장에서 표시 데이터 내 중복 규모를 실제보다 714건 과대 해석하게 된다.
- **수정 제안**:
  - `duplicate_source_rows_retained = sum(duplicated(raw[keep, , drop = FALSE]))`(3,360건)으로 수정하고, 원본 전체 중복 수(4,074건)도 함께 남기고 싶다면 `duplicate_source_rows_raw`와 `duplicate_source_rows_retained`를 명시적으로 분리한다.
  - `tests/testthat/test-snapshot.R:17-34`에 제외된 행 중 중복 행이 포함된 케이스를 추가해 `duplicate_source_rows_retained`가 유지된 행만 세는지 회귀 테스트한다.

### [중간] M-1. 같은 법정동·같은 아파트명인데 서로 다른 단지(`apt_id`)인 2쌍을 UI·지도·표·CSV에서 구별 불가

- **파일/행**: `app/R/ui.R:3-5`, `app/R/server.R:58`, `app/R/server.R:101-103`
- **재현 조건**: 실제 스냅샷(62,111건, 231개 아파트)을 로드한 앱에서 `아파트` 드롭다운을 열거나, 해당 단지의 지도 마커·거래 내역 표·CSV를 조회할 때.
- **실측 데이터**:
  - `능곡동 우남퍼스트빌`:
    - `능곡동802우남퍼스트빌` (격자 `g_939000_1929500`, 178건, 평균 면적 135.9㎡, 건축연도 2008, `126.8152, 37.3637`)
    - `능곡동493우남퍼스트빌` (격자 `g_939000_1930500`, 160건, 평균 면적 84.9㎡, 건축연도 2011, `126.8133, 37.3747`) — 약 1.2km 떨어진 완전히 다른 단지
  - `장곡동 숲속마을`:
    - `장곡동806숲속마을` (886건, 평균 면적 61.0㎡)
    - `장곡동807숲속마을` (782건, 평균 면적 73.1㎡)
- **영향**:
  - 내부 필터(`apt_id`)는 서로 분리되어 있으나, `app/R/ui.R:5`는 표시 라벨을 `paste(apt$dong_nm, apt$apt_nm)`으로만 구성해 드롭다운에 `"능곡동 우남퍼스트빌"`과 `"장곡동 숲속마을"`이 각각 동일한 이름으로 2개씩 노출된다.
  - 지도 툴팁(`app/R/server.R:58`)도 동일한 이름만 표시하고, 거래 내역 표와 CSV(`app/R/server.R:101-103`)에는 지번/`apt_id` 열이 없어 내보낸 CSV에서도 두 단지를 구분할 수 없다.
- **수정 제안**:
  - 스냅샷에 지번(`jibun`) 또는 정제된 주소 컬럼을 보관하거나, 최소한 동일 `(dong_nm, apt_nm)`이 중복되는 경우(또는 전체 단지) 드롭다운·지도 툴팁에 지번(`예: 능곡동 우남퍼스트빌 (802)` / `(493)`)을 병기한다.
  - `table_data()`(표 및 CSV)에도 `지번` 또는 `아파트식별자(apt_id)` 열을 추가해 내보내기 추적성을 확보한다.

### [중간] M-2. 동일 좌표 `(lon, lat)` 아파트 3쌍의 원형 마커 완전 중첩으로 지도 선택 불가

- **파일/행**: `app/R/server.R:56-62`, `scripts/build-functions.R:33`
- **재현 조건**: 지도 선택 방식을 `"아파트 선택"`으로 전환한 뒤 아래 3쌍의 아파트 마커를 호버·클릭할 때.
- **실측 데이터** (스냅샷 내 정확히 동일한 `(lon, lat)`을 가진 3쌍, 6개 단지):
  - `장곡동828진말대우아파트` / `장곡동828진말우성아파트` (`126.7866, 37.38036`)
  - `은행동241동경5차` / `은행동241-1산호아파트` (`126.7971, 37.43513`)
  - `장현동540새재마을청구` / `장현동540새재마을대동` (`126.7993, 37.37986`)
- **영향**: `addCircleMarkers`가 동일 픽셀 좌표에 두 원형 마커를 겹쳐 그리므로 아래쪽에 그려진 3개 아파트는 `"아파트 선택"` 모드에서 마우스 호버(이름/건수 확인)와 클릭 선택 자체가 불가능하다.
- **수정 제안**:
  - 근본적으로는 좌표 복구 단계에서 단지별 정확한 좌표를 부여하고, 동일 좌표가 남는 경우에는 표시 단계에서만 미세 오프셋(jitter)을 주거나 클릭/팝업에서 같은 위치의 단지 목록을 선택할 수 있게 처리한다.

### [중간] M-3. 격자 선택 상태에서 사이드바 `법정동`/`아파트` 변경 시 격자 선택이 잔존해 빈 결과(0건) 유발

- **파일/행**: `app/R/server.R:10-14`, `app/R/server.R:22-31`
- **재현 조건**:
  1. 지도에서 `능곡동` 격자 1개(`g_939000_1929500`)를 클릭한다(`613건`).
  2. `격자 선택 해제`를 누르지 않은 채 사이드바에서 `법정동 = 정왕동` 또는 `아파트 = 정왕동 신한미지엔`을 선택한다.
- **영향**:
  - 지도 마커 클릭(`app/R/server.R:27-29`)에서는 `selected_grids(character())`와 `dong = ""`를 자동 정리하지만, 사이드바에서 `dong`이나 `apt`를 직접 선택할 때는 `selected_grids`가 유지된다.
  - `selected()`가 `filtered()`와 기존 `selected_grids()`의 교집합을 취하므로 즉시 `0건`이 된다(`testServer` 실측 확인: `"1 개 격자 선택 · 조건에 해당하는 거래가 없습니다"`). 특히 아래 M-4처럼 선택된 격자가 마커에 가려 잘 보이지 않는 상태에서는 사용자가 원인을 파악하기 어렵다.
- **수정 제안**:
  - `input$apt`가 비어 있지 않은 값으로 선택되거나 `input$dong`이 변경될 때 기존 `selected_grids()`가 새 필터와 교집합이 없으면 자동 해제하거나(또는 `apt` 선택 시 지도 마커 클릭과 동일하게 `selected_grids(character())`로 일관화), 빈 결과 안내 문구에 `"현재 선택된 N개 격자를 해제하면 필터 전체 M건을 볼 수 있습니다"`처럼 명확한 복구 안내를 제공한다.

### [중간] M-4. 격자 선택 모드에서 원형 마커가 격자 및 선택 하이라이트를 시각적으로 가림

- **파일/행**: `app/R/server.R:35-63`
- **재현 조건**: 초기 화면(`격자 선택` 모드)에서 지도 위 격자를 확인하거나 1~2개 격자를 클릭할 때 (데스크톱 `1280×900` 및 모바일 `390×844` 스크린샷 실측).
- **영향**:
  - `options = leaflet::pathOptions(interactive = identical(input$map_mode, "apt"))` 덕분에 마커에 `pointer-events: none`이 적용되어 **클릭 이벤트 차단 문제는 실제 브라우저에서 해결됨**을 확인했다.
  - 그러나 초기 줌에서 500m 격자는 **8~9×8~9px**(`weight = 1`, `fillOpacity = 0.06`)에 불과한 반면, 원형 마커는 반경 최대 12px(**지름 24px**, `fillOpacity = 0.7`, 진한 청록색 `#146780`)으로 그려져 격자선과 선택 하이라이트(`#167d9a`, `fillOpacity = 0.2`)를 시각적으로 거의 완전히 덮는다.
  - 실제 2개 격자 선택 후 캡처한 스크린샷에서도 어느 2개 격자가 선택되었는지 육안으로 구분하기 매우 어려웠다.
- **수정 제안**:
  - `map_mode == "grid"`일 때는 원형 마커를 숨기거나 아주 낮은 투명도(`fillOpacity = 0.2`, 작은 고정 반경 `radius = 3`)로 낮추고, `selection` 그룹은 마커보다 위쪽 pane(`addMapPane(..., zIndex = 450)`)에 선명한 대비색(예: 주황/amber 테두리 + 높은 불투명도)으로 그려 선택 상태를 명확히 보이게 한다.

### [중간] M-5. `validate_snapshot()`이 UI·메타데이터 탭이 참조하는 필수 메타데이터 필드와 정합성을 검증하지 않음

- **파일/행**: `app/R/data.R:45-70`, `app/R/ui.R:13-17`, `app/R/server.R:113-126`
- **재현 조건**: `bundle$metadata`에서 `date_min`, `quality`, `generated_at_utc`가 누락(`NULL`)되거나 `quality` 합계가 맞지 않는 스냅샷으로 `validate_snapshot()` 및 `app_ui()`를 호출할 때.
- **실측 결과**:
  - `date_min`, `quality`, `generated_at_utc`를 모두 `NULL`로 제거한 스냅샷이 `validate_snapshot()`을 오류 없이 통과했다(`PASSED_VALIDATE`).
  - 해당 스냅샷으로 `app_ui()`를 실행하면 오류가 나지 않고 `"거래 자료:  ~ 2024-12-31"`, `"원본 NULL건 중 좌표·기본값 검사를 통과한 62,111건을 표시합니다."`처럼 깨진 안내 문구가 그대로 렌더링된다.
  - 또한 `validate_snapshot()`은 `quality$included_rows == nrow(d)`, `quality$apartments == length(unique(d$apt_id))`, `source_rows == invalid_rows + missing_coordinates + outside_envelope + included_rows`, `as.Date(metadata$date_min) == min(d$date)`, 문자 컬럼의 타입·비공백 여부, `lon`/`lat` 유효 위경도 범위(`-180..180`, `-90..90`)를 검증하지 않는다.
- **수정 제안**:
  - `validate_snapshot()`에서 `metadata$date_min`(및 `min(d$date)` 일치), `metadata$generated_at_utc`, `metadata$quality`의 모든 필수 정수 필드와 합계 불변식(`source_rows == invalid_rows + missing_coordinates + outside_envelope + included_rows`, `included_rows == nrow(d)`, `apartments == length(unique(d$apt_id))`)을 검증하고, `tests/testthat/helper-project.R`의 `fixture_bundle()`과 `test-snapshot.R`도 이에 맞게 보강한다.

### [중간] M-6. 데스크톱 좁은 사이드바에서 `거래 기간` 날짜 입력창 잘림 및 영문 UI 혼재

- **파일/행**: `app/R/ui.R:19,25`, `app/R/server.R:108`
- **재현 조건**: 데스크톱 브라우저에서 `sidebarPanel(width = 3)` 폭이 좁을 때(실측 뷰포트에서 각 날짜 입력창 폭 `57px`, `scrollWidth: 83px`).
- **영향**:
  - `dateRangeInput("dates", ...)`의 시작일·종료일이 `"2013-0"` / `"2024-1"`처럼 잘려 보여 사용자가 현재 선택된 월·일을 읽을 수 없다(스크린샷 실측 확인).
  - `separator = "~"`가 지정되지 않아 영문 `"to"`가 표시되며, DT 테이블의 페이지네이션·검색·항목 수 문구(`Show 20 entries`, `Search:`, `Showing 1 to 20 of 2,011 entries`)도 `emptyTable`을 제외하면 영문 기본값 그대로 노출된다.
- **수정 제안**:
  - `dateRangeInput`에 `separator = "~"`를 추가하고, CSS에서 `.input-daterange`를 좁은 사이드바에서 세로 스택하거나 `sidebarPanel(width = 4)` / 최소 폭 확보로 `YYYY-MM-DD` 전체가 항상 보이게 조정한다.
  - `DT::datatable(..., options = list(language = ...))`에 한국어 표시 문자열(`search`, `lengthMenu`, `info`, `paginate` 등)을 함께 지정한다.

### [낮음] L-1. CSV 다운로드에 UTF-8 BOM 미포함 (Windows Excel 한글 깨짐 가능)

- **파일/행**: `app/R/server.R:110-112`
- **재현 조건**: 앱에서 `"거래 CSV 저장"`으로 다운로드한 파일을 한국어 Windows Microsoft Excel에서 더블클릭해 열 때.
- **실측 결과**: 실제 다운로드 응답 바이트 검사에서 `Content-Type: text/csv`, `hasBom: false` 확인. UTF-8 에디터·R·Python에서는 정상이나, 한국어 Windows Excel은 BOM 없는 UTF-8 CSV를 CP949로 오인해 한글 헤더(`거래일`, `법정동`, `아파트`)와 값을 깨뜨린다.
- **수정 제안**: `downloadHandler`에서 UTF-8 BOM(`"\ufeff"`)을 선두에 기록한 뒤 `write.csv(..., append = TRUE)`(또는 `writeBin(charToRaw("\xef\xbb\xbf"), con)` 후 본문 작성)를 사용하거나, 다운로드 안내에 UTF-8 인코딩을 명시한다.

### [낮음] L-2. `scripts/deploy.R`의 `app/R/` 와일드카드 수집 및 `server`·`renv` 사전 확인 미비

- **파일/행**: `scripts/deploy.R:11-15`
- **재현 조건**: `app/R/` 디렉터리에 임시 `.R` 파일이 남아 있거나, 로컬 `rsconnect`에 `shinyapps.io` 외 다른 서버가 등록된 상태에서 `Rscript scripts/deploy.R`를 실행할 때.
- **영향**:
  - `paste0("R/", list.files("app/R", pattern = "\\.R$"))`는 와일드카드이므로 의도치 않은 임시 `.R` 파일이 번들에 포함될 수 있다.
  - `rsconnect::deployApp()`에 `server = "shinyapps.io"`가 명시되지 않았고, `renv` 라이브러리 활성화/일치(`renv::status()`) 검사 없이 배포가 진행될 수 있다.
  - 반면 스테이징 기본값(`Siheunghouseprice-staging`)과 `--production` 명시 플래그, 루트 원본/비밀 파일 제외 구조 자체는 적절하다.
- **수정 제안**: `files`를 `c("app.R", "R/data.R", "R/server.R", "R/ui.R", "www/app.css", "data/snapshot.rds")`처럼 명시적 허용 목록으로 고정하고, `server = "shinyapps.io"`를 명시하며(필요 시 환경변수 오버라이드), 배포 전 `renv` 활성화 여부를 확인한다.

### [낮음] L-3. `snapshot.json`의 `sqm_per_pyeong` 정밀도 절삭 및 `build-functions.R`의 `Sys.Date()`/`con_year` 경계

- **파일/행**: `scripts/build-data.R:16`, `app/data/snapshot.json:14`, `scripts/build-functions.R:14,17`
- **재현 조건**: `scripts/build-data.R` 실행 후 `app/data/snapshot.json` 확인, 또는 향후 입주 전 거래(`con_year > 거래연도`)가 포함된 신규 실거래 CSV 입력 시.
- **영향**:
  - `jsonlite::write_json()` 기본값 `digits = 4`로 인해 `snapshot.json`에는 `"sqm_per_pyeong": 3.3058`로 저장되어 실제 계산·RDS·UI 문구(`3.305785`)와 끝자리가 다르다.
  - `dates <= Sys.Date()`는 빌드 머신 시계에 따라 결과가 달라질 수 있고, `raw$con_year <= as.integer(format(dates, "%Y"))`는 현 `price_last.csv`에서는 0건 제외였으나 신규 실거래 데이터에서 준공 직전 거래를 `invalid_rows`로 오분류할 수 있다.
- **수정 제안**: `write_json(..., digits = NA)`로 전체 정밀도를 보존하고, `con_year` 상한과 기준일 정책을 데이터 수집 규격 확정 시 명시적 파라미터로 분리한다.

### [낮음] L-4. 차트 가독성·정보성 보완 (PCA 라벨 부재, 미선택 시 2선 완전 중첩, Linux 한글 폰트 미보장)

- **파일/행**: `app/R/data.R:41-42`, `app/R/server.R:76-97`
- **재현 조건**:
  - 격자 미선택 상태에서 `거래 분포`·`월별 추이` 탭 확인 시: `"필터 전체"`와 `"관심 지역"`이 동일한 데이터여서 두 선이 100% 겹쳐 범례만 2개로 보인다.
  - `아파트 특성 (PCA)` 탭 확인 시: `apartment_pca()`가 `apt_id`·`apt_nm`을 반환하지만 플롯(`server.R:94-96`)은 점만 표시해 어느 점이 어떤 아파트인지, PC1/PC2 설명 분산 비율(%)이 얼마인지 알 수 없다.
  - `월별 추이` 탭: `geom_line()`만 사용해 거래가 드문 기간의 결측 월이 직선으로 연결되며 실제 관측 월 위치가 구분되지 않는다.
  - Linux(shinyapps.io/Ubuntu) 배포 시: `ggplot2`에 한글 폰트 설정·패키지(`showtext`/폰트 번들 등)가 없어 한글 축·범례가 깨질 가능성이 높다.
- **수정 제안**: 미선택 시 단일 시리즈만 그리거나 범례를 구분하고, `월별 추이`에 `geom_point()` 추가, PCA 축에 분산 설명률(%) 및 소수 단지 시 라벨 표시를 검토한다. 스테이징 배포 시 Linux 환경의 한글 차트 렌더링을 반드시 육안 확인한다.

### [낮음] L-5. 모바일(`390×844`) 격자 터치 타깃 크기(8×8px) 및 미세 가로 넘침(3px)

- **파일/행**: `app/www/app.css:15`, `app/R/server.R:32-42`
- **재현 조건**: 모바일 뷰포트(`390×844`, `--mobile`)에서 앱 초기 화면 및 `거래 내역` 탭을 열 때.
- **실측 결과**:
  - `@media(max-width: 767px)`에 따라 지도 높이 `330px`, DT 표 내부 가로 스크롤(`scrollBodyClientW: 332`, `scrollBodyScrollW: 439`), 격자 선택/해제 동작은 정상이었다.
  - 다만 문서 수준에서 `overflowX: 3px`가 관찰되었고, 초기 줌에서 500m 격자가 `8×8px`로 작고 마커에 가려져 줌인 없이 손가락으로 특정 격자를 고르기는 매우 어렵다.
- **수정 제안**: 모바일에서 미세 `3px` 가로 넘침의 원인 요소(Bootstrap `.row` 음수 마진 등)를 `overflow-x: clip` 또는 패딩 정리로 제거하고, M-4와 함께 격자 모드 시 줌 유도 안내 및 격자 시인성을 개선한다.

### [낮음] L-6. 운영·검증 문서 보완 포인트

- **파일/행**: `docs/VALIDATION.md:20`, `docs/OPERATIONS.md:43-51,58,72`
- **내용**:
  - `docs/VALIDATION.md:20`은 `"기존 데이터 수집 파일의 API 키 하드코딩을 환경변수 참조로 교체함"`이라고 적고 있으나, 어느 기존 파일이 변경되었는지 파일명이 명시되지 않아 `README.md:48`("기존 분석 스크립트와 원본 파일은 원래 위치에 보존")와 범위 경계가 다소 모호하다.
  - `docs/OPERATIONS.md:72`는 누락된 4개 RData 확보를 잘 명시하고 있으나, `shinyapps.io` 플랫폼에서는 기존에 배포된 앱 번들을 다시 내려받을 수 없으므로 원 작성자의 로컬 보관본 또는 별도 백업 없이는 롤백이 불가함을 명시하면 의사결정 오해를 더 줄일 수 있다.
  - `docs/OPERATIONS.md:43-51`의 브라우저 체크리스트에 격자 선택 후 사이드바 필터 변경, 동명이아파트 구별, Linux 스테이징 차트 한글 렌더링 확인 항목을 추가하는 것이 좋다.

---

## 3. 실행한 검증의 실제 결과

### 3.1 자동 회귀 및 스냅샷·의존성 감사

| 검증 항목 | 실행 명령 / 방법 | 실제 결과 |
|---|---|---|
| 전체 자동 회귀 테스트 | `Rscript scripts/check.R` | **통과** (`selection: 20 passed`, `snapshot: 13 passed`, `Real snapshot validated: 62111 rows`, exit 0) |
| 스냅샷 수치·기간 정합성 | `app/data/snapshot.rds` vs `price_last.csv` · `아파트위도경도할당.csv` 직접 대조 | 총 `62,111건`, `231개 아파트`, `96개 격자`, 기간 `2013-01-02 ~ 2024-12-31` 일치. `invalid_rows=0`, `missing_coordinates=15,409`(77개 주소), `outside_envelope=1,950`(8개 주소: 성남시 은행동 7개·울산시 신천동 1개). `floor <= 0` 0건, 공백 불일치 0건, CSV 수식 접두사(`= + - @`) 0건. 단, `duplicated(raw)=4,074` vs 유지된 중복 `3,360` 불일치 확인(H-2). |
| 동명이아파트·중복 좌표 검사 | `snapshot.rds` 유일성 검사 | 동일 `apt_id` 내 다중 `dong_nm`/`apt_nm` 0건. **동일 `(dong_nm, apt_nm)` 다른 `apt_id` 2쌍(4개 단지)** 확인(M-1). **동일 `(lon, lat)` 다른 `apt_id` 3쌍(6개 단지)** 확인(M-2). |
| `renv.lock` & `rsconnect` 의존성 | `renv::status()`, `renv::dependencies()`, `rsconnect::appDependencies("app")` | R `4.4.2`, `renv.lock` 99개 패키지 모두 CRAN 출처, 내부 `Requirements` 누락 0건, `app/scripts/tests` 감지 패키지 누락 0건, `rsconnect::appDependencies("app")` 68개 모두 `renv.lock` 포함, `renv::status()` `synchronized: TRUE`. 단, `curl/openssl/PKI/s2/sf/terra/units/png`의 Linux 소스 빌드 시스템 헤더 위험 확인(H-1). |
| `validate_snapshot()` & `testServer` 경계 조건 | 스크래치 R 스크립트로 경계 케이스 직접 호출 | `date_min`/`quality`/`generated_at_utc` `NULL` 번들이 `validate_snapshot()` 통과(M-5). 격자 선택 후 타 지역 `dong`/`apt` 변경 시 `0건` 잔존 확인(M-3). `apt` 모드에서 shape 클릭 무시, `grid` 모드에서 marker 클릭 무시, `NA` 날짜 0건 처리 정상 확인. |

### 3.2 로컬 브라우저 UI 실측 검증 (`http://127.0.0.1:3838/`, Orca 내장 브라우저)

| 시나리오 | 검증 방법 | 실제 결과 |
|---|---|---|
| 초기 로딩·연결·스크린샷 | `1280×900` 데스크톱, DOM·WebSocket·콘솔·스크린샷 캡처 | HTTP 200, Shiny WebSocket `readyState === 1`, 요약 `"전체 관심 지역 · 거래 62,111건 · 아파트 231개 · 평균 평당가격 1,149만원"`, 96개 격자(`interactiveGrids: 96`), 231개 마커(`interactiveMarkers: 0`, `pointer-events: none`), `.shiny-output-error` 0건, 콘솔 에러 0건. 단, `거래 기간` 입력창 잘림(`w: 57, sw: 83`) 및 마커의 격자 시각 가림 확인(M-4, M-6). |
| 실제 마우스 격자 다중 선택·토글 해제 | 가시 격자 좌표 `(481, 557)`·`(571, 407)`에 실제 `mouse move/down/up` | 1번 클릭 → `1 개 격자 선택 · 거래 1,743건 · 아파트 4개 · 평균 평당가격 1,117만원`; 2번 추가 클릭 → `2 개 격자 선택 · 거래 3,754건 · 아파트 8개 · 평균 평당가격 1,199만원`; 1번 재클릭(토글 해제) → `1 개 격자 선택 · 거래 2,011건 · 아파트 4개 · 평균 평당가격 1,270만원`. 합산 정확(`1,743 + 2,011 = 3,754`). |
| 5개 탭·DT 표·CSV 일치 검증 | 1개 격자(2,011건, 4개 아파트) 상태에서 전 탭 순회 및 `#download` 실제 HTTP fetch | `월별 추이`·`PCA` 이미지 정상 렌더링, `거래 내역` DT `Showing 1 to 20 of 2,011 entries`, 첫 행 `2024-12-30 / 은행동 / 신명 / 1995 / 48.84 / 9 / 21200 / 1434.9`. CSV 응답 `200 OK`, `2,012줄`(헤더 1 + 데이터 2,011), 첫 행·단위 100% 일치, `hasBom: false`(L-1). `데이터 정보` 탭 메타데이터 일치. `격자 선택 해제` 버튼 클릭 시 `62,111건` 복원. |
| 아파트 선택 모드·마커 클릭·소표본 PCA | `"아파트 선택"` 라디오 클릭 후 마커 `(480, 171)` 마우스 클릭 | `interactiveMarkers: 231` 전환, 클릭 시 `정왕동 서해1`(`정왕동1886-3서해1`) 선택 및 `거래 356건 · 아파트 1개 · 평균 평당가격 1,020만원` 갱신. `PCA` 탭에 `"PCA에는 아파트 3개 이상과 변동이 있는 특성 2개 이상이 필요합니다."` 안내 표시(오류 없음). |
| 빈 결과(0건) 전 탭·CSV | `정왕동 서해1` + `거모동` 조합 | 요약·분포·추이·PCA 모두 한글 안내 문구 표시, 비검증 Shiny 에러 0건, DT `Showing 0 to 0 of 0 entries` / `"조건에 해당하는 거래가 없습니다."`, CSV `1줄`(헤더만, 데이터 0행). |
| 별도 세션 격리 | 두 번째 브라우저 탭 동시 개방 | 탭 1에서 격자 선택(`2,011건`) 중 탭 2는 독립적으로 `전체 관심 지역 · 거래 62,111건` 유지. |
| 모바일(`390×844`, `--mobile`) 전체 동선 | 모바일 뷰포트 리로드, 실제 격자 클릭 `(136, 477)`, DT 탭, 해제 버튼, 스크린샷 | 지도 높이 `330px`, 격자 클릭 → `1 개 격자 선택 · 거래 2,536건 · 아파트 6개`, DT 표 내부 가로 스크롤 동작(`clientW: 332`, `scrollW: 439`), `격자 선택 해제` → `62,111건` 복원, Shiny 에러 0건(bootstrap-datepicker deprecated 언어코드 warning 5건만 존재). 단, 문서 `overflowX: 3px` 및 격자 `8×8px`·마커 가림 확인(M-4, L-5). |

---

## 4. 확인하지 못한 사항 및 남은 데이터·배포 한계

이번 검토 범위·권한상 아래 항목은 직접 검증하지 못했으며, 운영 교체 전 별도 검증이 필요하다.

1. **깨끗한 Linux 환경 복원 및 GitHub Actions 실행**: 로컬 Windows 환경에서만 `renv`와 `check.R`을 검증했다. `ubuntu-22.04`에서 `renv::restore()` 및 `.github/workflows/check.yml`의 실제 통과 여부는 미확인이다(H-1).
2. **원격 스테이징/운영 배포 및 Linux 차트 한글 렌더링**: `rsconnect::deployApp()`을 실행하지 않았으므로 `shinyapps.io`에서의 `terra`/`raster`/`leaflet` 빌드, 시작 시간, Linux 환경 `ggplot2` 한글 폰트 정상 출력 여부는 미확인이다.
3. **동시접속 부하·메모리·장기 운영 안정성**: 2개 동시 탭의 세션 격리만 확인했으며, 다수 동시 세션에서의 메모리 사용량, 반응 속도, OSM 타일 장애 시 사용자 경험은 측정하지 않았다.
4. **원본 데이터 완전성·공식 행정경계·계약 취소/정정·원 배포 동등성**:
   - 포함된 231개 아파트의 극단 좌표(동 `126.8647`, 서 `126.6851`, 북 `37.45098`, 남 `37.32116`)는 시흥시 권역과 대체로 부합하나 공식 시흥시 행정경계 폴리곤 대조는 수행하지 않았다.
   - 좌표 누락 15,409건(77개 주소) 및 오지오코딩 1,950건(8개 주소)의 복구, 기존 서비스 74,369건과의 차이 규명, 계약 취소·정정 필터링, 기존 4개 공간 RData 확보 및 롤백 리허설은 모두 미완료다.
5. **실제 원격 저장소·계정 권한**: `MOON001208/Siheunghouseprice` 원격 저장소 반영 경로와 `shinyapps.io` 계정 권한은 접근하지 않아 확인하지 않았다.
