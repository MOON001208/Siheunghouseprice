# 시흥 아파트 실거래 비교

정적 웹앱은 브라우저에서 지도·필터·월평균·회귀선·PCA를 계산합니다. R 서버와 WebSocket 연결이 필요하지 않으며, 브라우저에 API 키를 전달하지 않습니다. 정기 갱신 대상은 정적 사이트이며, Shiny 주소는 2026-11-30 개선본으로 유지합니다.

- 정적 사이트: https://MOON001208.github.io/Siheunghouseprice/
- Shiny 버전: https://xoosl0331.shinyapps.io/Siheunghouseprice/
- [주기적 갱신 실행 기록](https://github.com/MOON001208/Siheunghouseprice/actions/workflows/static-pages.yml)
- [R 계산과 JavaScript 계산 비교](docs/STATIC_DATA_PARITY.md)
- [좌표 복구·미해결 범위](docs/DATA_RECOVERY.md)

## 로컬 실행

Python 3.10 이상, Node 24, R 4.4.2와 프로젝트 `renv` 환경을 사용합니다. 저장소의 `static/data`는 최초 배포 기준 자료입니다. 배포 시에는 최신 API 전체 이력을 다시 수집·검증합니다.

```powershell
npm ci --prefix static --ignore-scripts
node scripts/prepare-static.mjs
python -m http.server 3846 --bind 127.0.0.1 --directory static
```

http://127.0.0.1:3846/ 에서 확인합니다. 최신 로컬 RDS가 있다면 `Rscript scripts/export-static.R`로 정적 데이터만 다시 내보낼 수 있습니다.

## 갱신과 배포

GitHub Actions `Static site and weekly data refresh`가 매주 월요일 한국 시각 06:17에 실행되도록 구성했습니다. GitHub의 예약 작업은 지연되거나 건너뛰어질 수 있습니다. Actions 화면의 **Run workflow**에서 `refresh_data`를 켜서 수동 수집할 수도 있습니다. 코드만 변경해 push하거나 `refresh_data`를 끄면 현재 공개본의 해시 검증된 데이터를 재사용하므로, UI 수정 때문에 API를 반복 조회하거나 오래된 최초 자료로 되돌리지 않습니다. 장기 비활성 공개 저장소에서는 예약이 비활성화될 수 있으므로 실행 기록을 확인합니다.

`DATA_GO_KR_SERVICE_KEY`, `KAKAO_REST_API_KEY`는 저장소의 Actions Secrets에 보관합니다. 코드·정적 데이터·배포 번들에 넣지 않습니다. 수집은 2013년부터 현재 한국 시각 계약월까지 전체를 다시 조회해 취소·정정을 반영합니다. 검토한 단지 고유번호·주소·도로명 이력이 그대로인 좌표는 재사용하고 새 단지만 확인합니다. 수집과 R의 날짜 기준은 모두 한국 시각을 사용합니다.

키를 재발급하면 저장소 **Settings → Secrets and variables → Actions**에서도 두 값을 갱신합니다. PC의 `.Renviron`만 바꾸면 클라우드 작업에는 반영되지 않습니다.

검증 성공 시 `automation/last-validated-refresh.json`에 시각·건수·스냅샷 해시를 기록합니다. 주기적인 검증 기록이 저장소 활동으로 남습니다. 좌표 원장은 새 단지를 확인한 경우에만 바뀝니다. 정적 데이터·RDS·검증 보고서는 Actions의 `validated-data-<실행번호>` artifact로 90일 보관합니다. 이 기록은 데이터 검증 완료를 뜻하며, 실제 공개 배포 성공은 해당 실행의 마지막 Pages 단계에서 확인합니다.

필터·월평균·회귀·PCA의 R 기준 검사, 수집기 테스트, 스냅샷·격자·시 경계·기존 좌표 보존 검증을 통과한 뒤 GitHub Pages에 배포합니다. 새 주소가 불명확하거나 검증에 실패하면 배포하지 않습니다. 마지막 정상 공개본이 유지되며 실패 원인은 Actions 실행 기록에서 확인합니다. [갱신 절차](docs/STATIC_REFRESH.md).

거래 이력이 없는 신축을 포함한 전체 공동주택 재고는 별도 명부가 필요합니다. 철거된 과거 단지의 미해결 좌표는 현재 건물이나 다른 동네 위치로 대체하지 않습니다.

## 화면 사용

지역 선택에서는 여러 500m 격자를 함께 고릅니다. 아파트 선택에서는 점을 누르거나 지도 아래 검색으로 여러 단지를 추가합니다. 선택한 단지별 가격 추이는 가운데 차트의 **아파트별**, 지역 평균 비교는 **지역 비교**를 사용합니다. PCA는 특성 차이가 있는 유효 단지 3개 이상이 필요합니다. 크게 보기에서 단지명·지번을 검색할 수 있습니다.

CSV는 날짜·면적·건축연도·동네·지도 선택과 표 검색을 적용한 전체 행을 UTF-8 BOM으로 내보냅니다. 중복 거래 행은 원본대로 보존합니다. 시 경계는 지도 레이어 메뉴에서 켜고 끌 수 있습니다. 가격 지표는 전용면적 기준 만원/평이며, 단지별 구성 차이·월별 표본 수에 따라 평균이 달라질 수 있습니다.
