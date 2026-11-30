# 실행·배포·복구 절차

## 현재 공개 서비스 (2026-11-30)

기존 [Shiny 주소](https://xoosl0331.shinyapps.io/Siheunghouseprice/)는 85,544건·326개 단지·123개 격자의 개선본으로 배포했습니다. Linux 스테이징에서 한글 차트·배곧동 17개 분석을 확인한 뒤 기존 앱 ID `13687459`에 반영했고, 새 접속의 Shiny 연결·스타일·차트·건수와 오류 없음을 확인했습니다. 배포 번들 ID는 `12885494`입니다.

장기 운영의 주 서비스는 [정적 웹앱](https://moon001208.github.io/Siheunghouseprice/)입니다. [실행·정기 갱신 안내](../STATIC_APP.md)를 따릅니다. 웹 이용 중 R 서버나 API 키가 필요하지 않고 계산은 브라우저 Web Worker에서 수행합니다. 정기 갱신 대상은 정적 사이트이며 Shiny 버전은 위 개선본으로 유지합니다.

실제 서비스 저장소는 사용자가 지정한 `MOON001208/Siheunghouseprice`입니다. 로컬의 옛 `origin` 주소 `MOON001208/Siheung_house_price_predict`와 다르므로, 배포 소스는 명시한 서비스 저장소에 허용 목록으로 반영했습니다. 로컬 HEAD·index·origin과 원 연구 파일은 그대로 보존했습니다. 새 작업 환경은 서비스 저장소를 새로 clone해서 구성하는 편이 명확합니다.

GitHub Actions의 깨끗한 Ubuntu 22.04에서 `renv` 복원·R 검사 202항목·Python 수집/지오코딩/갱신 검사 23개·Node R 기준 비교 5개와 실제 API 전체 재수집·공간 검증·Pages 배포까지 통과했습니다. 실행 기록: [최초 통합 배포](https://github.com/MOON001208/Siheunghouseprice/actions/runs/46431406196), [별도 R CI](https://github.com/MOON001208/Siheunghouseprice/actions/runs/46431406225).

## 환경

기준 R은 이 PC에 설치된 4.4.2, 의존성은 `DESCRIPTION`과 `renv.lock`입니다. 이 잠금은 기존 설치 버전의 재현 기준이며 최신 보안 업데이트 적용을 의미하지 않습니다. 새 PC/CI에서의 실제 복원 성공은 별도로 확인해야 합니다.

```r
install.packages("renv") # renv가 없는 새 환경에서 한 번
renv::restore(prompt = FALSE)
renv::status()
```

RStudio에서는 이 프로젝트 폴더를 연 뒤 `source("scripts/run.R")`를 실행할 수 있습니다. 터미널에서는 프로젝트 루트에서 아래 명령을 사용합니다.

```powershell
Rscript scripts/build-data.R
Rscript scripts/check.R
Rscript scripts/run.R
```

`run.R`은 `127.0.0.1:3838`에 바인딩합니다. 다른 포트가 필요하면 `PORT` 환경변수를 사용합니다. Windows에서 현재 셸의 잘못된 `LC_ALL=C.UTF-8` 설정으로 시작 경고가 나올 수 있습니다. 스크립트는 데이터/화면 소스를 읽기 전에 UTF-8 CTYPE을 설정합니다. 셸 전체의 언어 설정은 변경하지 않습니다.

시흥시 테두리는 저장소에 포함된 `app/data/siheung-boundary.geojson`을 읽습니다. 원본에서 다시 만들 때만 `Rscript scripts/build-boundary.R`을 실행합니다. 고정된 2026-10-01 SGIS 기반 가공 자료에서 시흥시 20개 행정동을 합친 표시 경계이며, [출처·라이선스](../app/data/BOUNDARY_SOURCE.md)를 함께 보존합니다. 거래 스냅샷과 별개이고 앱 시작 중 외부 API나 경계 계산을 수행하지 않습니다. 배포 허용 목록에 경계 모듈·GeoJSON·출처 문서를 포함합니다.

## 데이터 준비

### API 수집 및 갱신

프로젝트 루트 `.Renviron`의 `DATA_GO_KR_SERVICE_KEY`에 공공데이터포털 인증키를 설정합니다. 수집기는 인코딩/디코딩 키를 한 번만 URL 인코딩하도록 처리하며, 키나 인증 URL을 로그·수집 메타데이터에 저장하지 않습니다. Python 3.10 이상이면 추가 패키지 없이 실행할 수 있습니다.

```powershell
python scripts/collect-transactions.py
Rscript scripts/build-data.R
Rscript scripts/check.R
```

기본 수집 범위는 2013년 1월~현재 한국 시각의 계약월, 지역코드는 시흥시 `41390`, API는 국토교통부 `RTMSDataSvcAptTradeDev`입니다. 신규 거래를 기존 CSV에 단순 추가하지 않고 기간 전체를 새로 조회해 그 시점의 취소·정정 상태를 반영합니다. 취소 표시 `O/Y/1/TRUE` 또는 해제사유발생일이 있는 행을 분석 CSV에서 제외하고 원본 XML에는 보관합니다. 거래 고유번호가 없으므로 동일 행을 임의 중복 제거하지 않습니다. 공개 API에 아직 반영되지 않은 신고·정정과 과거 자료의 한계까지 해결했다고 보장하지 않습니다.

요청은 타임아웃과 제한된 재시도를 사용합니다. 월별 모든 페이지의 건수가 일치한 경우에만 해당 월을 완료하고, 요청 기간 전체를 완료해야 통합 CSV와 완료 메타데이터를 생성합니다. 중단 시 출력에 표시된 수집 폴더로 이어받습니다.

```powershell
python scripts/collect-transactions.py --resume-run data/api/refresh-20261130
```

이어받기는 완료된 월별 CSV와 원본 XML의 체크섬을 검사한 뒤 재사용합니다. 이미 수집한 월을 API에서 다시 갱신하려면 **새 수집 실행**을 시작해야 합니다. 이어받기로 수집 시각이 새로 갱신되지는 않습니다. 페이지를 받는 동안 전체 건수가 달라지면 수집을 중단합니다. API가 트랜잭션 단위 스냅샷/고유 거래 ID를 제공하지 않아 동시 정정의 모든 경우를 완전히 탐지하는 것은 아닙니다.

`data/api/<실행시각>/`에는 `raw/YYYYMM/page-*.xml`, `monthly/YYYYMM.csv`, `manifest.json`, `transactions.csv`, `transactions.metadata.json`을 저장합니다. `data/api/current.json`은 마지막 전체 기간 수집본을 가리킵니다. 부분 기간 시험 조회는 전체 수집본 포인터를 교체하지 않습니다.

```powershell
# 특정 기간만 별도 확인 (이 결과로 전체 이력을 덮어쓰지 않음)
python scripts/collect-transactions.py --start 202610 --end 202611
```

위 명령은 로컬 Shiny 자료의 수동 갱신 절차입니다. 정적 서비스의 자동 갱신은 `.github/workflows/static-pages.yml`과 `scripts/refresh-static.py`를 사용합니다. API 원문과 신청 안내: <https://www.data.go.kr/data/15126468/openapi.do>

### 복구 좌표 사용

현재 기본 빌드는 `data/geocoding/current.json`이 가리키는 `apt_seq` 기반 좌표 캐시를 사용합니다. [좌표 복구·검증·발행 절차](DATA_RECOVERY.md)를 참고합니다. API 수집본이 새로 바뀌면 기존 좌표 메타데이터의 원본 해시가 맞지 않아 빌드를 중단하므로, 새 지오코딩 실행과 공간 검증 후 좌표 포인터도 함께 갱신해야 합니다. 옛 좌표 파일을 임의로 덮어쓰거나 불일치 검사를 우회하지 않습니다.

### 스냅샷 생성

기본 입력은 `data/api/current.json`이 가리키는 전체 수집 CSV와 루트의 `아파트위도경도할당.csv`이고, API 수집 포인터가 없을 때만 `price_last.csv`를 사용합니다. 출력은 `app/data/snapshot.rds`, `app/data/snapshot.json`입니다. 다른 파일은 다음처럼 지정합니다.

```powershell
Rscript scripts/build-data.R transactions.csv coordinates.csv app/data/snapshot.rds
```

입력 필수 열·좌표 주소 중복·날짜·가격·면적·좌표를 검사합니다. 좌표 주소 중복은 거래 행을 증식시킬 수 있으므로 준비를 중단합니다. 거래 자체의 완전히 동일한 행은 고유 거래번호가 없어 유지하고 건수만 기록합니다. 평당가격은 `거래금액(만원)/(전용면적/3.305785)`로 다시 계산합니다.

API CSV는 완료 상태·실제 파일 MD5·분석 입력 건수가 일치하는 `.metadata.json`이 반드시 함께 있어야 합니다. 취소 행이 남아 있거나 수집 메타데이터가 없으면 준비를 중단합니다. 원본 전체 중복 수와 지도에 유지된 중복 수는 구분합니다. 필수 메타데이터·거래 기간·제외 합계·좌표 범위·식별자를 검사한 v2 RDS만 앱이 읽습니다. 검증된 임시 RDS를 같은 디렉터리에서 이름 변경으로 교체해 불완전한 파일이 노출되는 위험을 줄입니다.

격자는 EPSG:5179의 500m 정규격자입니다. 빌드의 주변 범위 검사 후 별도 공간 게이트에서 저장된 격자 폴리곤·검토된 시 경계 포함 여부를 검사합니다. 새 단지가 경계에서 5m 이내이면 원본 경계 검토를 위해 배포를 중단합니다. 표시 경계는 법적 측량 경계가 아니며 출처 MD5는 파일 변경 추적용이고 보안 서명은 아닙니다.

준비 작업은 운영 프로세스 밖에서 수행합니다. 이전 입력 파일·RDS·JSON을 함께 버전 보관하고, 빌드 후 검사에 성공한 묶음만 배포합니다. 출력 파일을 여러 프로세스에서 동시에 덮어쓰지 않습니다. 앱은 시작 시 한 번 스냅샷을 읽으므로 갱신하려면 검증 후 새 버전을 배포해야 합니다.

스냅샷과 로컬 원본은 현재 Git에 등록하지 않았습니다. 새 체크아웃에서 바로 실행하려면 원본 파일을 별도로 전달하거나, 접근을 관리하는 버전형 데이터 저장소/배포 자산 저장소를 정해야 합니다. CI는 합성 자료로 기능을 검사하며 실제 최신 데이터 완전성까지 보증하지 않습니다.

## 검증

`Rscript scripts/check.R`은 서비스·운영 스크립트 구문, 필터 후 ID 보존, 10개 초과 격자, 빈 결과, 동일 아파트 이름 구분, PCA 소표본·상수 변수, Shiny 상태 전환, 잘못된 스냅샷 거부, 좌표 누락·범위 오류 회계를 검사합니다. 로컬 실데이터 스냅샷이 있으면 추가로 무결성을 검증합니다.

`python -m unittest discover -s tests -p test_collector.py`는 실제 키/네트워크 없이 수집기의 취소 처리·페이지 오류·캐시 훼손·부분 결과 거부·이어받기·키 형식을 검사합니다.

브라우저에서는 다음을 확인합니다.

1. 최초 지도/건수/거래 기간이 표시되고 Shiny 연결이 유지됨
2. 격자 1개→면적·건축연도 축소→같은 지역 유지→다중 격자→선택 해제
3. 법정동과 아파트 조합이 빈 결과인 경우 안내, 표 0행, 내보내기 0행
4. 분포·추이·PCA의 표본 부족 안내와 탭 변경 시 오류 없음
5. 표와 CSV의 거래 수·필터·단위가 일치, 한글 표시 정상
6. 모바일 너비에서 필터/격자 해제/표 가로 스크롤 사용 가능
7. 별도 브라우저 세션 간 격자 선택이 공유되지 않음
8. 격자 선택 후 다른 법정동/아파트 선택 시 비호환 격자 정리, Esc 키 해제
9. 동명이아파트를 지번으로 구별하고 동일 좌표의 클러스터를 펼쳐 각각 선택 가능
10. Linux 스테이징에서 한글 차트 축·범례가 정상 렌더링됨 (로컬 Windows 검증과 별개)

## 스테이징 배포

rsconnect 계정은 기존 안전한 설정 경로로 구성하고, 토큰/비밀키를 코드나 Git에 넣지 않습니다. `SHINYAPPS_ACCOUNT`에는 비밀키가 아닌 계정 이름만 설정합니다.

```powershell
$env:SHINYAPPS_ACCOUNT='xoosl0331'
Rscript scripts/deploy.R
```

기본 앱 이름은 `Siheunghouseprice-staging`입니다. `app/` 아래의 명시적인 파일만 전송하므로 원본 연구 파일·`.RData`·`.Renviron`·API 키를 번들에 넣지 않습니다. `renv`로 복원한 라이브러리에서 실행하면 rsconnect가 그 패키지 버전을 배포 의존성으로 기록합니다.

## 운영 교체

데이터 복구·스테이징 검증과 복구본 확보가 끝나고 운영 교체가 결정된 후 실행합니다.

```powershell
Rscript scripts/deploy.R --production
```

대상은 기존 `Siheunghouseprice`, 앱 ID `13687459`입니다. 사용자의 운영 배포 지시에 따라 스테이징 검증 후 교체했습니다. 교체 전 서버에 보관된 원 번들 `9626151`(MD5 `cbdbae0b37cc311a9cc25a6266cbb2d8`)의 복구 가능 여부를 확인하고 `artifacts/deployments/original-production-rollback.json`에 기록했습니다.

```powershell
# 서버 보관 원 번들의 가용성만 검사
Rscript scripts/rollback-shiny.R artifacts/deployments/original-production-rollback.json
# 의도적으로 원 배포로 되돌릴 때만 실행
Rscript scripts/rollback-shiny.R artifacts/deployments/original-production-rollback.json --execute
```

원 번들의 오프라인 아카이브와 누락된 네 공간 RData는 확보하지 못했습니다. 이 원복 경로는 서버의 원 번들 보존에 의존합니다. 새 개선본의 소스·검증된 RDS는 별도로 보존하고, 향후 정적 갱신에서는 검증 자료와 RDS·보고서를 Actions artifact로 90일 보관합니다. `rollback-shiny.R`은 잠긴 rsconnect 환경의 내부 클라이언트를 사용합니다.

## 장애와 복구

- 앱 시작 실패: 배포 로그에서 패키지 복원·스냅샷 없음·스키마 오류 확인. 사용자 화면에는 내부 오류를 그대로 노출하지 않습니다.
- 빈 지도: 표 건수와 좌표/필터 확인. OSM 타일 통신 장애와 데이터 없음은 구분합니다.
- 잘못된 수치/지역: 갱신을 중단하고 마지막 검증 완료된 입력·스냅샷·코드 묶음으로 재배포합니다.
- 메모리/세션 종료: shinyapps.io 로그에서 시작/세션 종료와 플랫폼 오류를 확인하고 동시 세션·메모리 사용을 측정합니다.

Shiny 로그에는 시작 시 스냅샷 기간·건수와 세션 종료를 남깁니다. 정적 갱신의 성공·실패는 GitHub Actions에서 확인합니다. 검증이 실패하면 현재 공개본을 교체하지 않습니다. 별도 24시간 가용성 감시·부하 시험은 구성하지 않았습니다. HTTP 200 검사와 실제 브라우저 동작 검증은 구분합니다.
