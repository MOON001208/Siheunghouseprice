# 좌표 복구와 신축 반영 (2026-11-30)

## 확인한 문제와 복구 범위

Antigravity의 [원본 공간·신축 QA](SPATIAL_COVERAGE_QA.md)는 취소 제외 API 85,662건, 330개 단지 중 기존 좌표 캐시 때문에 103개·20,901건이 빠지는 것을 확인했습니다. 배곧동 17개가 전부 누락됐고, 8개는 시흥시를 생략한 과거 주소 검색으로 성남·울산에 좌표가 잡혀 있었습니다.

기존 `아파트위도경도할당.csv`는 보존했습니다. 신규 주소는 모두 `경기도 시흥시`를 붙여 카카오 Local 주소 API로 확인하고, 법정동·법정코드 `41390`·지번·원본 XML의 도로명/건물번호를 대조했습니다. 92개를 자동 확인했습니다. 나머지에서 6개는 시흥시 공동주택 명부(`sih_info.csv`, 2024-09-19)와 도로명/필지의 관계를 개별 검토했고, 1개 과거 단지는 원래 지번이 남아 있는 것을 확인했습니다. [개별 검토·증거](COORDINATE_RECOVERY_QA.md).

| 항목 | 기존 | 복구본 |
|---|---:|---:|
| 지도 거래 | 64,761 | 85,544 |
| 지도 단지 | 227 | 326 |
| 500m 격자 | 95 | 123 |
| 거래가 있는 배곧동 단지 | 0/17 | 17/17 |
| 거래가 있는 2020년 이후 준공 단지 | 23/32 | 32/32 |
| 미해결 | 103개 / 20,901건 | 4개 / 118건 |

시화MTV푸르지오디오션(2026), 신천역에피트아파트(2025)도 복구했습니다. 원본 API에 매매 기록이 없는 신축은 이 매매 자료에 추가하지 않았습니다. 전체 공동주택 명부와 매매 이력은 별도 자료입니다.

## 남은 4개

진양3차(대야동 303-3, 45건), 소래산(대야동 306-11, 13건), 연진(대야동 307-3, 41건), 명성1(신천동 69-2, 19건)은 철거·재건축으로 옛 주소·필지가 사라졌습니다. 잘못 검색된 계수동이나 후속 신축 단지의 좌표를 붙이지 않았습니다. 정확한 복구에는 철거 전 폐쇄지적도·지적 연혁 등 과거 위치 자료가 필요합니다. 기존 `지오코딩완성.rdata`도 확인했으나 239개 기존 좌표만 있고 이 네 단지 좌표는 없었습니다.

영남1(대야동 274-3, 398건)은 원래 지번이 남아 있어 과거 지번 위치로 복구했고 마커에도 그렇게 표시합니다. 이 좌표는 현재 신축의 건물 위치를 뜻하지 않습니다.

## 재현·갱신 절차

1. `.Renviron`의 `KAKAO_REST_API_KEY`에 REST API 키를 설정합니다. 키는 요청 헤더에만 보내고, 로그·응답 캐시·메타데이터·Git에 저장하지 않습니다.
2. 먼저 계획만 만듭니다. 기본 실행은 네트워크를 호출하지 않습니다.

```powershell
python scripts/geocode-addresses.py --run-dir data/geocoding/refresh-20261130
python scripts/geocode-addresses.py --run-dir data/geocoding/refresh-20261130 --execute
```

재실행은 입력·정책·기존 응답 체크섬이 같은 경우에만 재사용합니다. 새 MOLIT 수집 실행에는 새 지오코딩 폴더를 사용합니다. 주소 불일치는 자동 완화하지 않으며, 별도 검토를 마친 응답에만 명시적 예외 파일을 적용합니다.

```powershell
python scripts/geocode-addresses.py --run-dir data/geocoding/refresh-20261130 --execute --review-file data/geocoding/refresh-20261130/review-overrides.json
Rscript scripts/build-data.R data/api/refresh-20261130/transactions.csv data/geocoding/refresh-20261130/coordinates.csv artifacts/coordinate-recovery/candidate.rds
Rscript scripts/check-spatial.R
Rscript scripts/check.R
```

기본 연결 키는 국토부 `apt_seq`입니다. 과거 파일에는 기존 주소/단지명 키로 대체 연결합니다. 좌표·거래 파일 해시가 맞는 완료 메타데이터만 허용합니다. 수집 원본, 103개 주소 응답, 일치 기준, 개별 검토, 좌표의 출처를 보존합니다. `coordinates.csv`는 해당 API 실행의 330개 ID를 가지며 미해결 4개는 빈 좌표로 유지합니다.

검증된 복구본을 로컬 앱으로 반영합니다. 운영 사이트에 배포하는 명령은 아닙니다.

```powershell
Rscript scripts/publish-geocoding.R data/geocoding/refresh-20261130 artifacts/coordinate-recovery/candidate.rds artifacts/coordinate-recovery/geometry-validation.json
Rscript scripts/check.R
Rscript scripts/run.R
```

발행 스크립트는 기존 RDS·JSON·좌표 포인터를 `artifacts/backups/`에 보관하고, RDS와 좌표·원본·경계 검증 해시를 확인한 뒤 임시 파일을 원자적으로 바꿉니다. `data/geocoding/current.json`을 갱신하므로 이후 기본 `build-data.R`도 복구 좌표를 사용합니다. 원본 API CSV/XML과 기존 좌표 파일은 변경하지 않습니다.

## 검증

326개 단지 모두 실제 저장된 격자 폴리곤과 원본/5m 단순화 시흥시 경계 안에 있었습니다. 기존 227개 좌표와 64,761건을 그대로 유지하고 99개 단지·20,783건을 추가했습니다. 거래 중복 204건은 원본대로 보존했습니다. R 자동 검사 202항목과 Python 수집·주소검증 13개 검사를 통과했습니다.

Antigravity의 [최종 복구본 독립 QA §6](COORDINATE_RECOVERY_QA.md#6-final-326-complex-candidate--ego-browser-promotion-gate--pass)도 통과했습니다. 최종 RDS(MD5 `8194d3e0fe255a05c7f7c6eeb0af3dfe`)의 326개 전체 격자·시 경계·좌표 출처를 대조하고, ego-lite 실제 포인터로 배곧동 17개 선택, 2025·2026년 신축 위치, 신축·기존 단지의 개별 가격 추이·회귀선·PCA, 영남1 과거 지번 안내를 검증했습니다. 마커 선택이 격자로 전달되는 현상은 없었습니다. 이후 사용자의 배포 지시에 따라 원래 공개 Shiny 주소와 정적 사이트에 반영했습니다. [배포·정기 갱신 안내](../STATIC_APP.md).
