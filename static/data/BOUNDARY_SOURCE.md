# 시흥시 표시 경계

- 원자료: 통계청 통계지리정보서비스(SGIS), 공공누리 제1유형(출처표시)
- 가공 자료: [vuski/admdongkor](https://github.com/vuski/admdongkor), 2026-10-01 판본
- 고정 커밋: `078ef4ac13b8bfeb215d2eabace49f4fdea71d5e`
- 추가 가공: 시군구 코드 41390의 20개 행정동을 EPSG:5179에서 합치고, 위상 보존 5m 단순화 후 WGS84로 변환
- 가공물 라이선스: [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/), [상위 데이터 라이선스](https://github.com/vuski/admdongkor/blob/078ef4ac13b8bfeb215d2eabace49f4fdea71d5e/LICENSE-DATA)
- 생성 명령: `Rscript scripts/build-boundary.R`

본 데이터는 통계청 통계지리정보서비스(SGIS, https://sgis.kostat.go.kr)에서 공공누리 제1유형으로 개방한 행정동 경계를 가공한 것이며(가공: vuski/admdongkor, https://github.com/vuski/admdongkor), CC BY 4.0으로 배포됩니다.

앱에서는 지역 식별용 테두리로 사용합니다. 정부가 직접 배포한 2026년 법정 시계나 측량 성과로 간주하지 않으며 거래 포함/제외 기준을 이 경계로 자동 변경하지 않습니다. 원본 URL·체크섬·단순화 방식은 GeoJSON 속성에도 보존합니다. 앱 실행 중 외부 다운로드나 경계 계산은 하지 않습니다.
