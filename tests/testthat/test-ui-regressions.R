if (!exists("app_ui", mode = "function")) {
  source(file.path(getOption("siheung.root"), "app/R/ui.R"), encoding = "UTF-8")
}

ui_fixture_bundle <- function(source_type = "molit_api", provisional = TRUE) {
  d <- data.frame(
    transaction_id = 1:8,
    apt_id = c(
      "능곡동802우남퍼스트빌", "능곡동802우남퍼스트빌",
      "능곡동493우남퍼스트빌", "능곡동493우남퍼스트빌",
      "장곡동828진말대우아파트", "장곡동828진말우성아파트",
      "정왕동1886-3서해1", "정왕동1886-3서해1"
    ),
    apt_seq = c("s1", "s1", "s2", "s2", "s3", "s4", "s5", "s5"),
    jibun = c("802", "802", "493", "493", "828", "828", "1886-3", "1886-3"),
    grid_id = c("g_ng1", "g_ng1", "g_ng2", "g_ng2", "g_jg1", "g_jg1", "g_jw1", "g_jw1"),
    date = as.Date(c(
      "2024-01-10", "2024-03-15",
      "2024-01-12", "2024-02-18",
      "2024-02-20", "2024-02-21",
      "2024-01-05", "2024-03-20"
    )),
    dong_nm = c("능곡동", "능곡동", "능곡동", "능곡동", "장곡동", "장곡동", "정왕동", "정왕동"),
    apt_nm = c(
      "구우남퍼스트빌", "우남퍼스트빌",
      "우남퍼스트빌", "우남퍼스트빌",
      "진말대우아파트", "진말우성아파트",
      "서해1", "서해1"
    ),
    price = c(48000, 50000, 38000, 39000, 25000, 26000, 21000, 22000),
    area = c(135.0, 135.0, 84.9, 84.9, 59.9, 59.9, 59.5, 59.5),
    floor = c(5, 8, 4, 10, 3, 7, 2, 6),
    con_year = c(2008, 2008, 2011, 2011, 1999, 1999, 1996, 1996),
    lon = c(126.8152, 126.8152, 126.8133, 126.8133, 126.7866, 126.7866, 126.7350, 126.7350),
    lat = c(37.3637, 37.3637, 37.3747, 37.3747, 37.38036, 37.38036, 37.3450, 37.3450),
    stringsAsFactors = FALSE
  )
  d$py <- d$price / (d$area / sqm_per_pyeong)
  poly <- matrix(c(126.78, 37.36, 126.79, 37.36, 126.79, 37.37, 126.78, 37.37, 126.78, 37.36), ncol = 2, byrow = TRUE)
  grids <- list(g_ng1 = poly, g_ng2 = poly, g_jg1 = poly, g_jw1 = poly)
  tx_md5 <- "11111111111111111111111111111111"
  geo_md5 <- "22222222222222222222222222222222"
  metadata <- list(
    generated_at_utc = "2026-11-30T09:00:00Z",
    date_min = "2024-01-05",
    date_max = "2024-03-20",
    source_type = source_type,
    source_hashes = list(transactions = tx_md5, coordinates = geo_md5),
    quality = list(
      source_rows = 12L,
      invalid_rows = 1L,
      missing_coordinates = 2L,
      outside_envelope = 1L,
      included_rows = 8L,
      apartments = 5L,
      duplicate_source_rows_raw = 3L,
      duplicate_source_rows_retained = 1L
    )
  )
  if (identical(source_type, "molit_api")) {
    metadata$collection <- list(
      status = "complete",
      source_total_rows = 15L,
      cancelled_rows = 3L,
      active_rows = 12L,
      requested_start = "202401",
      requested_end = "202403",
      completed_at_utc = "2026-11-30T08:55:00Z",
      transactions_md5 = tx_md5,
      current_month_provisional = provisional,
      api_name = "국토교통부 아파트 매매 실거래 상세 자료"
    )
  }
  list(schema_version = 2L, transactions = d, grids = grids, metadata = metadata)
}

testthat::test_that("jibun and latest apartment labels distinguish same-name complexes across UI, map, and table", {
  bundle <- ui_fixture_bundle()
  d <- bundle$transactions

  choices <- apartment_choices(d)
  testthat::expect_identical(unname(choices[1]), "")
  testthat::expect_false(anyDuplicated(names(choices)) > 0L)
  testthat::expect_true("능곡동 우남퍼스트빌 (802)" %in% names(choices))
  testthat::expect_true("능곡동 우남퍼스트빌 (493)" %in% names(choices))
  # Uses latest apartment name ("우남퍼스트빌") rather than older ("구우남퍼스트빌")
  testthat::expect_false(any(grepl("구우남퍼스트빌", names(choices), fixed = TRUE)))

  # Same-coordinate apartments preserve exact coordinates and both appear in latest_apartments
  apts <- latest_apartments(d)
  same_xy <- apts[apts$dong_nm == "장곡동", ]
  testthat::expect_equal(nrow(same_xy), 2L)
  testthat::expect_equal(same_xy$lon, c(126.7866, 126.7866))
  testthat::expect_equal(same_xy$lat, c(37.38036, 37.38036))

  # Table/CSV includes 지번 column and preserves exact order
  tbl <- format_table_data(d)
  testthat::expect_true("지번" %in% names(tbl))
  testthat::expect_equal(nrow(tbl), nrow(d))
  testthat::expect_true(all(c("802", "493", "828", "1886-3") %in% tbl[["지번"]]))

  # Legacy v1 fallback without jibun column extracts jibun from apt_id
  d_v1 <- d
  d_v1$jibun <- NULL
  testthat::expect_equal(resolve_jibun(d_v1)[1:4], c("802", "802", "493", "493"))
})

testthat::test_that("sidebar dong and apt changes clear incompatible grids while preserving empty-state combinations", {
  bundle <- ui_fixture_bundle()
  shiny::testServer(make_server(bundle), {
    session$setInputs(
      area = c(50, 150), built = c(1990, 2024),
      dates = c("2024-01-01", "2024-12-31"),
      dong = "", apt = "", map_mode = "grid"
    )
    # Select two grids in two different dongs (능곡동 + 정왕동)
    session$setInputs(map_shape_click = list(id = "g_ng1", nonce = 1))
    session$setInputs(map_shape_click = list(id = "g_jw1", nonce = 2))
    testthat::expect_equal(selected_grids(), c("g_ng1", "g_jw1"))
    testthat::expect_equal(nrow(selected()), 4L)

    # Selecting 정왕동 keeps compatible g_jw1 and drops incompatible g_ng1
    session$setInputs(dong = "정왕동")
    testthat::expect_equal(selected_grids(), "g_jw1")
    testthat::expect_equal(nrow(selected()), 2L)

    # Switching dong to 장곡동 drops incompatible g_jw1 so 장곡동 rows are shown
    session$setInputs(dong = "장곡동")
    testthat::expect_equal(selected_grids(), character())
    testthat::expect_equal(nrow(selected()), 2L)

    # Select a grid in 장곡동, then pick an apartment in 능곡동 from sidebar -> clears grids
    session$setInputs(dong = "")
    session$setInputs(map_shape_click = list(id = "g_jg1", nonce = 3))
    testthat::expect_equal(selected_grids(), "g_jg1")
    session$setInputs(apt = "능곡동493우남퍼스트빌")
    testthat::expect_equal(selected_grids(), character())
    testthat::expect_equal(nrow(selected()), 2L)
    testthat::expect_true(all(selected()$apt_id == "능곡동493우남퍼스트빌"))

    # Mismatched dong + apt still produces clean 0-row empty state
    session$setInputs(dong = "정왕동")
    testthat::expect_equal(nrow(selected()), 0L)
    testthat::expect_match(output$summary, "조건에 해당하는 거래가 없습니다")

    # Same-coordinate markers in apt mode can each be selected individually
    session$setInputs(map_mode = "apt", apt = "", dong = "")
    testthat::expect_match(output$map_hint, "숫자 원은 여러 단지의 묶음")
    session$setInputs(map_marker_click = list(id = "장곡동828진말우성아파트", nonce = 1))
    testthat::expect_equal(selected_grids(), character())
    session$setInputs(dong = "", apt = "장곡동828진말우성아파트")
    testthat::expect_identical(selected()$apt_id, "장곡동828진말우성아파트")
    testthat::expect_match(output$summary, "장곡동 진말우성아파트 (828)", fixed = TRUE)
    testthat::expect_match(output$map_hint, "여러 아파트")
  })
})

testthat::test_that("UTF-8 BOM CSV writer matches table_data for populated and empty selections", {
  bundle <- ui_fixture_bundle()
  tbl <- format_table_data(bundle$transactions)
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)

  write_utf8_bom_csv(tbl, path)
  raw_bytes <- readBin(path, what = "raw", n = file.info(path)$size)
  testthat::expect_equal(raw_bytes[1:3], as.raw(c(0xef, 0xbb, 0xbf)))
  lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
  testthat::expect_equal(length(lines), nrow(tbl) + 1L)
  testthat::expect_match(lines[1], "지번")

  empty_path <- tempfile(fileext = ".csv")
  on.exit(unlink(empty_path), add = TRUE)
  write_utf8_bom_csv(tbl[FALSE, , drop = FALSE], empty_path)
  empty_bytes <- readBin(empty_path, what = "raw", n = file.info(empty_path)$size)
  testthat::expect_equal(empty_bytes[1:3], as.raw(c(0xef, 0xbb, 0xbf)))
  empty_lines <- readLines(empty_path, encoding = "UTF-8", warn = FALSE)
  testthat::expect_equal(length(empty_lines), 1L)
})

testthat::test_that("UI markup and provenance notices accurately distinguish molit_api and legacy_csv sources", {
  api_bundle <- ui_fixture_bundle("molit_api", provisional = TRUE)
  testthat::expect_silent(validate_snapshot(api_bundle))
  api_html <- htmltools::renderTags(app_ui(api_bundle))$html
  testthat::expect_match(api_html, "aria-keyshortcuts=\"Escape\"", fixed = TRUE)
  testthat::expect_match(api_html, "data-date-language=\"ko\"", fixed = TRUE)
  testthat::expect_match(api_html, ">~<", fixed = TRUE)
  testthat::expect_match(api_html, "2024-01 ~ 2024-03", fixed = TRUE)
  testthat::expect_match(api_html, "2026-11-30T08:55:00Z", fixed = TRUE)
  testthat::expect_match(api_html, "취소·해제 3건", fixed = TRUE)
  testthat::expect_match(api_html, "좌표 누락 2건", fixed = TRUE)
  testthat::expect_match(api_html, "잠정 집계", fixed = TRUE)

  api_meta <- format_metadata_text(api_bundle)
  testthat::expect_match(api_meta, "수집 시점 기준 취소·해제 제외: 3건", fixed = TRUE)
  testthat::expect_match(api_meta, "분석 입력 내 완전히 동일한 행: 3건", fixed = TRUE)
  testthat::expect_match(api_meta, "최종 표시에 유지된 완전히 동일한 행: 1건", fixed = TRUE)
  testthat::expect_match(api_meta, "수집 이후 발생하는 추가 취소·정정", fixed = TRUE)

  legacy_bundle <- ui_fixture_bundle("legacy_csv")
  testthat::expect_silent(validate_snapshot(legacy_bundle))
  legacy_html <- htmltools::renderTags(app_ui(legacy_bundle))$html
  testthat::expect_match(legacy_html, "계약 취소·정정 여부가 확인되지 않았습니다", fixed = TRUE)
  legacy_meta <- format_metadata_text(legacy_bundle)
  testthat::expect_match(legacy_meta, "계약 취소/정정 여부가 확인되지 않은 과거 파일", fixed = TRUE)

  lang <- dt_korean_language()
  testthat::expect_identical(lang$search, "표 내 검색:")
  testthat::expect_identical(lang$paginate[["next"]], "다음")
})
