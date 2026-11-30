testthat::test_that("corrupt and inconsistent snapshots fail closed", {
  bundle <- fixture_bundle()
  testthat::expect_silent(validate_snapshot(bundle))
  broken <- bundle; broken$schema_version <- 99L
  testthat::expect_error(validate_snapshot(broken), "schema")
  broken <- bundle; broken$transactions$area[1] <- 0
  testthat::expect_error(validate_snapshot(broken), "price")
  broken <- bundle; broken$transactions$py[1] <- Inf
  testthat::expect_error(validate_snapshot(broken), "numeric")
  broken <- bundle; broken$transactions$grid_id[1] <- "unknown"
  testthat::expect_error(validate_snapshot(broken), "grid")
  broken <- bundle; broken$transactions$transaction_id[2] <- 1L
  testthat::expect_error(validate_snapshot(broken), "IDs")
  testthat::expect_error(load_snapshot(tempfile()), "Missing")
  for (field in c("date_min", "generated_at_utc", "quality", "source_hashes", "source_type")) {
    broken <- bundle; broken$metadata[[field]] <- NULL
    testthat::expect_error(validate_snapshot(broken), "metadata|checksum")
  }
  broken <- bundle; broken$metadata$quality$source_rows <- 99L
  testthat::expect_error(validate_snapshot(broken), "accounting")
  broken <- bundle; broken$transactions$lon[1] <- 999
  testthat::expect_error(validate_snapshot(broken), "geographic")
  broken <- bundle; broken$transactions$jibun[1] <- " "
  testthat::expect_error(validate_snapshot(broken), "addresses")
})

testthat::test_that("stable apartment sequence joins survive legacy display-name changes", {
  raw <- data.frame(juso_jibun = c("new-name", "b"), apt_seq = c("41390-1", "41390-2"))
  geo <- data.frame(price_juso.juso_jibun = c("b", "old-name"), apt_seq = c("41390-2", "41390-1"))
  testthat::expect_identical(coordinate_index(raw, geo)$index, c(2L, 1L))
  testthat::expect_identical(coordinate_index(raw, geo)$key, "apt_seq")
  legacy <- geo; legacy$apt_seq <- NULL
  testthat::expect_identical(coordinate_index(raw, legacy)$index, c(NA_integer_, 1L))
  geo$apt_seq[2] <- geo$apt_seq[1]
  testthat::expect_error(coordinate_index(raw, geo), "apt_seq")
  geo$apt_seq[2] <- ""
  testthat::expect_error(coordinate_index(raw, geo), "apt_seq")
})

testthat::test_that("build audits coordinate failures without multiplying or deduplicating trades", {
  temp <- tempfile(); dir.create(temp)
  on.exit(unlink(temp, recursive = TRUE), add = TRUE)
  raw <- data.frame(ymd = rep("2024-01-01", 5), dong_nm = "A", apt_nm = "Apartment",
    jibun = "1", juso_jibun = c("a", "a", "b", "c", "d"), price = c(10000, 10000, 20000, 30000, 40000),
    area = 80, floor = 1, con_year = 2000)
  geo <- data.frame(price_juso.juso_jibun = c("a", "c", "d"),
                    coord_x = c(126.8, 129.3, 126.8), coord_y = c(37.4, 35.6, 37.4))
  raw$area[5] <- -1
  tx <- file.path(temp, "transactions.csv"); gx <- file.path(temp, "geo.csv")
  utils::write.csv(raw, tx, row.names = FALSE, fileEncoding = "UTF-8")
  utils::write.csv(geo, gx, row.names = FALSE, fileEncoding = "UTF-8")
  bundle <- build_snapshot(tx, gx)
  testthat::expect_equal(bundle$transactions$transaction_id, 1:2)
  testthat::expect_equal(bundle$metadata$quality$invalid_rows, 1L)
  testthat::expect_equal(bundle$metadata$quality$missing_coordinates, 1L)
  testthat::expect_equal(bundle$metadata$quality$outside_envelope, 1L)
  testthat::expect_equal(bundle$metadata$quality$duplicate_source_rows_retained, 1L)
  raw <- rbind(raw, raw[4, ])
  utils::write.csv(raw, tx, row.names = FALSE, fileEncoding = "UTF-8")
  bundle <- build_snapshot(tx, gx)
  testthat::expect_equal(bundle$metadata$quality$duplicate_source_rows_raw, 2L)
  testthat::expect_equal(bundle$metadata$quality$duplicate_source_rows_retained, 1L)
  geo <- rbind(geo, geo[1, ])
  utils::write.csv(geo, gx, row.names = FALSE)
  testthat::expect_error(build_snapshot(tx, gx), "one non-missing row")
})

testthat::test_that("API files require complete matching provenance and exclude cancelled trades", {
  temp <- tempfile(); dir.create(temp)
  on.exit(unlink(temp, recursive = TRUE), add = TRUE)
  tx <- file.path(temp, "transactions.csv"); gx <- file.path(temp, "geo.csv")
  raw <- data.frame(ymd = "2024-01-01", dong_nm = "A", apt_nm = "Apartment", jibun = "1",
    juso_jibun = "a", price = 10000, area = 80, floor = 1, con_year = 2000,
    apt_seq = "41390-1", api_cdeal_type = "", api_cdeal_day = "")
  geo <- data.frame(price_juso.juso_jibun = "a", coord_x = 126.8, coord_y = 37.4)
  utils::write.csv(raw, tx, row.names = FALSE, fileEncoding = "UTF-8")
  utils::write.csv(geo, gx, row.names = FALSE, fileEncoding = "UTF-8")
  testthat::expect_error(build_snapshot(tx, gx), "sidecar")
  metadata <- list(status = "complete", api_name = "RTMSDataSvcAptTradeDev", lawd_cd = "41390",
    source_total_rows = 2L, cancelled_rows = 1L, active_rows = 1L,
    transactions_md5 = unname(tools::md5sum(tx)), completed_at_utc = "2026-11-30T00:00:00Z",
    requested_start = "202401", requested_end = "202401", current_month_provisional = FALSE)
  sidecar <- sub("\\.csv$", ".metadata.json", tx)
  jsonlite::write_json(metadata, sidecar, auto_unbox = TRUE)
  bundle <- build_snapshot(tx, gx)
  testthat::expect_identical(bundle$metadata$source_type, "molit_api")
  testthat::expect_equal(bundle$metadata$collection$cancelled_rows, 1L)
  # A geocoded cache joins by apt_seq and is tied to both input checksums.
  geo$price_juso.juso_jibun <- "old-display-name"
  geo$apt_seq <- "41390-1"
  utils::write.csv(geo, gx, row.names = FALSE, fileEncoding = "UTF-8")
  geo_meta <- list(status = "complete", provider = "kakao_local_address", complexes = 1L,
    verified_complexes = 1L, legacy_complexes = 0L, unresolved_complexes = 0L,
    completed_at_utc = "2026-11-30T00:00:00Z", coordinates_md5 = unname(tools::md5sum(gx)),
    source = list(transactions_md5 = unname(tools::md5sum(tx)), policy = "test-exact-address-policy"))
  geo_sidecar <- sub("\\.csv$", ".metadata.json", gx)
  jsonlite::write_json(geo_meta, geo_sidecar, auto_unbox = TRUE)
  recovered <- build_snapshot(tx, gx)
  testthat::expect_equal(nrow(recovered$transactions), 1L)
  testthat::expect_identical(recovered$metadata$coordinate_join_key, "apt_seq")
  testthat::expect_equal(recovered$metadata$geocoding$verified_complexes, 1L)
  broken <- recovered; broken$metadata$geocoding$coordinates_md5 <- paste(rep("b", 32), collapse = "")
  testthat::expect_error(validate_snapshot(broken), "geocoding")
  broken <- recovered; broken$metadata$geocoding$verified_complexes <- 2L
  testthat::expect_error(validate_snapshot(broken), "geocoding")
  geo_meta$source$transactions_md5 <- paste(rep("b", 32), collapse = "")
  jsonlite::write_json(geo_meta, geo_sidecar, auto_unbox = TRUE)
  testthat::expect_error(build_snapshot(tx, gx), "Geocoding provenance")
  unlink(geo_sidecar)
  raw$api_cdeal_type <- "O"
  utils::write.csv(raw, tx, row.names = FALSE, fileEncoding = "UTF-8")
  testthat::expect_error(build_snapshot(tx, gx), "provenance")
  metadata$transactions_md5 <- unname(tools::md5sum(tx))
  jsonlite::write_json(metadata, sidecar, auto_unbox = TRUE)
  testthat::expect_error(build_snapshot(tx, gx), "Cancelled")
})
