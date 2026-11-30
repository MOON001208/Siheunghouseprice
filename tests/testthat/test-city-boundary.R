testthat::test_that("city boundary is a valid reproducible WGS84 city polygon", {
  path <- file.path(getOption("siheung.root"), "app/data/siheung-boundary.geojson")
  city <- load_city_boundary(path)
  testthat::expect_identical(city$metadata$SIG_CD, "41390")
  testthat::expect_identical(city$metadata$reference_date, "2026-10-01")
  testthat::expect_identical(city$metadata$source_commit, "078ef4ac13b8bfeb215d2eabace49f4fdea71d5e")
  shape <- sf::st_read(path, quiet = TRUE)
  testthat::expect_true(all(sf::st_is_valid(shape)))
  testthat::expect_identical(sf::st_crs(shape)$epsg, 4326L)
  testthat::expect_equal(as.numeric(sf::st_bbox(shape)), city$bbox)
  testthat::expect_true(city$bbox[1] < 126.7 && city$bbox[3] > 126.85)
  testthat::expect_true(city$bbox[2] < 37.32 && city$bbox[4] > 37.45)
})

testthat::test_that("boundary loader refuses another city, projected coordinates and open rings", {
  source <- file.path(getOption("siheung.root"), "app/data/siheung-boundary.geojson")
  original <- jsonlite::fromJSON(source, simplifyVector = FALSE)
  path <- tempfile(fileext = ".geojson")
  on.exit(unlink(path), add = TRUE)
  bad <- original
  bad$features[[1]]$properties$SIG_CD <- "11110"
  jsonlite::write_json(bad, path, auto_unbox = TRUE)
  testthat::expect_error(load_city_boundary(path), "identity")
  ring <- list(c(126.7, 37.3), c(126.8, 37.3), c(126.8, 37.4), c(126.7, 37.3))
  bad <- original
  bad$features[[1]]$geometry <- list(type = "Polygon", coordinates = list(ring))
  bad$features[[1]]$geometry$coordinates[[1]][[2]] <- c(950000, 1900000)
  jsonlite::write_json(bad, path, auto_unbox = TRUE)
  testthat::expect_error(load_city_boundary(path), "WGS84")
  bad$features[[1]]$geometry$coordinates <- list(ring[-length(ring)])
  jsonlite::write_json(bad, path, auto_unbox = TRUE)
  testthat::expect_error(load_city_boundary(path), "rings")
})
