testthat::test_that("apartment trends preserve ID grain and independently fit monthly prices", {
  dates <- as.Date(c("2024-01-01", "2024-02-01", "2024-03-01"))
  a <- data.frame(apt_id = "a", date = rep(dates, each = 2),
                  py = rep(1000 + 2 * as.numeric(dates - dates[1]), each = 2) + c(-50, 50))
  b <- data.frame(apt_id = "b", date = dates, py = 2000 - 3 * as.numeric(dates - dates[1]))
  all <- rbind(a, b, data.frame(apt_id = "unselected", date = dates, py = 99999))
  monthly <- apartment_monthly_prices(all, c("a", "b", "a"))
  testthat::expect_equal(nrow(monthly), 6L)
  testthat::expect_equal(monthly$price[monthly$apt_id == "a"], 1000 + 2 * as.numeric(dates - dates[1]))
  testthat::expect_equal(monthly$n[monthly$apt_id == "a"], rep(2L, 3))
  testthat::expect_equal(nrow(apartment_monthly_prices(all, character())), 0L)
  testthat::expect_equal(nrow(apartment_monthly_prices(all, "missing")), 0L)
  colors <- c(a = "#d55e00", b = "#0072b2")
  plot <- apartment_trend_plot(all, all, c("a", "b"), colors)
  testthat::expect_setequal(plot$data$apt_id, c("a", "b"))
  smooth <- which(vapply(plot$layers, function(x) inherits(x$geom, "GeomSmooth"), logical(1)))
  fit <- ggplot2::ggplot_build(plot)$data[[smooth]]
  fit_a <- fit[fit$colour == colors[["a"]], ]
  fit_b <- fit[fit$colour == colors[["b"]], ]
  testthat::expect_equal(fit_a$y, 1000 + 2 * (fit_a$x - as.numeric(dates[1])), tolerance = 1e-8)
  testthat::expect_equal(fit_b$y, 2000 - 3 * (fit_b$x - as.numeric(dates[1])), tolerance = 1e-8)
  sparse <- rbind(a, b[1, ])
  sparse_fit <- ggplot2::ggplot_build(apartment_trend_plot(all, sparse, c("a", "b"), colors))$data[[smooth]]
  testthat::expect_identical(unique(sparse_fit$colour), unname(colors[["a"]]))
})

testthat::test_that("apartment colors survive removal and zero-trade selections remain explicit", {
  shiny::testServer(make_server(fixture_bundle()), {
    session$setInputs(area = c(0, 200), built = c(1900, 2024), dates = c("2024-01-01", "2024-12-31"),
                      dong = "", apt = c("apt1", "apt2", "apt3"), map_mode = "apt", trend_mode = "apartments")
    initial <- apartment_colors()
    testthat::expect_equal(length(unique(initial)), 3L)
    session$setInputs(apt = c("apt2", "apt3"))
    testthat::expect_identical(apartment_colors(), initial[c("apt2", "apt3")])
    session$setInputs(apt = c("apt1", "apt2", "apt3"), built = c(1990, 1991))
    testthat::expect_identical(apartment_colors(), initial)
    testthat::expect_setequal(trend_plot()$data$apt_id, c("apt1", "apt2"))
    legend <- as.character(trend_legend())
    testthat::expect_match(legend, "Apartment3")
    testthat::expect_match(legend, "해당 기간 거래 없음")
    session$setInputs(trend_mode = "scope")
    testthat::expect_true(all(c("시흥시 전체", "선택 지역") %in% trend_plot()$data$scope))
    testthat::expect_null(trend_legend())
  })
})
