testthat::test_that("filtering preserves transaction identity and supports every selected grid", {
  d <- fixture_bundle()$transactions
  all_dates <- range(d$date)
  result <- filter_transactions(d, c(75, 85), c(1900, 2024), all_dates, grid_ids = "g9")
  testthat::expect_identical(result$transaction_id, 26L)
  result <- filter_transactions(d, c(75, 85), c(1900, 2024), all_dates, grid_ids = paste0("g", 1:12))
  testthat::expect_equal(nrow(result), 12L)
  testthat::expect_true(35L %in% result$transaction_id)
  testthat::expect_equal(nrow(filter_transactions(d, c(200, 210), c(1900, 2024), all_dates)), 0L)
  testthat::expect_equal(nrow(filter_transactions(d, c(100, 50), c(1900, 2024), all_dates)), 0L)
  testthat::expect_equal(nrow(filter_transactions(d, c(0, 200), c(1900, 2024), all_dates, apt_id = "missing")), 0L)
  testthat::expect_equal(nrow(filter_transactions(d, c(0, 200), c(1900, 2024), all_dates, dong = "B", apt_id = "apt1")), 0L)
  multiple <- filter_transactions(d, c(0, 200), c(1900, 2024), all_dates,
                                  apt_id = c("apt1", "apt3", "apt1", NA, ""))
  testthat::expect_identical(multiple$transaction_id, c(1:3, 7:9))
  testthat::expect_equal(nrow(filter_transactions(d, c(0, 200), c(1900, 2024), all_dates,
                                                 apt_id = c("", NA))), 36L)
})

testthat::test_that("apartment clicks accumulate, toggle, retain candidates and drive PCA", {
  shiny::testServer(make_server(fixture_bundle()), {
    session$setInputs(area = c(0, 200), built = c(1900, 2024),
      dates = c("2024-01-01", "2024-12-31"), dong = "", apt = character(), map_mode = "apt")
    session$setInputs(map_marker_click = list(id = "apt1", nonce = 1))
    testthat::expect_identical(selected_apartments(), "apt1")
    testthat::expect_equal(nrow(candidates()), 36L)
    testthat::expect_equal(nrow(selected()), 3L)
    testthat::expect_null(pca_scores())
    session$setInputs(map_marker_click = list(id = "apt2", nonce = 2))
    session$setInputs(map_marker_click = list(id = "apt3", nonce = 3))
    testthat::expect_identical(selected_apartments(), c("apt1", "apt2", "apt3"))
    testthat::expect_equal(nrow(selected()), 9L)
    testthat::expect_equal(nrow(candidates()), 36L)
    testthat::expect_equal(nrow(baseline()), 36L)
    testthat::expect_setequal(pca_scores()$apt_id, c("apt1", "apt2", "apt3"))
    testthat::expect_match(output$summary, "아파트 3개 선택")
    session$setInputs(map_marker_click = list(id = "apt2", nonce = 4))
    testthat::expect_identical(selected_apartments(), c("apt1", "apt3"))
    testthat::expect_null(pca_scores())
    session$setInputs(map_marker_click = list(id = "forged", nonce = 5))
    testthat::expect_identical(selected_apartments(), c("apt1", "apt3"))

    # Sidebar echoes and chip removals use the same selection, including NULL on empty.
    session$setInputs(apt = c("apt1", "apt2", "apt3"))
    session$setInputs(built = c(1990, 1991))
    testthat::expect_equal(length(selected_apartments()), 3L)
    testthat::expect_equal(length(unique(selected()$apt_id)), 2L)
    testthat::expect_null(pca_scores())
    session$setInputs(built = c(1900, 2024))
    testthat::expect_equal(nrow(pca_scores()), 3L)
    session$setInputs(apt = NULL)
    testthat::expect_length(selected_apartments(), 0L)
    testthat::expect_equal(nrow(selected()), 36L)
    session$setInputs(apt = c("apt1", "apt2", "apt3"))
    session$setInputs(clear_apt = 1)
    testthat::expect_length(selected_apartments(), 0L)

    # Choosing a region must not remain trapped inside an old apartment filter.
    session$setInputs(apt = c("apt1", "apt2"), map_mode = "grid")
    session$setInputs(map_shape_click = list(id = "g9", nonce = 6))
    testthat::expect_length(selected_apartments(), 0L)
    testthat::expect_identical(selected()$transaction_id, 25:27)
  })
})

testthat::test_that("monthly summaries and PCA handle sparse and constant data", {
  d <- fixture_bundle()$transactions
  testthat::expect_equal(nrow(monthly_prices(d[FALSE, ])), 0L)
  testthat::expect_equal(monthly_prices(d)$n, rep(12L, 3))
  testthat::expect_equal(monthly_prices(d)$price[1], mean(d$py[d$date == as.Date("2024-01-05")]))
  testthat::expect_null(apartment_pca(d[1:3, ]))
  constant <- d
  constant[c("con_year", "floor", "py", "area")] <- 1
  testthat::expect_null(apartment_pca(constant))
  d$apt_nm <- "Same name"
  testthat::expect_equal(nrow(apartment_pca(d)), 12L)
})

testthat::test_that("Shiny selection stays in the correct area after input changes", {
  shiny::testServer(make_server(fixture_bundle()), {
    session$setInputs(area = c(0, 200), built = c(1900, 2024),
                      dates = c("2024-01-01", "2024-12-31"), dong = "", apt = "")
    testthat::expect_equal(nrow(selected()), 36L)
    session$setInputs(map_shape_click = list(id = "g9", nonce = 1))
    testthat::expect_equal(selected()$transaction_id, 25:27)
    session$setInputs(area = c(75, 85))
    testthat::expect_identical(selected()$transaction_id, 26L)
    session$setInputs(map_shape_click = list(id = "forged", nonce = 2))
    testthat::expect_identical(selected()$transaction_id, 26L)
    session$setInputs(map_shape_click = list(id = "g9", nonce = 3))
    testthat::expect_equal(nrow(selected()), 12L)
    session$setInputs(area = c(200, 210))
    testthat::expect_equal(nrow(selected()), 0L)
    testthat::expect_match(output$summary, "0|조건")
  })
})
