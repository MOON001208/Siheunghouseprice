testthat::test_that("monthly regressions fit each scope over observed dates and skip single-month scopes", {
  dates <- as.Date(c("2024-01-01", "2024-02-01", "2024-03-01", "2024-04-01"))
  baseline <- data.frame(date = dates, py = 1000 + 2.5 * as.numeric(dates - dates[1]))
  focus <- baseline
  focus$py <- focus$py + 300
  plot <- monthly_comparison_plot(baseline, focus, focused = TRUE)
  layer <- which(vapply(plot$layers, function(x) inherits(x$geom, "GeomSmooth"), logical(1)))
  fitted <- ggplot2::ggplot_build(plot)$data[[layer]]
  city <- fitted[fitted$colour == comparison_colors[["시흥시 전체"]], ]
  selected <- fitted[fitted$colour == comparison_colors[["선택 지역"]], ]
  testthat::expect_equal(city$y, 1000 + 2.5 * (city$x - as.numeric(dates[1])), tolerance = 1e-8)
  testthat::expect_equal(selected$y, 1300 + 2.5 * (selected$x - as.numeric(dates[1])), tolerance = 1e-8)
  testthat::expect_equal(range(fitted$x), as.numeric(range(dates)))

  sparse <- monthly_comparison_plot(baseline, focus[1, ], focused = TRUE)
  sparse_fit <- ggplot2::ggplot_build(sparse)$data[[layer]]
  testthat::expect_identical(unique(sparse_fit$colour), unname(comparison_colors[["시흥시 전체"]]))
  testthat::expect_equal(sum(sparse$data$scope == "선택 지역"), 1L)

  period <- baseline[baseline$date >= as.Date("2024-02-01"), ]
  filtered <- monthly_comparison_plot(period, focus[2:4, ], focused = TRUE)
  period_fit <- ggplot2::ggplot_build(filtered)$data[[layer]]
  testthat::expect_equal(range(period_fit$x), as.numeric(range(period$date)))
})

testthat::test_that("PCA reports known explained variance and labels for a controlled dataset", {
  d <- fixture_bundle()$transactions[1:4, ]
  d$apt_id <- paste0("apt", 1:4)
  d$apt_nm <- c("Same", "Same", "Third", "Fourth")
  d$jibun <- as.character(1:4)
  d$con_year <- c(1990, 1990, 2010, 2010)
  d$floor <- c(2, 10, 10, 2)
  d$area <- c(50, 100, 50, 100)
  d$py <- c(1000, 2000, 1000, 2000)
  scores <- apartment_pca(d)
  # Four standardized features: two are identical and the other two orthogonal.
  testthat::expect_equal(attr(scores, "explained_variance"), c(0.5, 0.25, 0.25, 0), tolerance = 1e-10)
  testthat::expect_setequal(scores$apt_nm, c("Same (1)", "Same (2)", "Third", "Fourth"))
  testthat::expect_equal(nrow(attr(scores, "loadings")), 4L)
  vectors <- as.matrix(attr(scores, "loadings")[c("PC1", "PC2")])
  testthat::expect_equal(unname(crossprod(vectors)), diag(2), tolerance = 1e-10)
  plot <- apartment_pca_plot(d, focused = TRUE)
  testthat::expect_identical(plot$labels$x, "PC1 (50.0%)")
  testthat::expect_identical(plot$labels$y, "PC2 (25.0%)")
  testthat::expect_true(any(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomLabelRepel"), logical(1))))
  testthat::expect_true(any(vapply(plot$layers, function(layer) inherits(layer$geom, "GeomSegment"), logical(1))))
})

testthat::test_that("PCA score and arrow coordinates reconstruct standardized rank-two features", {
  d <- fixture_bundle()$transactions[1:4, ]
  d$apt_id <- paste0("apt", 1:4)
  d$apt_nm <- paste0("Apartment", 1:4)
  d$con_year <- c(1990, 1990, 2010, 2010)
  d$floor <- c(2, 2, 10, 10)
  d$area <- c(50, 50, 100, 100)
  d$py <- c(1000, 2000, 1000, 2000)
  scores <- apartment_pca(d)
  vectors <- attr(scores, "loadings")
  reconstructed <- as.matrix(scores[c("PC1", "PC2")]) %*% t(as.matrix(vectors[c("PC1", "PC2")]))
  reference <- scale(as.matrix(d[vectors$variable]))
  testthat::expect_equal(dim(reconstructed), dim(reference))
  testthat::expect_equal(as.vector(reconstructed), as.vector(reference), tolerance = 1e-10)
  testthat::expect_equal(sum(attr(scores, "explained_variance")[1:2]), 1, tolerance = 1e-10)
})

testthat::test_that("city comparison retains city data when a neighborhood or apartment is chosen", {
  shiny::testServer(make_server(fixture_bundle()), {
    session$setInputs(area = c(0, 200), built = c(1900, 2024), dates = c("2024-01-01", "2024-12-31"),
                      dong = "", apt = "")
    testthat::expect_false(focused())
    plot <- price_density_plot(baseline(), selected(), focused())
    testthat::expect_identical(unique(plot$data$scope), "시흥시 전체")
    session$setInputs(dong = "B")
    testthat::expect_true(focused())
    testthat::expect_equal(nrow(baseline()), 36L)
    testthat::expect_equal(nrow(selected()), 18L)
    plot <- price_density_plot(baseline(), selected(), focused())
    testthat::expect_equal(sum(plot$data$scope == "시흥시 전체"), 36L)
    testthat::expect_equal(sum(plot$data$scope == "선택 지역"), 18L)
    session$setInputs(apt = "apt12")
    testthat::expect_equal(nrow(baseline()), 36L)
    testthat::expect_equal(nrow(selected()), 3L)
  })
})

testthat::test_that("dense PCA retains all points while bounding labels and supporting literal name search", {
  d <- fixture_bundle()$transactions[rep(1:36, length.out = 60), ]
  d$apt_id <- paste0("apt", 1:60)
  d$apt_nm <- paste0("단지", 1:60)
  d$apt_nm[1] <- "단지[1]"
  scores <- apartment_pca(d)
  testthat::expect_equal(nrow(scores), 60L)
  testthat::expect_equal(nrow(pca_label_rows(scores)), 0L)
  testthat::expect_equal(nrow(pca_label_rows(scores, enlarged = TRUE)), 0L)
  testthat::expect_equal(nrow(pca_label_rows(scores, label_query = "단지")), 12L)
  testthat::expect_equal(nrow(pca_label_rows(scores, enlarged = TRUE, label_query = "단지")), 24L)
  testthat::expect_identical(pca_label_rows(scores, label_query = "단지[1]")$apt_nm, "단지[1]")
  plot <- apartment_pca_plot(d, focused = TRUE)
  testthat::expect_equal(nrow(plot$data), 60L)
  label_layer <- Filter(function(layer) inherits(layer$geom, "GeomLabelRepel"), plot$layers)[[1]]
  testthat::expect_true(all(label_layer$data$kind == "특성"))
  searched <- apartment_pca_plot(d, focused = TRUE, enlarged = TRUE, label_query = "단지60")
  label_layer <- Filter(function(layer) inherits(layer$geom, "GeomLabelRepel"), searched$layers)[[1]]
  testthat::expect_identical(label_layer$data$label[label_layer$data$kind == "아파트"], "단지60")
})

testthat::test_that("new PCA searches replace stale point inspection messages", {
  shiny::testServer(make_server(fixture_bundle()), {
    session$setInputs(area = c(0, 200), built = c(1900, 2024), dates = c("2024-01-01", "2024-12-31"),
                      dong = "B", apt = "", pca_search = "")
    inspected_points$detail <- "아파트: 이전에 고른 단지"
    session$flushReact()
    testthat::expect_match(output$detail_inspect, "이전에 고른 단지", fixed = TRUE)
    session$setInputs(pca_search = "__no_match__")
    testthat::expect_identical(inspected_points$detail, "")
    testthat::expect_match(output$detail_inspect, "일치하는 아파트가 없습니다", fixed = TRUE)
    session$setInputs(pca_search = "Apartment8")
    testthat::expect_match(output$detail_inspect, "이름 검색 1개", fixed = TRUE)
  })
})
