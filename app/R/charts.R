comparison_colors <- c("시흥시 전체" = "#3573ad", "선택 지역" = "#cf593f")

comparison_theme <- function() {
  ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#e9edf1", linewidth = 0.35),
      axis.title = ggplot2::element_text(size = 10, colour = "#52606b"),
      axis.text = ggplot2::element_text(colour = "#52606b"),
      legend.position = "bottom", legend.title = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(size = 10),
      plot.margin = ggplot2::margin(12, 14, 6, 6)
    )
}

price_density_plot <- function(baseline, focus, focused) {
  shiny::validate(shiny::need(nrow(baseline) >= 2L && length(unique(baseline$py)) >= 2L,
                             "가격 분포를 보려면 서로 다른 가격의 거래가 2건 이상 필요합니다."))
  series <- data.frame(py = baseline$py, scope = "시흥시 전체")
  if (focused) {
    shiny::validate(shiny::need(nrow(focus) >= 2L && length(unique(focus$py)) >= 2L,
                               "선택 지역의 가격 분포를 보려면 거래가 2건 이상 필요합니다."))
    series <- rbind(series, data.frame(py = focus$py, scope = "선택 지역"))
  }
  means <- stats::aggregate(py ~ scope, series, mean)
  plot <- ggplot2::ggplot(series, ggplot2::aes(x = py, colour = scope, fill = scope)) +
    ggplot2::geom_density(linewidth = 0.85, alpha = 0.07) +
    ggplot2::geom_vline(data = means, ggplot2::aes(xintercept = py, colour = scope),
                       linetype = "dashed", linewidth = 0.6, show.legend = FALSE) +
    ggplot2::scale_colour_manual(values = comparison_colors) +
    ggplot2::scale_fill_manual(values = comparison_colors) +
    ggplot2::labs(x = "평당가격 (만원/평)", y = "분포 밀도") + comparison_theme() +
    ggplot2::theme(legend.position = "none") +
    ggplot2::annotate("text", x = Inf, y = Inf, hjust = 1, vjust = 1.5,
      label = paste0("전체 평균 ", format(round(mean(baseline$py)), big.mark = ","), "만원"),
      colour = comparison_colors[["시흥시 전체"]], size = 3.2)
  if (focused) plot <- plot + ggplot2::annotate("text", x = Inf, y = Inf, hjust = 1, vjust = 3.3,
      label = paste0("선택 평균 ", format(round(mean(focus$py)), big.mark = ","), "만원"),
      colour = comparison_colors[["선택 지역"]], size = 3.2)
  plot
}

monthly_comparison_plot <- function(baseline, focus, focused) {
  all <- monthly_prices(baseline)
  shiny::validate(shiny::need(nrow(all) >= 2L, "가격 흐름을 보려면 2개월 이상의 거래가 필요합니다."))
  all$scope <- "시흥시 전체"
  if (focused) {
    selected <- monthly_prices(focus)
    shiny::validate(shiny::need(nrow(selected) >= 1L, "선택 지역에 해당하는 거래가 없습니다."))
    selected$scope <- "선택 지역"
    all <- rbind(all, selected)
  }
  regression <- all[unname(table(all$scope)[all$scope]) >= 2L, , drop = FALSE]
  ggplot2::ggplot(all, ggplot2::aes(x = month, y = price, colour = scope)) +
    ggplot2::geom_line(linewidth = 0.5, alpha = 0.65, na.rm = TRUE) +
    ggplot2::geom_point(size = 0.8, alpha = 0.6) +
    ggplot2::geom_smooth(data = regression, method = "lm", formula = y ~ x,
                         se = FALSE, linetype = "dashed", linewidth = 1) +
    ggplot2::scale_colour_manual(values = comparison_colors) +
    ggplot2::scale_x_date(date_labels = "%y.%m", breaks = scales::breaks_pretty(n = 4)) +
    ggplot2::labs(x = "거래 월", y = "평당가격 (만원/평)") + comparison_theme() +
    ggplot2::theme(legend.position = "none")
}

apartment_series_color <- function(index) {
  palette <- c("#d55e00", "#0072b2", "#009e73", "#7b45a0", "#b85f90", "#8b6508", "#148b9b", "#555555")
  vapply(index, function(i) if (i <= length(palette)) palette[i] else
    grDevices::hcl(h = (i * 137.508) %% 360, c = 65, l = 48), character(1))
}

apartment_monthly_prices <- function(data, ids) {
  ids <- clean_apartment_ids(ids)
  result <- lapply(ids, function(id) {
    monthly <- monthly_prices(data[data$apt_id == id, , drop = FALSE])
    monthly$apt_id <- rep(id, nrow(monthly))
    monthly
  })
  if (!length(result)) return(data.frame(month = as.Date(character()), price = numeric(), n = integer(), apt_id = character()))
  do.call(rbind, result)
}

apartment_trend_plot <- function(baseline, focus, ids, colors) {
  shiny::validate(shiny::need(length(ids) > 0L, "지도에서 아파트를 고르면\n단지별 가격 추이를 비교할 수 있습니다."))
  series <- apartment_monthly_prices(focus, ids)
  shiny::validate(shiny::need(nrow(series) > 0L, "선택한 아파트에 조건과 일치하는 거래가 없습니다."))
  city <- monthly_prices(baseline)
  regression <- series[unname(table(series$apt_id)[series$apt_id]) >= 2L, , drop = FALSE]
  ggplot2::ggplot(series, ggplot2::aes(x = month, y = price, colour = apt_id, group = apt_id)) +
    ggplot2::geom_line(data = city, ggplot2::aes(x = month, y = price), inherit.aes = FALSE,
                       colour = "#a9b0b6", linewidth = 0.7) +
    ggplot2::geom_line(linewidth = 0.6, alpha = 0.8) +
    ggplot2::geom_point(size = 1.1, alpha = 0.8) +
    ggplot2::geom_smooth(data = regression, method = "lm", formula = y ~ x,
                         se = FALSE, linetype = "dashed", linewidth = 0.8) +
    ggplot2::scale_colour_manual(values = colors, limits = ids, drop = FALSE) +
    ggplot2::scale_x_date(date_labels = "%y.%m", breaks = scales::breaks_pretty(n = 4)) +
    ggplot2::labs(x = "거래 월", y = "평당가격 (만원/평)") + comparison_theme() +
    ggplot2::theme(legend.position = "none")
}

pca_label_rows <- function(scores, enlarged = FALSE, label_query = "") {
  limit <- if (enlarged) 24L else 12L
  if (length(label_query) != 1L || is.na(label_query)) label_query <- ""
  query <- trimws(label_query)
  if (nzchar(query)) {
    matches <- grepl(tolower(query), tolower(paste(scores$apt_nm, scores$apt_id)), fixed = TRUE)
    return(utils::head(scores[matches, , drop = FALSE], limit))
  }
  if (nrow(scores) > limit) return(scores[FALSE, , drop = FALSE])
  scores
}

apartment_pca_plot <- function(data, focused, enlarged = FALSE, label_query = "") {
  if (length(label_query) != 1L || is.na(label_query)) label_query <- ""
  shiny::validate(shiny::need(focused, "지도에서 관심 지역을 선택하면\n아파트별 특성을 이름과 함께 비교할 수 있습니다."))
  scores <- apartment_pca(data)
  shiny::validate(shiny::need(!is.null(scores), "아파트 점이나 주변 격자를 골라\n특성 차이가 있는 단지 3개 이상을 선택해 주세요."))
  variance <- attr(scores, "explained_variance")
  vectors <- attr(scores, "loadings")
  variable_labels <- c(con_year = "건축연도", floor = "평균 층수", py = "평당가격", area = "전용면적")
  vectors$label <- unname(variable_labels[vectors$variable])
  score_span <- vapply(scores[c("PC1", "PC2")], function(x) max(abs(x)), numeric(1))
  vector_span <- vapply(vectors[c("PC1", "PC2")], function(x) max(abs(x)), numeric(1))
  multiplier <- 0.65 * min(score_span / pmax(vector_span, 1e-10))
  vectors$PC1 <- vectors$PC1 * multiplier
  vectors$PC2 <- vectors$PC2 * multiplier
  named_scores <- pca_label_rows(scores, enlarged, label_query)
  labels <- rbind(
    data.frame(PC1 = named_scores$PC1, PC2 = named_scores$PC2, label = named_scores$apt_nm,
               kind = rep("아파트", nrow(named_scores))),
    data.frame(PC1 = vectors$PC1, PC2 = vectors$PC2, label = vectors$label, kind = "특성"))
  ggplot2::ggplot(scores, ggplot2::aes(x = PC1, y = PC2)) +
    ggplot2::geom_hline(yintercept = 0, colour = "#dce2e7", linewidth = 0.4) +
    ggplot2::geom_vline(xintercept = 0, colour = "#dce2e7", linewidth = 0.4) +
    ggplot2::geom_segment(data = vectors,
      ggplot2::aes(x = 0, y = 0, xend = PC1, yend = PC2), inherit.aes = FALSE,
      colour = "#9ba8b5", linewidth = 0.55, arrow = grid::arrow(length = grid::unit(0.12, "cm"))) +
    ggplot2::geom_point(size = 2, colour = "#cf593f", alpha = 0.85) +
    ggplot2::geom_point(data = if (nzchar(trimws(label_query))) named_scores else named_scores[FALSE, ],
                        size = 3.2, colour = "#9d302b") +
    ggrepel::geom_label_repel(data = labels, ggplot2::aes(x = PC1, y = PC2, label = label, colour = kind, fill = kind),
                              inherit.aes = FALSE, size = if (enlarged) 3.5 else 2.7,
                              seed = 42, max.overlaps = Inf, max.time = 1, max.iter = 5000,
                              label.size = 0.15,
                              box.padding = 0.25, point.padding = 0.2, min.segment.length = 0) +
    ggplot2::scale_colour_manual(values = c("아파트" = "#273644", "특성" = "#607e94"), guide = "none") +
    ggplot2::scale_fill_manual(values = c("아파트" = "white", "특성" = "#f1f6fa"), guide = "none") +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.22)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.22)) +
    ggplot2::labs(x = sprintf("PC1 (%.1f%%)", variance[1] * 100),
                  y = sprintf("PC2 (%.1f%%)", variance[2] * 100)) +
    comparison_theme() + ggplot2::theme(legend.position = "none")
}
