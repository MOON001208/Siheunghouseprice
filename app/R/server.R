fmt_int <- function(x) {
  if (is.null(x) || length(x) != 1L || is.na(x)) return("미확인")
  format(as.numeric(x), big.mark = ",", scientific = FALSE, trim = TRUE)
}

fmt_ym <- function(x) {
  if (is.null(x) || length(x) != 1L || is.na(x) || !nzchar(as.character(x))) return("미확인")
  s <- trimws(as.character(x))
  if (grepl("^[0-9]{6}$", s)) paste0(substr(s, 1L, 4L), "-", substr(s, 5L, 6L)) else s
}

resolve_jibun <- function(data) {
  n <- nrow(data)
  if (!n) return(character())
  if ("jibun" %in% names(data)) {
    out <- as.character(data$jibun)
    out[is.na(out)] <- ""
    return(trimws(out))
  }
  apt_id <- as.character(data$apt_id)
  dong <- as.character(data$dong_nm)
  apt <- as.character(data$apt_nm)
  out <- character(n)
  for (i in seq_len(n)) {
    id_i <- apt_id[i]
    d_i <- dong[i]
    a_i <- apt[i]
    if (is.na(id_i) || is.na(d_i) || is.na(a_i)) next
    if (startsWith(id_i, d_i)) {
      rest <- substr(id_i, nchar(d_i) + 1L, nchar(id_i))
      if (endsWith(rest, a_i) && nchar(rest) > nchar(a_i)) {
        out[i] <- trimws(substr(rest, 1L, nchar(rest) - nchar(a_i)))
      } else {
        m <- regexpr("^(\uc0b0?[0-9]+(-[0-9]+)?)", rest)
        if (m[1] > 0L) out[i] <- substr(rest, 1L, attr(m, "match.length"))
      }
    }
  }
  out
}

latest_apartments <- function(data) {
  if (!nrow(data)) {
    return(data.frame(apt_id = character(), dong_nm = character(), apt_nm = character(),
                      jibun = character(), lon = numeric(), lat = numeric(), stringsAsFactors = FALSE))
  }
  ord <- order(data$date, seq_len(nrow(data)), decreasing = TRUE)
  ordered <- data[ord, , drop = FALSE]
  apt <- ordered[!duplicated(ordered$apt_id), , drop = FALSE]
  apt$jibun <- resolve_jibun(apt)
  apt
}

format_apartment_labels <- function(apartments) {
  if (!nrow(apartments)) return(character())
  jibun <- if ("jibun" %in% names(apartments)) apartments$jibun else resolve_jibun(apartments)
  labels <- ifelse(nzchar(jibun),
                   paste0(apartments$dong_nm, " ", apartments$apt_nm, " (", jibun, ")"),
                   paste(apartments$dong_nm, apartments$apt_nm))
  dup <- duplicated(labels) | duplicated(labels, fromLast = TRUE)
  if (any(dup)) {
    suffix <- if ("apt_seq" %in% names(apartments)) as.character(apartments$apt_seq[dup]) else apartments$apt_id[dup]
    suffix[is.na(suffix) | !nzchar(suffix)] <- apartments$apt_id[dup][is.na(suffix) | !nzchar(suffix)]
    labels[dup] <- paste0(labels[dup], " [", suffix, "]")
  }
  labels
}

apartment_choices <- function(data) {
  apt <- latest_apartments(data)
  if (!nrow(apt)) return(c("전체 아파트" = ""))
  apt <- apt[order(apt$dong_nm, apt$apt_nm, apt$jibun, apt$apt_id), , drop = FALSE]
  labels <- format_apartment_labels(apt)
  c("전체 아파트" = "", stats::setNames(apt$apt_id, labels))
}

compatible_grids <- function(data, grid_ids, dong = "", apt_id = "") {
  if (!length(grid_ids)) return(character())
  keep <- rep(TRUE, nrow(data))
  if (length(dong) == 1L && !is.na(dong) && nzchar(dong)) keep <- keep & data$dong_nm == dong
  apt_ids <- clean_apartment_ids(apt_id)
  if (length(apt_ids)) keep <- keep & data$apt_id %in% apt_ids
  valid_grids <- unique(data$grid_id[keep])
  grid_ids[grid_ids %in% valid_grids]
}

is_molit_source <- function(metadata) {
  is.list(metadata) && identical(metadata$source_type, "molit_api") && is.list(metadata$collection)
}

format_notice_info <- function(bundle) {
  meta <- if (is.list(bundle$metadata)) bundle$metadata else list()
  q <- if (is.list(meta$quality)) meta$quality else list()
  d <- bundle$transactions
  date_min <- if (!is.null(meta$date_min)) as.character(meta$date_min) else as.character(min(d$date))
  date_max <- if (!is.null(meta$date_max)) as.character(meta$date_max) else as.character(max(d$date))
  if (is_molit_source(meta)) {
    col <- meta$collection
    fetched <- if (!is.null(col$completed_at_utc) && nzchar(as.character(col$completed_at_utc))) {
      as.character(col$completed_at_utc)
    } else if (!is.null(meta$generated_at_utc)) {
      as.character(meta$generated_at_utc)
    } else {
      "미확인"
    }
    title <- sprintf("표시 거래 기간: %s ~ %s · 수집 요청: %s ~ %s · 수집 시각(UTC): %s",
                     date_min, date_max, fmt_ym(col$requested_start), fmt_ym(col$requested_end), fetched)
    coverage <- sprintf(
      "API 응답 %s건 중 수집 시점 기준 취소·해제 %s건을 제외한 %s건에서 좌표·기본값 검사를 통과한 %s건을 표시합니다(좌표 누락 %s건, 주변 범위 밖 %s건 제외). 모든 실거래가 지도에 표시되는 것은 아닙니다.",
      fmt_int(col$source_total_rows), fmt_int(col$cancelled_rows), fmt_int(q$source_rows),
      fmt_int(nrow(d)), fmt_int(q$missing_coordinates), fmt_int(q$outside_envelope)
    )
    caution <- if (isTRUE(col$current_month_provisional)) {
      "최근 거래 월은 신고·반영이 진행 중인 잠정 집계이며, 수집 시점 이후의 추가 취소·정정은 반영되지 않을 수 있습니다. 과거 실거래 자료이며 현재 시세나 미래 가격 예측으로 해석하지 마세요."
    } else {
      "수집 시점 기준으로 취소·해제 표기 거래를 제외했으며, 이후 추가 취소·정정이 발생할 수 있습니다. 과거 실거래 자료이며 현재 시세나 미래 가격 예측으로 해석하지 마세요."
    }
    return(list(title = title, coverage = coverage, caution = caution))
  }
  title <- sprintf("표시 거래 기간: %s ~ %s", date_min, date_max)
  coverage <- sprintf(
    "원본 %s건 중 좌표·기본값 검사를 통과한 %s건을 표시합니다(좌표 누락 %s건, 주변 범위 밖 %s건 제외). 모든 거래가 지도에 표시되는 것은 아니며 자세한 범위는 ‘데이터 정보’에서 확인하세요.",
    fmt_int(q$source_rows), fmt_int(nrow(d)), fmt_int(q$missing_coordinates), fmt_int(q$outside_envelope)
  )
  caution <- "과거 로컬 CSV 거래 자료이며 계약 취소·정정 여부가 확인되지 않았습니다. 현재 시세나 미래 가격 예측으로 해석하지 마세요."
  list(title = title, coverage = coverage, caution = caution)
}

format_metadata_text <- function(bundle) {
  meta <- if (is.list(bundle$metadata)) bundle$metadata else list()
  q <- if (is.list(meta$quality)) meta$quality else list()
  d <- bundle$transactions
  date_min <- if (!is.null(meta$date_min)) as.character(meta$date_min) else as.character(min(d$date))
  date_max <- if (!is.null(meta$date_max)) as.character(meta$date_max) else as.character(max(d$date))
  generated <- if (!is.null(meta$generated_at_utc)) as.character(meta$generated_at_utc) else "미확인"
  lines <- character()
  if (is_molit_source(meta)) {
    col <- meta$collection
    api_name <- if (!is.null(col$api_name) && nzchar(as.character(col$api_name))) as.character(col$api_name) else "국토교통부 아파트 매매 실거래 API"
    fetched <- if (!is.null(col$completed_at_utc) && nzchar(as.character(col$completed_at_utc))) as.character(col$completed_at_utc) else generated
    lines <- c(
      lines,
      paste0("자료 출처: ", api_name, " (molit_api)"),
      paste0("API 수집 완료 시각 (UTC): ", fetched),
      paste0("수집 요청 기간: ", fmt_ym(col$requested_start), " ~ ", fmt_ym(col$requested_end)),
      paste0("표시 거래 기간 (좌표 반영 기준): ", date_min, " ~ ", date_max),
      paste0("스냅샷 준비 시각 (UTC): ", generated),
      paste0("API 전체 응답: ", fmt_int(col$source_total_rows), "건"),
      paste0("수집 시점 기준 취소·해제 제외: ", fmt_int(col$cancelled_rows), "건"),
      paste0("취소 제외 후 분석 입력: ", fmt_int(q$source_rows), "건"),
      paste0("최근 거래 월 잠정 집계 여부: ",
             if (isTRUE(col$current_month_provisional)) "예 (신고·집계 진행 중으로 완료된 월이 아님)" else "아니오 (단, 사후 취소·정정 가능)")
    )
  } else {
    lines <- c(
      lines,
      "자료 출처: 과거 로컬 CSV 파일 (legacy_csv)",
      paste0("표시 거래 기간: ", date_min, " ~ ", date_max),
      paste0("데이터 준비 시각 (UTC): ", generated),
      paste0("원본 거래: ", fmt_int(q$source_rows), "건")
    )
  }
  lines <- c(
    lines,
    paste0("기본값/날짜 오류 제외: ", fmt_int(q$invalid_rows), "건"),
    paste0("좌표 없는 거래 제외: ", fmt_int(q$missing_coordinates), "건"),
    paste0("시흥 주변 좌표 범위 밖 제외: ", fmt_int(q$outside_envelope), "건"),
    paste0("최종 표시: ", fmt_int(q$included_rows), "건 / 아파트 ", fmt_int(q$apartments), "개")
  )
  if (!is.null(q$duplicate_source_rows_raw)) {
    lines <- c(
      lines,
      paste0("분석 입력 내 완전히 동일한 행: ", fmt_int(q$duplicate_source_rows_raw), "건"),
      paste0("최종 표시에 유지된 완전히 동일한 행: ", fmt_int(q$duplicate_source_rows_retained),
             "건 (거래 고유번호가 없어 임의 삭제하지 않음)")
    )
  } else {
    lines <- c(
      lines,
      paste0("원본에서 완전히 동일한 행: ", fmt_int(q$duplicate_source_rows_retained),
             "건 (거래 고유번호가 없어 임의 삭제하지 않음)")
    )
  }
  if (!is.null(meta$geocoding)) lines <- c(lines,
    paste0("카카오 주소 확인으로 복구한 단지: ", fmt_int(meta$geocoding$verified_complexes), "개 (개별 검토 ", fmt_int(meta$geocoding$reviewed_complexes), "개 포함)"),
    paste0("기존 좌표 유지: ", fmt_int(meta$geocoding$legacy_complexes), "개 · 미해결: ", fmt_int(meta$geocoding$unresolved_complexes), "개"),
    paste0("과거 단지의 지번 위치 표시: ", fmt_int(meta$geocoding$historical_complexes), "개 · 좌표 연결: 국토부 단지 고유번호"))
  lines <- c(
    lines,
    "좌표 포함 검사는 대략적인 주변 범위를 사용하며, 지도 테두리는 SGIS 기반 표시 경계입니다. 거래 이력이 없는 신축 등 전체 아파트 재고를 뜻하지는 않습니다.",
    if (is_molit_source(meta)) {
      "수집 시점 기준으로 취소·해제 표기된 거래를 제외했으며, 수집 이후 발생하는 추가 취소·정정이나 지연 신고는 반영되지 않을 수 있습니다."
    } else {
      "현재 자료는 계약 취소/정정 여부가 확인되지 않은 과거 파일입니다."
    },
    "거래금액 단위: 만원. 1평 = 3.305785㎡로 평당가격을 다시 계산했습니다."
  )
  paste(lines, collapse = "\n")
}

format_table_data <- function(current) {
  if (nrow(current)) current <- current[order(current$date, decreasing = TRUE), , drop = FALSE]
  result <- data.frame(
    date = current$date,
    dong_nm = current$dong_nm,
    jibun = resolve_jibun(current),
    apt_nm = current$apt_nm,
    con_year = current$con_year,
    area = current$area,
    floor = current$floor,
    price = current$price,
    py = round(current$py, 1),
    stringsAsFactors = FALSE
  )
  names(result) <- c("거래일", "동네", "지번", "아파트", "건축연도", "전용면적(㎡)", "층", "거래금액(만원)", "평당가격(만원/평)")
  result
}

write_utf8_bom_csv <- function(df, file) {
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp), add = TRUE)
  utils::write.csv(df, tmp, row.names = FALSE, fileEncoding = "UTF-8")
  size <- file.info(tmp)$size
  raw_bytes <- if (!is.na(size) && size > 0) readBin(tmp, what = "raw", n = size) else raw()
  con <- file(file, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(as.raw(c(0xef, 0xbb, 0xbf)), con)
  if (length(raw_bytes)) writeBin(raw_bytes, con)
}

dt_korean_language <- function() {
  list(
    emptyTable = "조건에 해당하는 거래가 없습니다.",
    zeroRecords = "표 내 검색 조건에 일치하는 거래가 없습니다.",
    info = "전체 _TOTAL_건 중 _START_–_END_건 표시",
    infoEmpty = "표시할 거래가 없습니다.",
    infoFiltered = "(총 _MAX_건 중 검색됨)",
    lengthMenu = "_MENU_건씩 보기",
    search = "표 내 검색:",
    loadingRecords = "불러오는 중...",
    processing = "처리 중...",
    paginate = list(first = "처음", last = "마지막", `next` = "다음", previous = "이전")
  )
}

make_server <- function(bundle, city_boundary = NULL) {
  force(bundle)
  force(city_boundary)
  function(input, output, session) {
    data <- bundle$transactions
    city_bbox <- if (!is.null(city_boundary)) city_boundary$bbox else
      c(min(data$lon), min(data$lat), max(data$lon), max(data$lat))
    selected_grids <- shiny::reactiveVal(character())
    selected_apartments <- shiny::reactiveVal(character())
    color_registry <- character()
    apartment_colors <- shiny::reactive({
      ids <- selected_apartments()
      missing <- setdiff(ids, names(color_registry))
      if (length(missing)) color_registry <<- c(color_registry,
        stats::setNames(apartment_series_color(length(color_registry) + seq_along(missing)), missing))
      color_registry[ids]
    })
    had_apartments <- FALSE
    shiny::observeEvent(selected_apartments(), {
      has <- length(selected_apartments()) > 0L
      if (has != had_apartments) shiny::updateSelectInput(session, "trend_mode", selected = if (has) "apartments" else "scope")
      had_apartments <<- has
    }, ignoreNULL = FALSE)
    baseline <- shiny::reactive({
      shiny::req(input$area, input$built, input$dates)
      filter_transactions(data, input$area, input$built, as.Date(input$dates))
    })
    candidates <- shiny::reactive({
      shiny::req(input$area, input$built, input$dates)
      filter_transactions(data, input$area, input$built, as.Date(input$dates), input$dong)
    })
    filtered <- shiny::reactive({
      current <- candidates()
      ids <- selected_apartments()
      if (length(ids)) current[current$apt_id %in% ids, , drop = FALSE] else current
    })
    selected <- shiny::reactive({
      current <- filtered()
      if (!length(selected_grids())) return(current)
      current[current$grid_id %in% selected_grids(), , drop = FALSE]
    })
    focused <- shiny::reactive({
      length(selected_grids()) > 0L || length(selected_apartments()) > 0L || shiny::isTruthy(input$dong)
    })
    pca_scores <- shiny::reactive(apartment_pca(selected()))
    inspected_points <- shiny::reactiveValues(card = "", card_hover = "", detail = "", detail_hover = "")
    inspect_point <- function(event) {
      scores <- pca_scores()
      if (is.null(event) || is.null(scores) || !focused()) return("")
      near <- shiny::nearPoints(scores, event, xvar = "PC1", yvar = "PC2", threshold = 12, maxpoints = 2)
      if (!nrow(near)) return("")
      paste0("아파트: ", paste(near$apt_nm, collapse = " · "))
    }
    shiny::observeEvent(input$pca_hover, { inspected_points$card_hover <- inspect_point(input$pca_hover) }, ignoreNULL = FALSE)
    shiny::observeEvent(input$pca_click, { inspected_points$card <- inspect_point(input$pca_click) })
    shiny::observeEvent(input$detail_hover, { if (enlarged_chart() == "pca") inspected_points$detail_hover <- inspect_point(input$detail_hover) }, ignoreNULL = FALSE)
    shiny::observeEvent(input$detail_click, { if (enlarged_chart() == "pca") inspected_points$detail <- inspect_point(input$detail_click) })
    shiny::observeEvent(input$pca_search, {
      inspected_points$detail <- inspected_points$detail_hover <- ""
    }, ignoreInit = TRUE)
    shiny::observeEvent(selected(), {
      inspected_points$card <- inspected_points$card_hover <- inspected_points$detail <- inspected_points$detail_hover <- ""
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$dong, {
      old <- selected_grids()
      if (length(old)) {
        keep <- compatible_grids(data, old, dong = input$dong, apt_id = "")
        if (!identical(keep, old)) selected_grids(keep)
      }
      if (shiny::isTruthy(input$dong)) {
        target <- data[data$dong_nm == input$dong, , drop = FALSE]
        if (nrow(target)) leaflet::fitBounds(leaflet::leafletProxy("map", session),
          min(target$lon), min(target$lat), max(target$lon), max(target$lat))
      }
      proxy <- leaflet::clearGroup(leaflet::leafletProxy("map", session), "search_scope")
      if (shiny::isTruthy(input$dong)) for (id in unique(data$grid_id[data$dong_nm == input$dong])) {
        xy <- bundle$grids[[id]]
        proxy <- leaflet::addPolygons(proxy, lng = xy[, 1], lat = xy[, 2], group = "search_scope",
          color = "#3573ad", weight = 2, dashArray = "4,3", fillColor = "#3573ad", fillOpacity = 0.04,
          options = leaflet::pathOptions(pane = "grids_pane", interactive = FALSE))
      }
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$apt, {
      ids <- clean_apartment_ids(input$apt)
      selected_apartments(ids)
      if (length(ids)) {
        selected_grids(character())
        if (!identical(input$map_mode, "apt")) {
          target <- data[data$apt_id %in% ids, , drop = FALSE]
          if (nrow(target)) leaflet::fitBounds(leaflet::leafletProxy("map", session),
            min(target$lon), min(target$lat), max(target$lon), max(target$lat))
        }
      }
    }, ignoreNULL = FALSE)
    shiny::observeEvent(input$map_shape_click, {
      if (identical(input$map_mode, "apt")) return()
      id <- input$map_shape_click$id
      if (length(id) != 1L || !id %in% names(bundle$grids)) return()
      if (length(selected_apartments())) {
        selected_apartments(character())
        shiny::updateSelectizeInput(session, "apt", selected = character())
      }
      old <- selected_grids()
      selected_grids(if (id %in% old) setdiff(old, id) else c(old, id))
    })
    shiny::observeEvent(input$clear_grid, selected_grids(character()))
    shiny::observeEvent(input$clear_apt, {
      selected_apartments(character())
      shiny::updateSelectizeInput(session, "apt", selected = character())
    })
    shiny::observeEvent(input$reset_filters, {
      selected_grids(character())
      selected_apartments(character())
      shiny::updateSliderInput(session, "area", value = c(floor(min(data$area)), ceiling(max(data$area))))
      shiny::updateSliderInput(session, "built", value = range(data$con_year))
      shiny::updateDateRangeInput(session, "dates", start = min(data$date), end = max(data$date))
      shiny::updateSelectInput(session, "dong", selected = "")
      shiny::updateSelectizeInput(session, "apt", selected = character())
      shiny::updateRadioButtons(session, "map_mode", selected = "grid")
      leaflet::fitBounds(leaflet::leafletProxy("map", session), city_bbox[1], city_bbox[2], city_bbox[3], city_bbox[4])
    })
    shiny::observeEvent(input$map_marker_click, {
      if (!identical(input$map_mode, "apt")) return()
      id <- input$map_marker_click$id
      if (length(id) == 1L && id %in% candidates()$apt_id) {
        old <- selected_apartments()
        ids <- if (id %in% old) setdiff(old, id) else c(old, id)
        selected_apartments(ids)
        selected_grids(character())
        shiny::updateSelectizeInput(session, "apt", selected = ids)
      }
    })
    output$map <- leaflet::renderLeaflet({
      map <- leaflet::leaflet(options = leaflet::leafletOptions(minZoom = 9, maxZoom = 18, scrollWheelZoom = TRUE))
      attribution <- '&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors'
      if (!is.null(city_boundary)) attribution <- paste0(attribution,
        ' | 경계: <a href="https://sgis.kostat.go.kr" target="_blank" rel="noopener">SGIS</a> · <a href="https://github.com/vuski/admdongkor" target="_blank" rel="noopener">vuski</a> (<a href="https://creativecommons.org/licenses/by/4.0/" target="_blank" rel="noopener">CC BY 4.0</a>)')
      map <- leaflet::addTiles(map, attribution = attribution)
      map <- leaflet::addMapPane(map, "grids_pane", zIndex = 410)
      map <- leaflet::addMapPane(map, "selection_pane", zIndex = 450)
      map <- leaflet::addMapPane(map, "apartments_pane", zIndex = 460)
      map <- leaflet::addMapPane(map, "city_boundary_pane", zIndex = 430)
      if (!is.null(city_boundary)) {
        for (stroke in list(list(color = "white", weight = 7), list(color = "#6650a4", weight = 3))) {
          map <- leaflet::addGeoJSON(map, city_boundary$geojson, group = "시흥시 경계",
            color = stroke$color, weight = stroke$weight, fill = FALSE, opacity = 0.95,
            options = leaflet::pathOptions(pane = "city_boundary_pane", interactive = FALSE))
        }
        map <- leaflet::addLayersControl(map, overlayGroups = "시흥시 경계",
          options = leaflet::layersControlOptions(collapsed = TRUE))
        map <- leaflet::addControl(map, html = paste0(
          '<div class="city-boundary-key"><span></span>시흥시 경계 · 2026.10</div>'), position = "bottomleft")
      }
      for (id in names(bundle$grids)) {
        xy <- bundle$grids[[id]]
        map <- leaflet::addPolygons(
          map, lng = xy[, 1], lat = xy[, 2], layerId = id, group = "grids",
          weight = 1.2, color = "#4a5d6c", fillColor = "#7c93a6", fillOpacity = 0.14,
          highlightOptions = leaflet::highlightOptions(weight = 2.5, color = "#c2410c", fillOpacity = 0.25, bringToFront = FALSE),
          options = leaflet::pathOptions(pane = "grids_pane", bubblingMouseEvents = FALSE)
        )
      }
      leaflet::fitBounds(map, city_bbox[1], city_bbox[2], city_bbox[3], city_bbox[4])
    })
    shiny::observe({
      proxy <- leaflet::clearGroup(leaflet::leafletProxy("map", session), "selection")
      for (id in selected_grids()) {
        xy <- bundle$grids[[id]]
        proxy <- leaflet::addPolygons(
          proxy, lng = xy[, 1], lat = xy[, 2], layerId = paste0("selected_", id),
          group = "selection", color = "#c2410c", fillColor = "#f97316",
          weight = 3, opacity = 0.95, fillOpacity = 0.35,
          options = leaflet::pathOptions(pane = "selection_pane", interactive = FALSE)
        )
      }
    })
    shiny::observe({
      mode <- input$map_mode
      current <- candidates()
      ids <- selected_apartments()
      proxy <- leaflet::leafletProxy("map", session)
      proxy <- leaflet::clearMarkerClusters(proxy)
      proxy <- leaflet::clearGroup(proxy, "apt_markers")
      proxy <- leaflet::clearMarkers(proxy)
      if (!identical(mode, "apt") || !nrow(current)) return()
      counts <- table(current$apt_id)
      apartments <- latest_apartments(current)
      chosen <- apartments$apt_id %in% ids
      labels <- paste0(ifelse(chosen, "선택됨 · ", ""), format_apartment_labels(apartments), " · ", unname(counts[apartments$apt_id]), "건")
      if ("coordinate_source" %in% names(apartments)) labels <- paste0(labels,
        ifelse(apartments$coordinate_source == "kakao_historical_parcel", " · 과거 단지 지번 위치", ""))
      leaflet::addCircleMarkers(
        proxy,
        lng = apartments$lon,
        lat = apartments$lat,
        layerId = apartments$apt_id,
        group = "apt_markers",
        clusterId = "apt_clusters",
        radius = pmin(12, 4 + log1p(unname(counts[apartments$apt_id]))),
        color = ifelse(chosen, "#b44232", "#146780"),
        fillColor = ifelse(chosen, "#cf593f", "#146780"),
        weight = ifelse(chosen, 3, 1.5),
        fillOpacity = 0.75,
        label = lapply(labels, htmltools::htmlEscape),
        clusterOptions = leaflet::markerClusterOptions(
          spiderfyOnMaxZoom = TRUE,
          showCoverageOnHover = FALSE,
          zoomToBoundsOnClick = TRUE,
          maxClusterRadius = 18,
          spiderfyDistanceMultiplier = 1.4,
          removeOutsideVisibleBounds = FALSE
        ),
        options = leaflet::pathOptions(pane = "apartments_pane", interactive = TRUE, bubblingMouseEvents = FALSE)
      )
    })
    output$map_hint <- shiny::renderText({
      if (identical(input$map_mode, "apt")) return(paste(
        "숫자 원은 여러 단지의 묶음입니다. 펼친 뒤 단지 점을 클릭해 여러 아파트를 고르세요. 붉은 점을 다시 누르면 해제됩니다.",
        "아래 목록에서도 추가·해제할 수 있습니다. 3개 이상이면 PCA를 비교합니다. 휠로 확대·축소할 수 있습니다."))
      if (length(selected_apartments())) return(
        "아파트를 비교하고 있습니다. 아래 목록이나 ‘아파트 해제’로 조정하세요. 격자를 클릭하면 아파트 선택을 풀고 지역을 비교합니다.")
      "지도 격자를 클릭해 여러 지역을 함께 고르세요. 다시 누르면 해제됩니다. 휠로 확대·축소할 수 있습니다."
    })
    output$summary <- shiny::renderText({
      current <- selected()
      ids <- selected_apartments()
      scope <- if (length(selected_grids())) paste(length(selected_grids()), "개 격자 선택 ·") else if (length(ids)) {
        if (length(ids) > 1L) paste0("아파트 ", length(ids), "개 선택 ·") else {
          apartment <- latest_apartments(data[data$apt_id %in% ids, , drop = FALSE])
          if (nrow(apartment)) paste0(format_apartment_labels(apartment)[1L], " ·") else "선택 아파트 ·"
        }
      } else
        if (shiny::isTruthy(input$dong)) paste0(input$dong, " ·") else "시흥시 전체 ·"
      if (!nrow(current)) return(paste(scope, "조건에 해당하는 거래가 없습니다. 필터 또는 격자 선택을 조정하세요."))
      sprintf("%s 거래 %s건 · 아파트 %d개 · 평균 평당가격 %s만원", scope,
              format(nrow(current), big.mark = ","), length(unique(current$apt_id)),
              format(round(mean(current$py)), big.mark = ","))
    })
    output$density <- shiny::renderPlot({
      price_density_plot(baseline(), selected(), focused())
    }, res = 100)
    apartment_trend <- shiny::reactive(identical(input$trend_mode, "apartments"))
    trend_plot <- function() {
      if (apartment_trend()) apartment_trend_plot(baseline(), selected(), selected_apartments(), apartment_colors()) else
        monthly_comparison_plot(baseline(), selected(), focused())
    }
    trend_legend <- function() {
      if (!apartment_trend() || !length(selected_apartments())) return(NULL)
      ids <- selected_apartments()
      catalog <- latest_apartments(data)
      labels <- format_apartment_labels(catalog)
      counts <- table(selected()$apt_id)
      colors <- apartment_colors()
      shiny::div(class = "trend-legend",
        shiny::span(class = "trend-legend-item", shiny::span(class = "trend-swatch", style = "background:#a9b0b6"), "시흥시 전체"),
        lapply(ids, function(id) {
          n <- unname(counts[id]); if (is.na(n)) n <- 0L
          label <- labels[match(id, catalog$apt_id)]; if (is.na(label)) label <- id
          shiny::span(class = paste("trend-legend-item", if (!n) "no-trades" else ""),
            shiny::span(class = "trend-swatch", style = paste0("background:", colors[[id]])),
            paste0(label, if (!n) " · 해당 기간 거래 없음" else ""))
        }))
    }
    output$trend <- shiny::renderPlot(trend_plot(), res = 100)
    output$trend_legend <- shiny::renderUI(trend_legend())
    output$detail_trend_legend <- shiny::renderUI(trend_legend())
    output$trend_note <- shiny::renderText(if (apartment_trend())
      "단지별 실선·점은 월평균, 점선은 선형 회귀선입니다. 회색은 시흥시 전체입니다." else
      "실선·점은 월평균, 점선은 선택 기간의 월평균에 맞춘 선형 회귀선입니다.")
    output$pca <- shiny::renderPlot({
      apartment_pca_plot(selected(), focused())
    }, res = 100)
    output$pca_inspect <- shiny::renderText({
      current_name <- if (nzchar(inspected_points$card_hover)) inspected_points$card_hover else inspected_points$card
      if (nzchar(current_name)) return(current_name)
      scores <- pca_scores()
      if (!focused()) return("지역이나 여러 아파트를 고르면 단지 특성을 비교할 수 있습니다.")
      if (is.null(scores)) return(paste0("현재 조건에 거래가 있는 단지 ", length(unique(selected()$apt_id)),
        "개 · PCA는 특성 차이가 있는 아파트 3개 이상을 골라 주세요."))
      if (nrow(scores) > 12L) paste0(nrow(scores), "개 단지 · 점을 가리키거나 터치해 이름 확인 · 크게 보기에서 이름 검색") else
        paste0(nrow(scores), "개 단지 · 아파트와 특성의 이름을 함께 표시합니다.")
    })
    enlarged_chart <- shiny::reactiveVal("pca")
    for (chart in c("density", "trend", "pca")) local({
      kind <- chart
      shiny::observeEvent(input[[paste0("zoom_", kind)]], {
        enlarged_chart(kind)
        inspected_points$detail <- inspected_points$detail_hover <- ""
        titles <- c(density = "가격 분포", trend = "월별 가격 흐름", pca = "아파트 특성 비교 · PCA")
        description <- if (kind == "pca") "아파트 이름과 각 특성이 증가하는 방향을 함께 표시합니다. 축 괄호는 설명 분산 비율입니다." else if (kind == "trend")
          if (apartment_trend()) "선택한 아파트별 월평균과 선형 회귀선을 각각 비교합니다. 회색은 같은 조건의 시흥시 전체입니다." else
            "실선·점은 월평균, 점선은 선택 기간의 월평균에 맞춘 선형 회귀선입니다. 파란색은 시흥시 전체, 붉은색은 선택 지역입니다." else
          "동일한 면적·건축 연도·거래 기간의 시흥시 전체와 선택 지역을 비교합니다."
        shiny::showModal(shiny::modalDialog(title = unname(titles[kind]), size = "l", easyClose = TRUE,
          shiny::p(class = "modal-note", description),
          if (kind == "pca") shiny::textInput("pca_search", "아파트 이름 찾기", placeholder = "이름 또는 지번 검색"),
          shiny::plotOutput("detail_plot", height = "500px", hover = shiny::hoverOpts("detail_hover", delay = 120), click = "detail_click"),
          if (kind == "trend") shiny::uiOutput("detail_trend_legend"),
          if (kind == "pca") shiny::div(class = "point-inspection modal-note", shiny::textOutput("detail_inspect")),
          footer = shiny::modalButton("닫기")))
      })
    })
    output$detail_plot <- shiny::renderPlot({
      switch(enlarged_chart(), density = price_density_plot(baseline(), selected(), focused()),
        trend = trend_plot(),
        pca = apartment_pca_plot(selected(), focused(), enlarged = TRUE,
          label_query = if (shiny::isTruthy(input$pca_search)) input$pca_search else ""))
    }, res = 110)
    output$detail_inspect <- shiny::renderText({
      current_name <- if (nzchar(inspected_points$detail_hover)) inspected_points$detail_hover else inspected_points$detail
      if (nzchar(current_name)) return(current_name)
      scores <- pca_scores()
      if (is.null(scores)) return("아파트 3개 이상이 포함된 지역을 선택해 주세요.")
      if (shiny::isTruthy(input$pca_search)) {
        n <- sum(grepl(tolower(trimws(input$pca_search)), tolower(paste(scores$apt_nm, scores$apt_id)), fixed = TRUE))
        return(if (!n) "일치하는 아파트가 없습니다." else paste0("이름 검색 ", n, "개 · ", min(n, 24), "개 이름표 표시 · 점을 가리키거나 터치해 확인"))
      }
      if (nrow(scores) > 24L) paste0(nrow(scores), "개 단지 · 이름을 검색하거나 점을 가리키거나 터치해 확인하세요.") else
        paste0(nrow(scores), "개 단지 · 점을 가리키거나 터치하면 이름을 확인할 수 있습니다.")
    })
    table_data <- shiny::reactive({
      format_table_data(selected())
    })
    output$table <- DT::renderDT({
      DT::datatable(table_data(), rownames = FALSE, escape = TRUE,
                    options = list(pageLength = 20, scrollX = TRUE, language = dt_korean_language()))
    }, server = TRUE)
    output$download <- shiny::downloadHandler(
      filename = function() paste0("siheung-transactions-", Sys.Date(), ".csv"),
      content = function(file) write_utf8_bom_csv(table_data(), file)
    )
    output$metadata <- shiny::renderText({
      format_metadata_text(bundle)
    })
    session$onSessionEnded(function() message("event=session_end"))
  }
}
