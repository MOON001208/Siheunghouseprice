app_ui <- function(bundle) {
  d <- bundle$transactions
  notice <- format_notice_info(bundle)
  shortcut <- shiny::HTML(paste(
    "document.addEventListener('keydown', function(e) {",
    " if(e.key !== 'Escape' || e.altKey || e.ctrlKey || e.metaKey) return;",
    " var m=document.querySelector('.modal.in'); if(m){var c=m.querySelector('[data-dismiss=modal]'); if(c) c.click(); e.preventDefault(); return;}",
    " var a=document.activeElement; if(a && /INPUT|TEXTAREA|SELECT/.test(a.tagName)) return;",
    " if(document.querySelector('.datepicker-dropdown,.selectize-dropdown:not([style*=\"display: none\"])')) return;",
    " var b=document.getElementById('clear_grid'); if(b) b.click();",
    "});", sep = "\n"))
  chart_card <- function(id, title, note) {
    shiny::tags$section(class = "chart-card",
      shiny::div(class = "chart-heading", shiny::h3(title),
        shiny::div(class = "chart-actions",
          if (id == "trend") shiny::div(class = "trend-mode",
            shiny::tags$label(class = "sr-only", `for` = "trend_mode", "가격 추이 비교 방식"),
            shiny::selectInput("trend_mode", NULL, c("지역 비교" = "scope", "아파트별" = "apartments"),
                               selected = "scope", selectize = FALSE, width = "92px")),
          shiny::actionLink(paste0("zoom_", id), "크게 보기", class = "zoom-link"))),
      if (id == "pca") shiny::plotOutput(id, height = "285px", hover = shiny::hoverOpts("pca_hover", delay = 120), click = "pca_click") else
        shiny::plotOutput(id, height = "285px"),
      if (id == "trend") shiny::div(shiny::uiOutput("trend_legend"), shiny::p(class = "chart-note", shiny::textOutput("trend_note", inline = TRUE))) else
      if (id == "pca") shiny::div(class = "chart-note point-inspection", shiny::textOutput("pca_inspect")) else
        shiny::p(class = "chart-note", note))
  }
  period <- paste0(format(min(d$date), "%Y.%m"), "–", format(max(d$date), "%Y.%m"))
  shiny::fluidPage(lang = "ko",
    shiny::tags$head(shiny::tags$title("시흥 아파트 실거래 비교"),
      shiny::tags$link(rel = "stylesheet", type = "text/css", href = "app.css"), shiny::tags$script(shortcut)),
    shiny::tags$header(class = "app-header",
      shiny::div(shiny::h1("시흥 아파트 실거래 비교"), shiny::span(class = "header-caption", "지도에서 고르고, 세 그래프로 비교하세요.")),
      shiny::div(class = "source-summary", shiny::span(paste0(period, " · 지도 연결 거래 ", fmt_int(nrow(d)), "건")),
        shiny::tags$details(class = "source-details", shiny::tags$summary("자료 안내"),
          shiny::div(class = "source-popover", shiny::strong(notice$title), shiny::p(notice$coverage),
            shiny::p(notice$caution), shiny::verbatimTextOutput("metadata"))))),
    shiny::div(class = "workspace-grid",
      shiny::tags$section(class = "map-panel", `aria-label` = "관심 지역 지도",
        shiny::div(class = "map-toolbar",
          shiny::radioButtons("map_mode", NULL, c("지역 선택" = "grid", "아파트 선택" = "apt"), selected = "grid", inline = TRUE),
          shiny::div(class = "map-actions",
            shiny::conditionalPanel("input.apt && input.apt.length > 0",
              shiny::actionButton("clear_apt", "아파트 해제", `aria-label` = "선택한 아파트 해제")),
            shiny::actionButton("clear_grid", "격자 해제 · Esc", `aria-label` = "선택한 격자 모두 해제 (단축키 Esc)", `aria-keyshortcuts` = "Escape"))),
        leaflet::leafletOutput("map", height = "350px"),
        shiny::p(class = "map-hint", role = "status", `aria-live` = "polite", shiny::textOutput("map_hint", inline = TRUE)),
        shiny::conditionalPanel("input.map_mode === 'apt' || (input.apt && input.apt.length > 0)",
          shiny::div(class = "apartment-picker",
            shiny::selectizeInput("apt", "비교할 아파트 (여러 개 선택)", apartment_choices(d)[-1L],
              selected = character(), multiple = TRUE,
              options = list(placeholder = "이름·지번으로 아파트 추가", plugins = list("remove_button"), closeAfterSelect = FALSE))))),
      shiny::tags$aside(class = "filters", `aria-label` = "거래 비교 조건",
        shiny::div(class = "filter-heading", shiny::h2("비교 조건"), shiny::actionLink("reset_filters", "초기화")),
        shiny::sliderInput("area", "전용면적 (㎡)", min = floor(min(d$area)), max = ceiling(max(d$area)),
                           value = c(floor(min(d$area)), ceiling(max(d$area))), sep = ""),
        shiny::sliderInput("built", "건축 연도", min = min(d$con_year), max = max(d$con_year), value = range(d$con_year), sep = ""),
        shiny::dateRangeInput("dates", "거래 기간", start = min(d$date), end = max(d$date),
                              min = min(d$date), max = max(d$date), language = "ko", separator = "~"),
        shiny::tags$details(class = "search-details", shiny::tags$summary("동네 검색"),
          shiny::selectInput("dong", "동네로 좁히기", c("시흥시 전체" = "", stats::setNames(sort(unique(d$dong_nm)), sort(unique(d$dong_nm))))),
          shiny::p(class = "control-help", "동네를 고르면 지도가 이동하고 거래 범위를 좁힙니다. 해당 거래 격자는 파란 점선으로 표시합니다.")),
        shiny::p(class = "filter-footnote", "파란색은 같은 조건의 시흥시 전체, 붉은색은 지도에서 고른 지역입니다."))),
    shiny::div(class = "comparison-bar", role = "status", `aria-live` = "polite", shiny::textOutput("summary"),
      shiny::div(class = "comparison-key", shiny::span(class = "key-all", "● 시흥시 전체"), shiny::span(class = "key-selected", "● 선택 지역"))),
    shiny::tabsetPanel(id = "view",
      shiny::tabPanel("차트", value = "charts", shiny::div(class = "chart-grid",
        chart_card("density", "가격 분포", "점선은 평균 가격입니다. 오른쪽에 있을수록 평당가격이 높습니다."),
        chart_card("trend", "월별 가격 흐름", "실선·점은 월평균, 점선은 선택 기간의 월평균에 맞춘 선형 회귀선입니다."),
        chart_card("pca", "아파트 특성 비교 · PCA", "아파트 이름과 특성이 증가하는 방향을 함께 봅니다. 이름이 겹치면 크게 보기를 누르세요.")),
        shiny::tags$details(class = "chart-help", shiny::tags$summary("PCA 그래프 읽는 법"),
          shiny::p("PC1과 PC2는 건축연도·층수·평당가격·면적을 요약한 두 축입니다. 괄호의 %는 각 축에 담긴 전체 차이의 비율입니다. 아파트별 평균값을 표준화해 계산하며, 화살표는 각 특성이 증가하는 방향입니다. 선택 지역을 바꾸면 축도 다시 계산됩니다."))),
      shiny::tabPanel("거래 내역", value = "table",
        shiny::div(class = "table-toolbar", shiny::span("선택한 지역과 조건의 거래 내역"), shiny::downloadButton("download", "CSV 저장")),
        DT::DTOutput("table"))),
    shiny::p(class = "source-footnote", if (is_molit_source(bundle$metadata))
      "좌표가 연결된 실거래만 표시합니다. 최근 거래 월은 신고·정정에 따라 달라질 수 있습니다. 제외 내역은 상단 자료 안내에서 확인하세요." else
      "좌표가 연결된 과거 거래만 표시합니다. 취소·정정 확인 여부와 제외 내역은 상단 자료 안내에서 확인하세요.")
  )
}
