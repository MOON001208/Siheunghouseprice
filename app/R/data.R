# Pure data functions: no network, spatial processing, or training at app startup.
snapshot_schema_version <- 2L
sqm_per_pyeong <- 3.305785

require_columns <- function(data, columns, label) {
  missing <- setdiff(columns, names(data))
  if (length(missing)) stop(label, " missing columns: ", paste(missing, collapse = ", "), call. = FALSE)
}

valid_range <- function(x) {
  is.numeric(x) && length(x) == 2L && all(is.finite(x)) && x[1] <= x[2]
}

clean_apartment_ids <- function(ids) {
  ids <- as.character(ids)
  unique(ids[!is.na(ids) & nzchar(ids)])
}

filter_transactions <- function(data, area, built, dates, dong = "", apt_id = "", grid_ids = character()) {
  if (!valid_range(area) || !valid_range(built) || length(dates) != 2L ||
      anyNA(dates) || dates[1] > dates[2]) return(data[FALSE, , drop = FALSE])
  keep <- data$area >= area[1] & data$area <= area[2] &
    data$con_year >= built[1] & data$con_year <= built[2] &
    data$date >= dates[1] & data$date <= dates[2]
  if (length(dong) == 1L && !is.na(dong) && nzchar(dong)) keep <- keep & data$dong_nm == dong
  apt_ids <- clean_apartment_ids(apt_id)
  if (length(apt_ids)) keep <- keep & data$apt_id %in% apt_ids
  if (length(grid_ids)) keep <- keep & data$grid_id %in% grid_ids
  data[which(keep), , drop = FALSE]
}

monthly_prices <- function(data) {
  if (!nrow(data)) return(data.frame(month = as.Date(character()), price = numeric(), n = integer()))
  groups <- split(data$py, format(data$date, "%Y-%m-01"))
  data.frame(month = as.Date(names(groups)), price = vapply(groups, mean, numeric(1)),
             n = lengths(groups), row.names = NULL)
}

apartment_pca <- function(data) {
  if (length(unique(data$apt_id)) < 3L) return(NULL)
  values <- stats::aggregate(data[c("con_year", "floor", "py", "area")],
                             list(apt_id = data$apt_id), mean)
  matrix <- as.matrix(values[-1])
  varying <- apply(matrix, 2, stats::sd) > 0
  if (sum(varying) < 2L || any(!is.finite(matrix))) return(NULL)
  fit <- stats::prcomp(matrix[, varying, drop = FALSE], scale. = TRUE)
  latest <- data[order(data$date, decreasing = TRUE), , drop = FALSE]
  index <- match(values$apt_id, latest$apt_id)
  labels <- latest$apt_nm[index]
  duplicates <- duplicated(labels) | duplicated(labels, fromLast = TRUE)
  if (any(duplicates) && "jibun" %in% names(latest))
    labels[duplicates] <- paste0(labels[duplicates], " (", latest$jibun[index[duplicates]], ")")
  scores <- data.frame(apt_id = values$apt_id, apt_nm = labels, PC1 = fit$x[, 1], PC2 = fit$x[, 2])
  # Scores use the raw PC coordinates, so arrows use the corresponding unit
  # loading vectors. A single display multiplier in charts.R changes length,
  # preserving the direction in which each standardized feature increases.
  loadings <- fit$rotation[, 1:2, drop = FALSE]
  attr(scores, "loadings") <- data.frame(variable = rownames(loadings), PC1 = loadings[, 1], PC2 = loadings[, 2], row.names = NULL)
  attr(scores, "explained_variance") <- fit$sdev ^ 2 / sum(fit$sdev ^ 2)
  scores
}

validate_snapshot <- function(bundle) {
  if (!is.list(bundle) || !identical(bundle$schema_version, snapshot_schema_version))
    stop("Unsupported snapshot schema; rebuild with scripts/build-data.R", call. = FALSE)
  d <- bundle$transactions
  if (!is.data.frame(d) || !nrow(d)) stop("Empty transaction snapshot", call. = FALSE)
  require_columns(d, c("transaction_id", "apt_id", "grid_id", "date", "dong_nm", "apt_nm", "jibun",
                       "price", "py", "area", "floor", "con_year", "lon", "lat"), "Snapshot")
  if (!inherits(d$date, "Date") || anyNA(d) || anyDuplicated(d$transaction_id))
    stop("Invalid dates, missing values, or transaction IDs", call. = FALSE)
  text_columns <- c("apt_id", "grid_id", "dong_nm", "apt_nm", "jibun")
  if (!all(vapply(d[text_columns], function(x) is.character(x) && all(nzchar(trimws(x))), logical(1))))
    stop("Invalid text identifiers or addresses", call. = FALSE)
  numeric_columns <- c("price", "py", "area", "floor", "con_year", "lon", "lat")
  if (!all(vapply(d[numeric_columns], is.numeric, logical(1))) ||
      any(!is.finite(as.matrix(d[numeric_columns])))) stop("Invalid numeric values", call. = FALSE)
  if (any(d$price <= 0 | d$area <= 0 | d$py <= 0) ||
      any(abs(d$py - d$price / (d$area / sqm_per_pyeong)) > 1e-6))
    stop("Invalid price or price-per-pyeong units", call. = FALSE)
  if (any(abs(d$lon) > 180 | abs(d$lat) > 90)) stop("Invalid geographic coordinates", call. = FALSE)
  if (!is.list(bundle$grids) || !length(bundle$grids) ||
      anyNA(names(bundle$grids)) || anyDuplicated(names(bundle$grids)) ||
      !setequal(unique(d$grid_id), names(bundle$grids)))
    stop("Invalid grid references", call. = FALSE)
  if (!all(vapply(bundle$grids, function(x) is.matrix(x) && ncol(x) == 2L &&
                  nrow(x) >= 4L && all(is.finite(x)), logical(1))))
    stop("Invalid grid geometry", call. = FALSE)
  m <- bundle$metadata
  scalar_text <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  count <- function(x) is.numeric(x) && length(x) == 1L && !is.na(x) && is.finite(x) && x >= 0 && x == floor(x)
  valid_date <- function(x) scalar_text(x) && grepl("^\\d{4}-\\d{2}-\\d{2}$", x) &&
    !is.na(suppressWarnings(tryCatch(as.Date(x, format = "%Y-%m-%d"), error = function(e) as.Date(NA))))
  if (!is.list(m) || !valid_date(m$date_min) || !valid_date(m$date_max) ||
      !identical(as.Date(m$date_min), min(d$date)) || !identical(as.Date(m$date_max), max(d$date)) ||
      !scalar_text(m$generated_at_utc) || !grepl("^\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}:\\d{2}Z$", m$generated_at_utc) ||
      !scalar_text(m$source_type) || !m$source_type %in% c("legacy_csv", "molit_api"))
    stop("Invalid snapshot metadata", call. = FALSE)
  if (!is.list(m$source_hashes) || !all(c("transactions", "coordinates") %in% names(m$source_hashes)) ||
      !all(vapply(m$source_hashes, function(x) scalar_text(x) && grepl("^[a-f0-9]{32}$", x), logical(1))))
    stop("Invalid source checksums", call. = FALSE)
  q <- m$quality
  quality_fields <- c("source_rows", "invalid_rows", "missing_coordinates", "outside_envelope", "included_rows",
                      "apartments", "duplicate_source_rows_raw", "duplicate_source_rows_retained")
  if (!is.list(q) || !all(quality_fields %in% names(q)) || !all(vapply(q[quality_fields], count, logical(1))) ||
      q$included_rows != nrow(d) || q$apartments != length(unique(d$apt_id)) ||
      q$source_rows != q$invalid_rows + q$missing_coordinates + q$outside_envelope + q$included_rows ||
      q$duplicate_source_rows_raw > q$source_rows || q$duplicate_source_rows_retained > q$included_rows ||
      q$duplicate_source_rows_retained > q$duplicate_source_rows_raw)
    stop("Invalid quality metadata or exclusion accounting", call. = FALSE)
  if (m$source_type == "molit_api") {
    c <- m$collection
    if (!is.list(c) || !identical(c$status, "complete") ||
        !all(vapply(c[c("source_total_rows", "cancelled_rows", "active_rows")], count, logical(1))) ||
        !all(c("source_total_rows", "cancelled_rows", "active_rows") %in% names(c)) ||
        c$source_total_rows != c$cancelled_rows + c$active_rows || c$active_rows != q$source_rows ||
        !scalar_text(c$completed_at_utc) || !scalar_text(c$requested_start) || !scalar_text(c$requested_end) ||
        !identical(c$transactions_md5, m$source_hashes$transactions))
      stop("Invalid API collection provenance", call. = FALSE)
  }
  if (!is.null(m$geocoding)) {
    g <- m$geocoding
    fields <- c("complexes", "verified_complexes", "legacy_complexes", "unresolved_complexes")
    if (!is.list(g) || !identical(g$provider, "kakao_local_address") ||
        !identical(g$join_key, "apt_seq") || !identical(m$coordinate_join_key, "apt_seq") ||
        !scalar_text(g$policy) || !scalar_text(g$completed_at_utc) ||
        !identical(g$coordinates_md5, m$source_hashes$coordinates) ||
        !identical(g$transactions_md5, m$source_hashes$transactions) ||
        !all(fields %in% names(g)) || !all(vapply(g[fields], count, logical(1))) ||
        g$complexes != g$verified_complexes + g$legacy_complexes + g$unresolved_complexes)
      stop("Invalid geocoding provenance", call. = FALSE)
  }
  invisible(bundle)
}

load_snapshot <- function(path = file.path("data", "snapshot.rds")) {
  if (!file.exists(path)) stop("Missing data snapshot. Run Rscript scripts/build-data.R from the project root.", call. = FALSE)
  bundle <- readRDS(path)
  validate_snapshot(bundle)
  bundle
}
