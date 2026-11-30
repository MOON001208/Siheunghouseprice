coordinate_index <- function(raw, geo) {
  if (all(c("apt_seq") %in% names(raw)) && "apt_seq" %in% names(geo)) {
    raw_ids <- as.character(raw$apt_seq)
    geo_ids <- as.character(geo$apt_seq)
    if (anyNA(raw_ids) || any(!nzchar(trimws(raw_ids))) || anyNA(geo_ids) ||
        any(!nzchar(trimws(geo_ids))) || anyDuplicated(geo_ids))
      stop("Coordinates require unique non-empty apt_seq identifiers", call. = FALSE)
    return(list(index = match(raw_ids, geo_ids), key = "apt_seq"))
  }
  list(index = match(raw$juso_jibun, geo[["price_juso.juso_jibun"]]), key = "juso_jibun")
}

build_snapshot <- function(transaction_path, coordinate_path, as_of_date = Sys.Date()) {
  raw <- utils::read.csv(transaction_path, fileEncoding = "UTF-8", check.names = FALSE, stringsAsFactors = FALSE,
                         colClasses = c(jibun = "character"))
  geo <- utils::read.csv(coordinate_path, fileEncoding = "UTF-8", check.names = FALSE, stringsAsFactors = FALSE)
  require_columns(raw, c("ymd", "dong_nm", "apt_nm", "jibun", "juso_jibun", "price", "area", "floor", "con_year"), "Transactions")
  require_columns(geo, c("price_juso.juso_jibun", "coord_x", "coord_y"), "Coordinates")
  if (anyNA(geo[["price_juso.juso_jibun"]]) || anyDuplicated(geo[["price_juso.juso_jibun"]]))
    stop("Coordinates must have one non-missing row per address", call. = FALSE)
  collection <- NULL
  sidecar <- sub("\\.csv$", ".metadata.json", transaction_path)
  if (identical(sidecar, transaction_path)) stop("Transaction input must end in .csv")
  api_columns <- c("apt_seq", "api_cdeal_type", "api_cdeal_day")
  if (file.exists(sidecar)) {
    collection <- jsonlite::fromJSON(sidecar, simplifyVector = FALSE)
    if (!identical(collection$status, "complete") || !identical(collection$api_name, "RTMSDataSvcAptTradeDev") ||
        !identical(collection$lawd_cd, "41390") || !is.numeric(collection$active_rows) ||
        collection$active_rows != nrow(raw) ||
        !identical(collection$transactions_md5, unname(tools::md5sum(transaction_path))))
      stop("API collection provenance does not match input CSV", call. = FALSE)
    require_columns(raw, api_columns, "API transactions")
    cancelled <- (!is.na(raw$api_cdeal_type) & trimws(raw$api_cdeal_type) %in% c("O", "Y", "1", "TRUE")) |
      (!is.na(raw$api_cdeal_day) & !trimws(raw$api_cdeal_day) %in% c("", "-", "null"))
    if (any(cancelled)) stop("Cancelled transactions remain in API input", call. = FALSE)
  } else if (any(api_columns %in% names(raw))) {
    stop("API input requires its completed .metadata.json provenance sidecar", call. = FALSE)
  }
  joined <- coordinate_index(raw, geo)
  index <- joined$index
  geocoding <- NULL
  coordinate_sidecar <- sub("\\.csv$", ".metadata.json", coordinate_path)
  if (!identical(coordinate_sidecar, coordinate_path) && file.exists(coordinate_sidecar)) {
    audit <- jsonlite::fromJSON(coordinate_sidecar, simplifyVector = FALSE)
    fields <- c("complexes", "verified_complexes", "legacy_complexes", "unresolved_complexes")
    count <- function(x) is.numeric(x) && length(x) == 1L && !is.na(x) && is.finite(x) && x >= 0 && x == floor(x)
    if (!is.list(audit) || !is.list(audit$source) || !all(fields %in% names(audit)) ||
        !all(vapply(audit[fields], count, logical(1))) ||
        !is.character(audit$source$policy) || length(audit$source$policy) != 1L || !nzchar(audit$source$policy) ||
        !identical(audit$status, "complete") || !identical(audit$provider, "kakao_local_address") ||
        !identical(audit$coordinates_md5, unname(tools::md5sum(coordinate_path))) ||
        !identical(audit$source$transactions_md5, unname(tools::md5sum(transaction_path))) ||
        !identical(joined$key, "apt_seq") || audit$complexes != nrow(geo) ||
        audit$complexes != audit$verified_complexes + audit$legacy_complexes + audit$unresolved_complexes)
      stop("Geocoding provenance does not match coordinates and transactions", call. = FALSE)
    geocoding <- list(provider = audit$provider, completed_at_utc = audit$completed_at_utc,
      policy = audit$source$policy, coordinates_md5 = audit$coordinates_md5,
      transactions_md5 = audit$source$transactions_md5, complexes = audit$complexes,
      verified_complexes = audit$verified_complexes, legacy_complexes = audit$legacy_complexes,
      unresolved_complexes = audit$unresolved_complexes, reviewed_complexes = audit$reviewed_complexes,
      historical_complexes = audit$historical_complexes, review = audit$review, join_key = joined$key)
  }
  dates <- as.Date(raw$ymd, format = "%Y-%m-%d")
  numeric_columns <- c("price", "area", "floor", "con_year")
  if (!all(vapply(raw[numeric_columns], is.numeric, logical(1))) ||
      !is.numeric(geo$coord_x) || !is.numeric(geo$coord_y)) stop("Unexpected numeric column types", call. = FALSE)
  valid <- stats::complete.cases(raw[c("dong_nm", "apt_nm", "jibun", "juso_jibun", numeric_columns)]) &
    !is.na(dates) & dates <= as_of_date & dates >= as.Date("1900-01-01") &
    is.finite(raw$price) & raw$price > 0 & is.finite(raw$area) & raw$area > 0 &
    is.finite(raw$floor) & is.finite(raw$con_year) & raw$con_year >= 1900 &
    raw$con_year <= as.integer(format(as_of_date, "%Y")) + 1L &
    nzchar(trimws(raw$dong_nm)) & nzchar(trimws(raw$apt_nm)) & nzchar(trimws(raw$jibun)) & nzchar(trimws(raw$juso_jibun))
  valid[is.na(valid)] <- FALSE
  lon <- geo$coord_x[index]
  lat <- geo$coord_y[index]
  # Coarse plausibility screen, NOT a municipal-boundary test. See runbook.
  mapped <- is.finite(lon) & is.finite(lat)
  in_bounds <- mapped & lon >= 126.65 & lon <= 126.90 & lat >= 37.28 & lat <= 37.50
  keep <- valid & in_bounds
  if (!any(keep)) stop("No usable mapped transactions", call. = FALSE)
  data <- data.frame(transaction_id = which(keep), apt_id = raw$juso_jibun[keep],
                     date = dates[keep], dong_nm = raw$dong_nm[keep], apt_nm = raw$apt_nm[keep], jibun = raw$jibun[keep],
                     price = raw$price[keep], area = raw$area[keep], floor = raw$floor[keep],
                     con_year = raw$con_year[keep], lon = lon[keep], lat = lat[keep], stringsAsFactors = FALSE)
  data$py <- data$price / (data$area / sqm_per_pyeong)
  if ("apt_seq" %in% names(raw)) data$apt_seq <- ifelse(is.na(raw$apt_seq[keep]), "", as.character(raw$apt_seq[keep]))
  if ("coordinate_source" %in% names(geo)) data$coordinate_source <- as.character(geo$coordinate_source[index[keep]])
  # Transform apartments once, rather than tens of thousands of transactions.
  apartments <- data[!duplicated(data$apt_id), c("apt_id", "lon", "lat")]
  points <- sf::st_as_sf(apartments, coords = c("lon", "lat"), crs = 4326)
  xy <- sf::st_coordinates(sf::st_transform(points, 5179))
  east <- floor(xy[, 1] / 500) * 500
  north <- floor(xy[, 2] / 500) * 500
  apartments$grid_id <- paste0("g_", east, "_", north)
  data$grid_id <- apartments$grid_id[match(data$apt_id, apartments$apt_id)]
  unique_grid <- !duplicated(apartments$grid_id)
  polygons <- lapply(which(unique_grid), function(i) {
    x <- east[i]; y <- north[i]
    sf::st_polygon(list(matrix(c(x, y, x + 500, y, x + 500, y + 500, x, y + 500, x, y), ncol = 2, byrow = TRUE)))
  })
  shapes <- sf::st_transform(sf::st_sfc(polygons, crs = 5179), 4326)
  grids <- setNames(lapply(shapes, function(x) unclass(x)[[1]]), apartments$grid_id[unique_grid])
  metadata <- list(
    generated_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    date_min = as.character(min(data$date)), date_max = as.character(max(data$date)),
    source = if (is.null(collection)) "Local historical transaction CSV and address geocoding CSV" else
      if (!is.null(geocoding)) "MOLIT apartment sale API, legacy coordinates and verified Kakao address recovery" else
        "MOLIT apartment sale API and existing address coordinate cache",
    source_type = if (is.null(collection)) "legacy_csv" else "molit_api",
    collection = collection, geocoding = geocoding, coordinate_join_key = joined$key, build_as_of_date = as.character(as_of_date),
    source_hashes = as.list(setNames(unname(tools::md5sum(c(transaction_path, coordinate_path))),
                                    c("transactions", "coordinates"))),
    coordinate_screen = "126.65..126.90 E, 37.28..37.50 N; coarse envelope, not official boundary",
    grid_crs = "EPSG:5179", grid_size_m = 500, price_unit = "KRW 10,000", sqm_per_pyeong = sqm_per_pyeong,
    quality = list(source_rows = nrow(raw), invalid_rows = sum(!valid),
                   missing_coordinates = sum(valid & !mapped),
                   outside_envelope = sum(valid & mapped & !in_bounds),
                   included_rows = nrow(data), apartments = nrow(apartments),
                   duplicate_source_rows_raw = sum(duplicated(raw)),
                   duplicate_source_rows_retained = sum(duplicated(raw[keep, , drop = FALSE]))))
  bundle <- list(schema_version = snapshot_schema_version, transactions = data, grids = grids, metadata = metadata)
  validate_snapshot(bundle)
  bundle
}
