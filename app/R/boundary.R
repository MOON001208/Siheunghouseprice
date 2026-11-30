load_city_boundary <- function(path = file.path("data", "siheung-boundary.geojson")) {
  if (!file.exists(path)) stop("Missing city boundary. Run Rscript scripts/build-boundary.R", call. = FALSE)
  geojson <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  if (!identical(geojson$type, "FeatureCollection") || length(geojson$features) != 1L)
    stop("Expected one city boundary feature", call. = FALSE)
  feature <- geojson$features[[1]]
  if (!identical(feature$properties$SIG_CD, "41390") ||
      !identical(feature$properties$SIG_KOR_NM, "시흥시") ||
      !feature$geometry$type %in% c("Polygon", "MultiPolygon"))
    stop("Unexpected city boundary identity or geometry", call. = FALSE)
  polygons <- if (feature$geometry$type == "Polygon") list(feature$geometry$coordinates) else feature$geometry$coordinates
  rings <- unlist(polygons, recursive = FALSE)
  matrices <- lapply(rings, function(ring) do.call(rbind, lapply(ring, unlist)))
  valid <- vapply(matrices, function(x) is.matrix(x) && ncol(x) == 2L && nrow(x) >= 4L &&
    all(is.finite(x)) && all(x[1L, ] == x[nrow(x), ]), logical(1))
  if (!length(valid) || !all(valid)) stop("Invalid city boundary rings", call. = FALSE)
  xy <- do.call(rbind, matrices)
  if (any(xy[, 1] < 126.5 | xy[, 1] > 127 | xy[, 2] < 37.1 | xy[, 2] > 37.7))
    stop("City boundary is not in expected WGS84 coordinates", call. = FALSE)
  list(geojson = geojson, bbox = c(min(xy[, 1]), min(xy[, 2]), max(xy[, 1]), max(xy[, 2])),
       metadata = feature$properties)
}
