if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", "English_United States.utf8"))

source(file.path("app", "R", "data.R"))
source(file.path("app", "R", "boundary.R"))

fail_gate <- function(message) {
  cat("REFRESH_CHECK_FAILED: ", message, "\n", sep = "", file = stderr())
  quit(status = 1L)
}

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2L || length(args) > 4L) {
  fail_gate("Usage: Rscript scripts/check-static-refresh.R <candidate.rds> <registry.json> [boundary.geojson] [report.json]")
}

candidate_path <- args[1L]
registry_path <- args[2L]
boundary_path <- if (length(args) >= 3L && nzchar(args[3L])) args[3L] else file.path("app", "data", "siheung-boundary.geojson")
report_path <- if (length(args) >= 4L && nzchar(args[4L])) args[4L] else NULL

if (!file.exists(candidate_path)) fail_gate("Candidate snapshot RDS does not exist")
if (!file.exists(registry_path)) fail_gate("Coordinate registry JSON does not exist")
if (!file.exists(boundary_path)) fail_gate("Pinned city boundary GeoJSON does not exist")

bundle <- tryCatch(readRDS(candidate_path), error = function(e) fail_gate("Unable to read candidate snapshot RDS"))
tryCatch(validate_snapshot(bundle), error = function(e) fail_gate(paste0("Snapshot validation failed: ", conditionMessage(e))))

m <- bundle$metadata
tx <- bundle$transactions
if (!identical(m$source_type, "molit_api")) fail_gate("Candidate snapshot source_type must be molit_api")
if (!identical(m$coordinate_join_key, "apt_seq")) fail_gate("Candidate snapshot coordinate_join_key must be apt_seq")
if (is.null(m$geocoding)) fail_gate("Candidate snapshot missing geocoding metadata")
if (!all(c("apt_seq", "coordinate_source") %in% names(tx))) fail_gate("Candidate transactions missing apt_seq or coordinate_source")
if (any(!nzchar(trimws(tx$apt_seq)))) fail_gate("Candidate transactions contain blank apt_seq")
if (!identical(as.integer(m$quality$invalid_rows), 0L)) fail_gate(paste0("Candidate contains invalid_rows=", m$quality$invalid_rows))
if (!identical(as.integer(m$quality$outside_envelope), 0L)) fail_gate(paste0("Candidate contains outside_envelope=", m$quality$outside_envelope))

# Unique complex consistency inside candidate snapshot
apts <- tx[!duplicated(tx$apt_seq), c("apt_seq", "apt_id", "lon", "lat", "grid_id", "coordinate_source"), drop = FALSE]
idx <- match(tx$apt_seq, apts$apt_seq)
if (any(tx$apt_id != apts$apt_id[idx] |
        tx$lon != apts$lon[idx] |
        tx$lat != apts$lat[idx] |
        tx$grid_id != apts$grid_id[idx] |
        tx$coordinate_source != apts$coordinate_source[idx])) {
  fail_gate("Inconsistent complex attributes across candidate transactions for the same apt_seq")
}
if (nrow(apts) != length(unique(tx$apt_id))) {
  fail_gate("Candidate apt_seq count does not match unique apt_id count")
}

mapped_meta_count <- as.integer(m$geocoding$verified_complexes) + as.integer(m$geocoding$legacy_complexes)
if (!identical(mapped_meta_count, nrow(apts))) {
  fail_gate(paste0("Mapped complex count mismatch: metadata=", mapped_meta_count, " transactions=", nrow(apts)))
}

# Load and validate pinned city boundary (no dependency on untracked national boundary files)
invisible(tryCatch(load_city_boundary(boundary_path), error = function(e) fail_gate(paste0("Boundary validation failed: ", conditionMessage(e)))))
bnd_wgs84 <- suppressWarnings(sf::st_read(boundary_path, quiet = TRUE))
if (nrow(bnd_wgs84) != 1L) fail_gate("Expected single boundary feature in pinned boundary GeoJSON")
if (is.na(sf::st_crs(bnd_wgs84))) sf::st_crs(bnd_wgs84) <- 4326
bnd_wgs84 <- sf::st_make_valid(bnd_wgs84)
bnd_5179 <- sf::st_make_valid(sf::st_transform(bnd_wgs84, 5179))
bnd_edge_5179 <- sf::st_boundary(bnd_5179)

# 1. Point-in-assigned-grid checks (EPSG:5179 formula + WGS84 and EPSG:5179 polygon containment)
pts_wgs84 <- sf::st_as_sf(apts, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
pts_5179 <- sf::st_transform(pts_wgs84, 5179)
xy_5179 <- sf::st_coordinates(pts_5179)
expected_grid_id <- paste0("g_", floor(xy_5179[, 1] / 500) * 500, "_", floor(xy_5179[, 2] / 500) * 500)
bad_grid_formula <- apts$apt_seq[expected_grid_id != apts$grid_id]
if (length(bad_grid_formula) > 0L) {
  fail_gate(paste0("Grid ID formula mismatch for apt_seq: ", paste(sort(bad_grid_formula), collapse = ", ")))
}

grid_polys_wgs84 <- lapply(apts$grid_id, function(gid) {
  mat <- bundle$grids[[gid]]
  if (is.null(mat)) fail_gate(paste0("Missing grid polygon for grid_id: ", gid))
  if (!all(mat[1L, ] == mat[nrow(mat), ])) mat <- rbind(mat, mat[1L, , drop = FALSE])
  sf::st_polygon(list(mat))
})
grid_sfc_wgs84 <- sf::st_sfc(grid_polys_wgs84, crs = 4326)
grid_sfc_5179 <- sf::st_transform(grid_sfc_wgs84, 5179)

in_grid_wgs84 <- vapply(seq_len(nrow(apts)), function(i) {
  length(sf::st_covered_by(pts_wgs84[i, ], grid_sfc_wgs84[i])[[1L]]) > 0L
}, logical(1))
in_grid_5179 <- vapply(seq_len(nrow(apts)), function(i) {
  length(sf::st_covered_by(pts_5179[i, ], grid_sfc_5179[i])[[1L]]) > 0L
}, logical(1))

bad_grid_poly <- apts$apt_seq[!(in_grid_wgs84 & in_grid_5179)]
if (length(bad_grid_poly) > 0L) {
  fail_gate(paste0("Mapped apartment outside assigned grid polygon: ", paste(sort(bad_grid_poly), collapse = ", ")))
}

# 2. Point-in-city-boundary checks (both WGS84/s2 and EPSG:5179 against pinned boundary)
in_city_wgs84 <- lengths(sf::st_covered_by(pts_wgs84, bnd_wgs84)) > 0L
in_city_5179 <- lengths(sf::st_covered_by(pts_5179, bnd_5179)) > 0L
outside_city <- apts$apt_seq[!(in_city_wgs84 & in_city_5179)]
if (length(outside_city) > 0L) {
  fail_gate(paste0("Mapped apartment outside pinned Siheung city boundary: ", paste(sort(outside_city), collapse = ", ")))
}

# 3. Registry preservation, coverage regression, and 5m near-edge guard for NEW complexes
registry <- tryCatch(jsonlite::fromJSON(registry_path, simplifyVector = FALSE),
                     error = function(e) fail_gate("Unable to parse coordinate registry JSON"))
if (!is.list(registry$entries) || !length(registry$entries)) {
  fail_gate("Coordinate registry entries are missing or empty")
}

entry_names <- names(registry$entries)
statuses <- vapply(registry$entries, function(x) as.character(x$status %||% ""), character(1))
reg_mapped_seqs <- entry_names[statuses == "mapped"]
reg_unresolved_seqs <- entry_names[statuses == "known_historical_unresolved"]

# Coverage regression guard: never silently lose baseline mapped complexes
missing_baseline <- sort(setdiff(reg_mapped_seqs, apts$apt_seq))
if (length(missing_baseline) > 0L) {
  fail_gate(paste0(
    "Coverage regression: ", length(missing_baseline),
    " previously mapped complex(es) missing from candidate; manual review required: ",
    paste(missing_baseline, collapse = ", ")
  ))
}

# Unresolved count guard: cannot exceed known historical unresolved registry entries
if (as.integer(m$geocoding$unresolved_complexes) > length(reg_unresolved_seqs)) {
  fail_gate(paste0(
    "Unexpected unresolved complexes in candidate: unresolved=",
    m$geocoding$unresolved_complexes, " known_historical_unresolved=", length(reg_unresolved_seqs)
  ))
}

# Exact preservation check for all previously mapped entries
coord_tol <- 1e-12
drift_msgs <- character(0)
for (seq_id in intersect(apts$apt_seq, reg_mapped_seqs)) {
  row_i <- match(seq_id, apts$apt_seq)
  reg <- registry$entries[[seq_id]]
  reg_lon <- as.numeric(reg$coord_x)
  reg_lat <- as.numeric(reg$coord_y)
  if (!is.finite(reg_lon) || !is.finite(reg_lat) ||
      abs(apts$lon[row_i] - reg_lon) > coord_tol ||
      abs(apts$lat[row_i] - reg_lat) > coord_tol) {
    drift_msgs <- c(drift_msgs, paste0(seq_id, "(coord_changed)"))
  } else if (!identical(apts$coordinate_source[row_i], as.character(reg$coordinate_source))) {
    drift_msgs <- c(drift_msgs, paste0(seq_id, "(source_changed:", reg$coordinate_source, "->", apts$coordinate_source[row_i], ")"))
  } else if (!identical(apts$apt_id[row_i], as.character(reg$juso_jibun))) {
    drift_msgs <- c(drift_msgs, paste0(seq_id, "(address_changed)"))
  }
}
if (length(drift_msgs) > 0L) {
  fail_gate(paste0("Previously approved complex changed unexpectedly: ", paste(sort(drift_msgs), collapse = ", ")))
}

# Ensure known historical unresolved entries were not silently mapped without review
unexpected_promoted <- sort(intersect(apts$apt_seq, reg_unresolved_seqs))
if (length(unexpected_promoted) > 0L) {
  fail_gate(paste0("Known historical unresolved complex unexpectedly mapped without manual review: ",
                   paste(unexpected_promoted, collapse = ", ")))
}

# Distance to pinned boundary edge (EPSG:5179 meters)
all_edge_dist_m <- as.numeric(sf::st_distance(pts_5179, bnd_edge_5179))
new_seqs <- sort(setdiff(apts$apt_seq, reg_mapped_seqs))
near_edge_threshold_m <- 5.0
near_edge_msgs <- character(0)
min_new_edge_m <- NULL

if (length(new_seqs) > 0L) {
  new_idx <- match(new_seqs, apts$apt_seq)
  new_dists <- all_edge_dist_m[new_idx]
  min_new_edge_m <- min(new_dists)
  for (k in seq_along(new_seqs)) {
    if (!is.finite(new_dists[k]) || new_dists[k] <= near_edge_threshold_m) {
      near_edge_msgs <- c(near_edge_msgs, sprintf("%s(%.2fm)", new_seqs[k], new_dists[k]))
    }
  }
  if (length(near_edge_msgs) > 0L) {
    fail_gate(paste0(
      "New complex within ", sprintf("%.1fm", near_edge_threshold_m),
      " of simplified city boundary; raw-boundary review required: ",
      paste(near_edge_msgs, collapse = ", ")
    ))
  }
}

report <- list(
  status = "ok",
  checked_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  boundary_file = basename(boundary_path),
  near_edge_threshold_m = near_edge_threshold_m,
  candidate_transactions = nrow(tx),
  candidate_apartments = nrow(apts),
  candidate_grids = length(bundle$grids),
  baseline_mapped_count = length(reg_mapped_seqs),
  preserved_mapped_count = length(intersect(apts$apt_seq, reg_mapped_seqs)),
  new_mapped_count = length(new_seqs),
  new_mapped_apt_seqs = as.list(new_seqs),
  known_historical_unresolved_count = length(reg_unresolved_seqs),
  candidate_unresolved_count = as.integer(m$geocoding$unresolved_complexes),
  min_all_edge_distance_m = round(min(all_edge_dist_m), 3),
  min_new_edge_distance_m = if (is.null(min_new_edge_m)) NULL else round(min_new_edge_m, 3),
  checks_passed = list(
    "validate_snapshot",
    "point_in_assigned_grid_formula_and_polygons",
    "point_in_pinned_city_boundary",
    "baseline_coverage_preserved",
    "approved_coordinates_and_sources_unchanged",
    "new_complex_5m_boundary_edge_guard"
  )
)

if (!is.null(report_path)) {
  dir.create(dirname(report_path), recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(report, report_path, auto_unbox = TRUE, pretty = TRUE, null = "null")
}

cat(sprintf(
  "CHECK_OK apartments=%d preserved=%d new=%d grids=%d min_edge_m=%.2f\n",
  report$candidate_apartments,
  report$preserved_mapped_count,
  report$new_mapped_count,
  report$candidate_grids,
  report$min_all_edge_distance_m
))
