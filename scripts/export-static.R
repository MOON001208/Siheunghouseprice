#!/usr/bin/env Rscript
# Export a validated v2 Shiny snapshot (.rds) into compact static JSON assets
# plus manifest.json and boundary files. Zero external API calls.

if (.Platform$OS.type == "windows") {
  invisible(Sys.setlocale("LC_CTYPE", "English_United States.utf8"))
}

source(file.path("app", "R", "data.R"), local = TRUE, encoding = "UTF-8")
source(file.path("app", "R", "boundary.R"), local = TRUE, encoding = "UTF-8")

args <- commandArgs(trailingOnly = TRUE)
snapshot_path <- if (length(args) >= 1L && nzchar(args[1L])) args[1L] else file.path("app", "data", "snapshot.rds")
out_dir <- if (length(args) >= 2L && nzchar(args[2L])) args[2L] else file.path("static", "data")
boundary_src <- file.path("app", "data", "siheung-boundary.geojson")
boundary_doc_src <- file.path("app", "data", "BOUNDARY_SOURCE.md")

if (!file.exists(snapshot_path)) stop("Missing snapshot file: ", snapshot_path, call. = FALSE)
if (!file.exists(boundary_src)) stop("Missing boundary file: ", boundary_src, call. = FALSE)
if (!file.exists(boundary_doc_src)) stop("Missing boundary attribution file: ", boundary_doc_src, call. = FALSE)

bundle <- load_snapshot(snapshot_path)
boundary <- load_city_boundary(boundary_src)
d <- bundle$transactions
m <- bundle$metadata

dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# Build deterministic apartment catalog ordered by (dong_nm, apt_nm, jibun, apt_id),
# taking each apartment's latest attributes to match app/R/server.R latest_apartments().
ord_latest <- order(d$date, seq_len(nrow(d)), decreasing = TRUE)
d_latest <- d[ord_latest, , drop = FALSE]
apts <- d_latest[!duplicated(d_latest$apt_id), , drop = FALSE]
apts <- apts[order(apts$dong_nm, apts$apt_nm, apts$jibun, apts$apt_id), , drop = FALSE]
rownames(apts) <- NULL

apt_index_0 <- match(d$apt_id, apts$apt_id) - 1L
if (anyNA(apt_index_0)) stop("Failed to map transaction rows to apartment index", call. = FALSE)

apt_seq_vec <- if ("apt_seq" %in% names(apts)) as.character(apts$apt_seq) else rep("", nrow(apts))
apt_seq_vec[is.na(apt_seq_vec)] <- ""
apt_source_vec <- if ("coordinate_source" %in% names(apts)) as.character(apts$coordinate_source) else rep("legacy_cache", nrow(apts))
apt_source_vec[is.na(apt_source_vec) | !nzchar(apt_source_vec)] <- "legacy_cache"

apartments_list <- lapply(seq_len(nrow(apts)), function(i) {
  list(
    id = as.character(apts$apt_id[i]),
    seq = apt_seq_vec[i],
    name = as.character(apts$apt_nm[i]),
    dong = as.character(apts$dong_nm[i]),
    jibun = as.character(apts$jibun[i]),
    year = as.integer(apts$con_year[i]),
    lon = as.numeric(apts$lon[i]),
    lat = as.numeric(apts$lat[i]),
    gridId = as.character(apts$grid_id[i]),
    source = apt_source_vec[i]
  )
})

# Grids sorted deterministically by id; ring = [[lng, lat], ...]
grid_ids <- sort(names(bundle$grids))
grids_list <- lapply(grid_ids, function(gid) {
  mat <- bundle$grids[[gid]]
  ring <- lapply(seq_len(nrow(mat)), function(r) c(as.numeric(mat[r, 1L]), as.numeric(mat[r, 2L])))
  list(id = gid, ring = ring)
})

# Public metadata only (no local filesystem paths, no credentials, no bulky monthly path maps)
public_collection <- NULL
if (is.list(m$collection)) {
  keep_col <- intersect(
    c("status", "api_name", "lawd_cd", "requested_start", "requested_end",
      "started_at_utc", "completed_at_utc", "current_month_provisional",
      "cancellation_policy", "source_total_rows", "cancelled_rows", "active_rows",
      "transactions_md5", "transactions_sha256", "data_date_min", "data_date_max"),
    names(m$collection)
  )
  public_collection <- m$collection[keep_col]
}

public_geocoding <- NULL
if (is.list(m$geocoding)) {
  keep_geo <- intersect(
    c("provider", "completed_at_utc", "policy", "coordinates_md5", "transactions_md5",
      "complexes", "verified_complexes", "legacy_complexes", "unresolved_complexes",
      "reviewed_complexes", "historical_complexes", "join_key"),
    names(m$geocoding)
  )
  public_geocoding <- m$geocoding[keep_geo]
  if (is.list(m$geocoding$review)) {
    keep_rev <- intersect(c("policy", "approvals", "file_sha256", "evidence_sha256"), names(m$geocoding$review))
    public_geocoding$review <- m$geocoding$review[keep_rev]
  }
}

public_metadata <- list(
  generated_at_utc = m$generated_at_utc,
  date_min = m$date_min,
  date_max = m$date_max,
  source = m$source,
  source_type = m$source_type,
  build_as_of_date = m$build_as_of_date,
  coordinate_join_key = if (!is.null(m$coordinate_join_key)) m$coordinate_join_key else "juso_jibun",
  coordinate_screen = m$coordinate_screen,
  grid_crs = m$grid_crs,
  grid_size_m = m$grid_size_m,
  price_unit = m$price_unit,
  sqm_per_pyeong = m$sqm_per_pyeong,
  snapshot_rds_md5 = unname(tools::md5sum(snapshot_path)),
  source_hashes = m$source_hashes,
  quality = m$quality
)
if (!is.null(public_collection)) public_metadata$collection <- public_collection
if (!is.null(public_geocoding)) public_metadata$geocoding <- public_geocoding

# Fast vectorized serialization for rows preserving full IEEE-754 numeric precision
# Tuple: [apartmentIndex, dateISO, area, floor, price, py, con_year]
date_iso <- format(d$date, "%Y-%m-%d")
row_lines <- sprintf(
  "[%d,\"%s\",%.17g,%d,%.17g,%.17g,%d]",
  apt_index_0,
  date_iso,
  as.numeric(d$area),
  as.integer(d$floor),
  as.numeric(d$price),
  as.numeric(d$py),
  as.integer(d$con_year)
)

meta_json <- jsonlite::toJSON(public_metadata, auto_unbox = TRUE, digits = NA, null = "null")
apts_json <- jsonlite::toJSON(apartments_list, auto_unbox = TRUE, digits = NA, null = "null")
grids_json <- jsonlite::toJSON(grids_list, auto_unbox = TRUE, digits = NA, null = "null")

payload_parts <- c(
  "{\"schemaVersion\":1,\"metadata\":", as.character(meta_json),
  ",\"apartments\":", as.character(apts_json),
  ",\"grids\":", as.character(grids_json),
  ",\"rows\":[", paste(row_lines, collapse = ","), "]}\n"
)
payload_text <- paste0(payload_parts, collapse = "")

write_utf8_atomic <- function(text, dest_path) {
  tmp <- tempfile(pattern = paste0(basename(dest_path), "."), tmpdir = dirname(dest_path))
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  raw_bytes <- charToRaw(enc2utf8(text))
  con <- file(tmp, open = "wb")
  writeBin(raw_bytes, con)
  close(con)
  if (!file.rename(tmp, dest_path)) {
    if (!file.copy(tmp, dest_path, overwrite = TRUE)) stop("Failed to write ", dest_path, call. = FALSE)
    unlink(tmp)
  }
}

# Write snapshot to temp file, compute content MD5, rename to snapshot.<MD5>.json
tmp_snap <- tempfile(pattern = "snapshot.tmp.", tmpdir = out_dir)
on.exit(if (file.exists(tmp_snap)) unlink(tmp_snap), add = TRUE)
raw_snap <- charToRaw(enc2utf8(payload_text))
con <- file(tmp_snap, open = "wb")
writeBin(raw_snap, con)
close(con)

snap_md5 <- unname(tools::md5sum(tmp_snap))
snap_filename <- sprintf("snapshot.%s.json", snap_md5)
snap_dest <- file.path(out_dir, snap_filename)
if (!file.rename(tmp_snap, snap_dest)) {
  if (!file.copy(tmp_snap, snap_dest, overwrite = TRUE)) stop("Failed to write ", snap_dest, call. = FALSE)
  unlink(tmp_snap)
}

# Remove stale hash-named snapshots in out_dir so only the current snapshot file remains
old_snaps <- list.files(out_dir, pattern = "^snapshot\\.[a-f0-9]{32}\\.json$", full.names = TRUE)
stale_snaps <- old_snaps[normalizePath(old_snaps, winslash = "/", mustWork = FALSE) !=
                           normalizePath(snap_dest, winslash = "/", mustWork = FALSE)]
if (length(stale_snaps)) unlink(stale_snaps)

# Copy boundary.geojson and BOUNDARY_SOURCE.md and verify checksums
boundary_dest <- file.path(out_dir, "boundary.geojson")
boundary_doc_dest <- file.path(out_dir, "BOUNDARY_SOURCE.md")
if (!file.copy(boundary_src, boundary_dest, overwrite = TRUE)) stop("Failed to copy boundary.geojson", call. = FALSE)
if (!file.copy(boundary_doc_src, boundary_doc_dest, overwrite = TRUE)) stop("Failed to copy BOUNDARY_SOURCE.md", call. = FALSE)

if (!identical(unname(tools::md5sum(boundary_src)), unname(tools::md5sum(boundary_dest)))) {
  stop("Boundary GeoJSON checksum mismatch after copy", call. = FALSE)
}
if (!identical(unname(tools::md5sum(boundary_doc_src)), unname(tools::md5sum(boundary_doc_dest)))) {
  stop("BOUNDARY_SOURCE.md checksum mismatch after copy", call. = FALSE)
}

# Offline validation of exported snapshot JSON before publishing manifest.json
if (!identical(unname(tools::md5sum(snap_dest)), snap_md5)) {
  stop("Exported snapshot MD5 verification failed", call. = FALSE)
}
parsed_check <- jsonlite::fromJSON(snap_dest, simplifyVector = FALSE)
if (!identical(parsed_check$schemaVersion, 1L) ||
    length(parsed_check$apartments) != nrow(apts) ||
    length(parsed_check$grids) != length(grid_ids) ||
    length(parsed_check$rows) != nrow(d)) {
  stop("Exported snapshot JSON structural verification failed", call. = FALSE)
}

# Publish manifest.json LAST
manifest <- list(
  file = snap_filename,
  rows = nrow(d),
  apartments = nrow(apts),
  grids = length(grid_ids),
  dateMin = as.character(min(d$date)),
  dateMax = as.character(max(d$date)),
  builtMin = as.integer(min(d$con_year)),
  builtMax = as.integer(max(d$con_year)),
  areaMin = as.integer(floor(min(d$area))),
  areaMax = as.integer(ceiling(max(d$area))),
  updatedAt = as.character(m$generated_at_utc),
  source = as.character(m$source),
  missingCoordinates = as.integer(m$quality$missing_coordinates),
  sourceRows = as.integer(m$quality$source_rows),
  boundaryFile = "boundary.geojson"
)
manifest_json <- paste0(jsonlite::toJSON(manifest, auto_unbox = TRUE, pretty = TRUE, digits = NA), "\n")
manifest_dest <- file.path(out_dir, "manifest.json")
write_utf8_atomic(manifest_json, manifest_dest)

cat(sprintf(
  "Exported %s (%d rows, %d apartments, %d grids, %.2f MB) + manifest.json + boundary.geojson to %s\n",
  snap_filename, nrow(d), nrow(apts), length(grid_ids),
  file.info(snap_dest)$size / (1024 * 1024), out_dir
))
