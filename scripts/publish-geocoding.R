# Publish only a validated local snapshot. This does not deploy to shinyapps.io.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", "English_United States.utf8"))
source("app/R/data.R", encoding = "UTF-8")
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 3L) stop("Usage: Rscript scripts/publish-geocoding.R coordinate-run candidate.rds geometry-validation.json")
geo_root <- normalizePath("data/geocoding", winslash = "/", mustWork = TRUE)
run <- normalizePath(args[1], winslash = "/", mustWork = TRUE)
if (!startsWith(run, paste0(geo_root, "/"))) stop("Coordinate run must stay inside data/geocoding")
candidate <- normalizePath(args[2], winslash = "/", mustWork = TRUE)
bundle <- load_snapshot(candidate)
audit <- jsonlite::fromJSON(file.path(run, "coordinates.metadata.json"), simplifyVector = FALSE)
check <- jsonlite::fromJSON(args[3], simplifyVector = FALSE)
coordinate_md5 <- unname(tools::md5sum(file.path(run, "coordinates.csv")))
snapshot_md5 <- unname(tools::md5sum(candidate))
if (is.null(bundle$metadata$geocoding) || !identical(audit$provider, "kakao_local_address") ||
    !identical(audit$status, "complete") || !identical(audit$coordinates_md5, coordinate_md5) ||
    !identical(bundle$metadata$source_hashes$coordinates, coordinate_md5) ||
    !identical(audit$source$transactions_md5, bundle$metadata$source_hashes$transactions) ||
    !identical(check$status, "passed") || !identical(check$snapshot_md5, snapshot_md5) ||
    !identical(check$coordinates_md5, coordinate_md5) ||
    !identical(check$boundary_md5, unname(tools::md5sum("app/data/siheung-boundary.geojson"))) ||
    any(vapply(check[c("grid_errors", "outside_simplified_city", "outside_raw_city")], function(x) !identical(as.numeric(x), 0), logical(1))))
  stop("Candidate lacks matching successful spatial validation")
api <- jsonlite::fromJSON("data/api/current.json")
transaction_path <- file.path("data/api", api$run_directory, "transactions.csv")
if (!identical(unname(tools::md5sum(transaction_path)), bundle$metadata$source_hashes$transactions) ||
    !identical(api$transactions_md5, bundle$metadata$source_hashes$transactions)) stop("Candidate is stale relative to current API source")
backup <- file.path("artifacts/backups", paste0("before-coordinate-publish-", format(Sys.time(), "%Y%m%dT%H%M%S", tz = "UTC")))
dir.create(backup, recursive = TRUE, showWarnings = FALSE)
for (name in c("snapshot.rds", "snapshot.json")) {
  path <- file.path("app/data", name)
  if (file.exists(path)) fs::file_copy(path, file.path(backup, name), overwrite = FALSE)
}
pointer <- "data/geocoding/current.json"
if (file.exists(pointer)) fs::file_copy(pointer, file.path(backup, "coordinate-pointer.json"), overwrite = FALSE)
stage <- tempfile("snapshot-", tmpdir = "app/data", fileext = ".rds")
fs::file_copy(candidate, stage)
validate_snapshot(readRDS(stage))
if (!identical(unname(tools::md5sum(stage)), snapshot_md5)) stop("Candidate copy checksum mismatch")
metadata_stage <- tempfile("metadata-", tmpdir = "app/data", fileext = ".json")
jsonlite::write_json(bundle$metadata, metadata_stage, auto_unbox = TRUE, pretty = TRUE, digits = NA)
fs::file_move(stage, "app/data/snapshot.rds")
fs::file_move(metadata_stage, "app/data/snapshot.json")
pointer_stage <- tempfile("coordinate-pointer-", tmpdir = "data/geocoding", fileext = ".json")
jsonlite::write_json(list(run_directory = substring(run, nchar(geo_root) + 2L),
  coordinates_md5 = coordinate_md5, transactions_md5 = bundle$metadata$source_hashes$transactions,
  completed_at_utc = audit$completed_at_utc), pointer_stage, auto_unbox = TRUE, pretty = TRUE)
fs::file_move(pointer_stage, pointer)
jsonlite::write_json(list(published_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  snapshot_md5 = snapshot_md5, coordinates_md5 = coordinate_md5, backup_directory = backup,
  rows = nrow(bundle$transactions), apartments = bundle$metadata$quality$apartments),
  file.path(run, "publication.json"), auto_unbox = TRUE, pretty = TRUE)
cat("Published local snapshot:", nrow(bundle$transactions), "rows;", bundle$metadata$quality$apartments,
    "apartments. Backup:", backup, "\n")
