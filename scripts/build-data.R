# Run from the repository root. Use --vanilla for an audit of the system library.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", "English_United States.utf8"))
source("app/R/data.R", encoding = "UTF-8")
source("scripts/build-functions.R", encoding = "UTF-8")
args <- commandArgs(trailingOnly = TRUE)
if (length(args) && length(args) != 3L) stop("Usage: Rscript scripts/build-data.R [transactions.csv coordinates.csv output.rds]")
paths <- if (length(args)) args else c("price_last.csv", "\uc544\ud30c\ud2b8\uc704\ub3c4\uacbd\ub3c4\ud560\ub2f9.csv", "app/data/snapshot.rds")
if (!length(args) && file.exists("data/api/current.json")) {
  current <- jsonlite::fromJSON("data/api/current.json")
  api_root <- normalizePath("data/api", winslash = "/", mustWork = TRUE)
  candidate <- normalizePath(file.path(api_root, current$run_directory, "transactions.csv"), winslash = "/", mustWork = TRUE)
  if (!startsWith(candidate, paste0(api_root, "/")) ||
      !identical(unname(tools::md5sum(candidate)), current$transactions_md5))
    stop("Current API collection pointer is outside its directory or checksum does not match")
  paths[1] <- candidate
}
if (!length(args) && file.exists("data/geocoding/current.json")) {
  current <- jsonlite::fromJSON("data/geocoding/current.json")
  geo_root <- normalizePath("data/geocoding", winslash = "/", mustWork = TRUE)
  candidate <- normalizePath(file.path(geo_root, current$run_directory, "coordinates.csv"), winslash = "/", mustWork = TRUE)
  if (!startsWith(candidate, paste0(geo_root, "/")) ||
      !identical(unname(tools::md5sum(candidate)), current$coordinates_md5) ||
      !identical(unname(tools::md5sum(paths[1])), current$transactions_md5))
    stop("Current coordinate pointer is outside its directory or does not match source checksums")
  paths[2] <- candidate
}
if (!grepl("\\.rds$", paths[3])) stop("Output path must end in .rds")
bundle <- build_snapshot(paths[1], paths[2])
dir.create(dirname(paths[3]), recursive = TRUE, showWarnings = FALSE)
stage <- tempfile("snapshot-", tmpdir = dirname(paths[3]), fileext = ".rds")
saveRDS(bundle, stage, version = 3, compress = "xz")
validate_snapshot(readRDS(stage))
fs::file_move(stage, paths[3])
metadata_stage <- tempfile("metadata-", tmpdir = dirname(paths[3]), fileext = ".json")
jsonlite::write_json(bundle$metadata, metadata_stage, pretty = TRUE, auto_unbox = TRUE, digits = NA)
fs::file_move(metadata_stage, sub("\\.rds$", ".json", paths[3]))
cat("Prepared", nrow(bundle$transactions), "transactions;", length(bundle$grids), "grids\n")
print(bundle$metadata$quality)
