# Offline validation before publishing a coordinate-recovery snapshot.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", "English_United States.utf8"))
source("app/R/data.R", encoding = "UTF-8")
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 3L) stop("Usage: Rscript scripts/check-spatial.R [candidate.rds output.json baseline.rds]")
snapshot <- if (length(args)) args[1] else "artifacts/coordinate-recovery/candidate.rds"
output <- if (length(args) >= 2L) args[2] else "artifacts/coordinate-recovery/geometry-validation.json"
baseline <- if (length(args) == 3L) args[3] else "app/data/snapshot.rds"
candidate <- load_snapshot(snapshot)
old <- load_snapshot(baseline)
d <- candidate$transactions
apartments <- d[!duplicated(d$apt_id), ]
points <- sf::st_as_sf(apartments, coords = c("lon", "lat"), crs = 4326)
grids <- sf::st_sfc(lapply(candidate$grids, function(x) sf::st_polygon(list(x))), crs = 4326)
inside_grid <- sf::st_covered_by(points, grids)
assigned <- match(apartments$grid_id, names(candidate$grids))
grid_errors <- which(!vapply(seq_len(nrow(apartments)), function(i) assigned[i] %in% inside_grid[[i]], logical(1)))
boundary_path <- "app/data/siheung-boundary.geojson"
boundary <- sf::st_read(boundary_path, quiet = TRUE)
inside_city <- lengths(sf::st_covered_by(points, boundary)) > 0
raw_path <- "artifacts/boundary-source/korea-20261001.geojson"
if (!file.exists(raw_path) || !identical(unname(tools::md5sum(raw_path)), "9f5d4fb791bd6bba2bca03c87828354e"))
  stop("Missing or modified full boundary source; run scripts/build-boundary.R first")
raw <- sf::st_read(raw_path, quiet = TRUE)
raw_city <- sf::st_union(sf::st_make_valid(sf::st_transform(raw[raw$sgg == "41390", ], 5179)))
inside_raw <- lengths(sf::st_covered_by(sf::st_transform(points, 5179), raw_city)) > 0
old_apts <- old$transactions[!duplicated(old$transactions$apt_id), ]
old_index <- match(old_apts$apt_id, apartments$apt_id)
old_preserved <- !anyNA(old_index) && all(old_apts$lon == apartments$lon[old_index]) && all(old_apts$lat == apartments$lat[old_index])
same_api <- identical(old$metadata$source_hashes$transactions, candidate$metadata$source_hashes$transactions)
transactions_preserved <- all(old$transactions$transaction_id %in% d$transaction_id)
if (same_api && (!old_preserved || !transactions_preserved)) stop("Recovery changed previously mapped rows or coordinates")
if (length(grid_errors) || any(!inside_city) || any(!inside_raw)) {
  print(apartments[unique(c(grid_errors, which(!inside_city), which(!inside_raw))), c("apt_id", "lon", "lat")])
  stop("Recovered coordinates failed geometry validation")
}
report <- list(status = "passed", rows = nrow(d), apartments = nrow(apartments), grids = length(candidate$grids),
  grid_errors = length(grid_errors), outside_simplified_city = sum(!inside_city), outside_raw_city = sum(!inside_raw),
  same_api_source = same_api, old_transactions_preserved = transactions_preserved, old_coordinates_preserved = old_preserved,
  new_complexes = nrow(apartments) - nrow(old_apts), new_rows = nrow(d) - nrow(old$transactions),
  newest_years = as.list(table(apartments$con_year[apartments$con_year >= 2020])), baegot_complexes = sum(apartments$dong_nm == "배곧동"),
  snapshot_md5 = unname(tools::md5sum(snapshot)), coordinates_md5 = candidate$metadata$source_hashes$coordinates,
  boundary_md5 = unname(tools::md5sum(boundary_path)))
dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)
jsonlite::write_json(report, output, auto_unbox = TRUE, pretty = TRUE)
print(report)
