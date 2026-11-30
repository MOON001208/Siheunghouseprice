# Offline runtime asset, derived from a pinned SGIS-based administrative dataset.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", "English_United States.utf8"))
source("app/R/boundary.R", encoding = "UTF-8")
args <- commandArgs(trailingOnly = TRUE)
if (length(args) > 2L) stop("Usage: Rscript scripts/build-boundary.R [source.geojson output.geojson]")
commit <- "078ef4ac13b8bfeb215d2eabace49f4fdea71d5e"
source_url <- paste0("https://raw.githubusercontent.com/vuski/admdongkor/", commit,
                     "/ver20261001/HangJeongDong_ver20261001.geojson")
input <- if (length(args)) args[1] else "artifacts/boundary-source/korea-20261001.geojson"
output <- if (length(args) == 2L) args[2] else "app/data/siheung-boundary.geojson"
dir.create(dirname(input), recursive = TRUE, showWarnings = FALSE)
if (!file.exists(input)) utils::download.file(source_url, input, method = "libcurl", mode = "wb", quiet = TRUE)
expected_md5 <- "9f5d4fb791bd6bba2bca03c87828354e"
if (!identical(unname(tools::md5sum(input)), expected_md5)) stop("Boundary source checksum does not match pinned release")
all <- sf::st_read(input, quiet = TRUE, stringsAsFactors = FALSE)
if (sf::st_crs(all)$epsg != 4326L) stop("Unexpected boundary source CRS")
city_dongs <- all[as.character(all$sgg) == "41390", ]
if (nrow(city_dongs) != 20L || any(substr(as.character(city_dongs$adm_cd2), 1, 5) != "41390"))
  stop("Unexpected Siheung administrative subdivisions in pinned source")
projected <- sf::st_transform(city_dongs, 5179)
merged <- sf::st_union(sf::st_make_valid(projected))
area_km2 <- as.numeric(sf::st_area(merged)) / 1e6
if (length(area_km2) != 1L || !is.finite(area_km2) || area_km2 < 80 || area_km2 > 300)
  stop("Implausible city boundary area")
simple <- sf::st_simplify(merged, dTolerance = 5, preserveTopology = TRUE)
if (!all(sf::st_is_valid(simple)) || sf::st_is_empty(simple)) stop("Invalid dissolved city boundary")
boundary <- sf::st_sf(SIG_CD = "41390", SIG_KOR_NM = "시흥시", reference_date = "2026-10-01",
  source = "Statistics Korea SGIS, modified by vuski/admdongkor",
  source_url = source_url, source_commit = commit, source_md5 = expected_md5,
  source_sha256 = "843ece3a0b3429742cd4a1b699cc13987a88b5e5401f382e7fdaaa194ea5e605",
  license = "SGIS KOGL Type 1; vuski/admdongkor CC BY 4.0",
  license_url = "https://github.com/vuski/admdongkor/blob/078ef4ac13b8bfeb215d2eabace49f4fdea71d5e/LICENSE-DATA",
  processing = "Dissolve 20 Siheung administrative dongs in EPSG:5179; topology-preserving 5m simplification; WGS84",
  source_area_km2 = area_km2, purpose = "Display boundary, not a legal survey or transaction inclusion filter",
  geometry = sf::st_transform(simple, 4326))
dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)
stage <- tempfile("city-boundary-", tmpdir = dirname(output), fileext = ".geojson")
sf::st_write(boundary, stage, driver = "GeoJSON", quiet = TRUE, layer_options = "COORDINATE_PRECISION=7")
validated <- load_city_boundary(stage)
fs::file_move(stage, output)
cat("City boundary prepared:", output, "dongs:", nrow(city_dongs), "area km2:", round(area_km2, 3), "\n")
print(validated$bbox)
