root <- getOption("siheung.root")
if (is.null(root)) stop("Run tests with Rscript scripts/check.R from the project root")
source(file.path(root, "app/R/data.R"), encoding = "UTF-8")
source(file.path(root, "app/R/boundary.R"), encoding = "UTF-8")
source(file.path(root, "app/R/charts.R"), encoding = "UTF-8")
source(file.path(root, "app/R/server.R"), encoding = "UTF-8")
source(file.path(root, "scripts/build-functions.R"), encoding = "UTF-8")

fixture_bundle <- function() {
  n <- 36L
  d <- data.frame(transaction_id = seq_len(n), apt_id = rep(paste0("apt", 1:12), each = 3),
    grid_id = rep(paste0("g", 1:12), each = 3), date = rep(as.Date(c("2024-01-05", "2024-02-05", "2024-03-05")), 12),
    dong_nm = rep(c("A", "B"), each = 18), apt_nm = rep(paste0("Apartment", 1:12), each = 3), jibun = rep(as.character(1:12), each = 3),
    price = 5000 + seq_len(n) * 100, area = rep(c(50, 80, 100), 12), floor = rep(1:6, 6),
    con_year = rep(1990:2001, each = 3), lon = 126.8, lat = 37.4, stringsAsFactors = FALSE)
  d$py <- d$price / (d$area / sqm_per_pyeong)
  grids <- setNames(rep(list(matrix(c(126.8, 37.4, 126.81, 37.4, 126.81, 37.41, 126.8, 37.4), ncol = 2, byrow = TRUE)), 12), paste0("g", 1:12))
  list(schema_version = snapshot_schema_version, transactions = d, grids = grids,
       metadata = list(date_min = "2024-01-05", date_max = "2024-03-05", generated_at_utc = "2026-11-30T00:00:00Z",
         source_type = "legacy_csv", source_hashes = list(transactions = paste(rep("a", 32), collapse = ""), coordinates = paste(rep("b", 32), collapse = "")),
         quality = list(source_rows = 36L, invalid_rows = 0L, missing_coordinates = 0L, outside_envelope = 0L,
                        included_rows = 36L, apartments = 12L, duplicate_source_rows_raw = 0L, duplicate_source_rows_retained = 0L)))
}
