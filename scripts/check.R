if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", "English_United States.utf8"))
options(siheung.root = normalizePath(".", winslash = "/"))
files <- c(list.files("app", pattern = "\\.R$", recursive = TRUE, full.names = TRUE),
           list.files("scripts", pattern = "\\.R$", recursive = TRUE, full.names = TRUE))
for (file in files) parse(file, encoding = "UTF-8")
testthat::test_dir("tests/testthat", reporter = "summary", stop_on_failure = TRUE)
snapshot <- "app/data/snapshot.rds"
if (file.exists(snapshot)) {
  source("app/R/data.R", encoding = "UTF-8")
  bundle <- load_snapshot(snapshot)
  cat("Real snapshot validated:", nrow(bundle$transactions), "rows\n")
} else cat("No local snapshot: synthetic regression checks passed; build real data before deployment.\n")
