# Default deployment is a separate staging app. No credentials are stored here.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", "English_United States.utf8"))
source("app/R/data.R", encoding = "UTF-8")
bundle <- load_snapshot("app/data/snapshot.rds")
args <- commandArgs(trailingOnly = TRUE)
if (length(args) && !identical(args, "--production")) stop("Only --production is accepted")
production <- identical(args, "--production")
account <- Sys.getenv("SHINYAPPS_ACCOUNT")
if (!nzchar(account)) stop("Set SHINYAPPS_ACCOUNT to an rsconnect account already configured locally")
source("scripts/check.R", encoding = "UTF-8")
if (is.null(renv::project()) || !isTRUE(renv::status()$synchronized)) stop("Restore and synchronize the project renv library before deployment")
files <- c("app.R", "R/data.R", "R/boundary.R", "R/charts.R", "R/server.R", "R/ui.R", "www/app.css", "data/snapshot.rds", "data/siheung-boundary.geojson", "data/BOUNDARY_SOURCE.md")
if (!all(file.exists(file.path("app", files)))) stop("Incomplete deployment bundle")
rsconnect::deployApp(appDir = "app", appFiles = files, account = account, server = "shinyapps.io",
                     appId = if (production) "13687459" else NULL,
                     appName = if (production) "Siheunghouseprice" else "Siheunghouseprice-staging",
                     forceUpdate = production,
                     launch.browser = FALSE)
