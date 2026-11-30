# Restore a previously recorded server-retained bundle; default only checks availability.
if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", "English_United States.utf8"))
args <- commandArgs(trailingOnly = TRUE)
if (!length(args) || length(args) > 2L || (length(args) == 2L && args[2] != "--execute"))
  stop("Usage: Rscript scripts/rollback-shiny.R rollback-record.json [--execute]")
record <- jsonlite::read_json(args[1], simplifyVector = TRUE)
if (!identical(record$app_name, "Siheunghouseprice") || as.character(record$app_id) != "13687459" ||
    !identical(record$account, "xoosl0331") || !identical(record$server, "shinyapps.io"))
  stop("Rollback target does not match the original public application")
client <- rsconnect:::clientForAccount(rsconnect::accountInfo(record$account, record$server))
bundle <- client$getBundle(record$bundle_id)
if (!identical(bundle$status, "ready") || !identical(bundle$checksum, record$bundle_md5))
  stop("Recorded rollback bundle is unavailable or changed")
cat("Available rollback bundle:", record$bundle_id, "checksum", record$bundle_md5, "\n")
if (length(args) == 2L) {
  app <- client$getApplication(record$app_id)
  task <- client$deployApplication(app, record$bundle_id)
  task_id <- if (!is.null(task$task_id)) task$task_id else task$id
  client$waitForTask(task_id)
  cat("Rollback deployment completed\n")
} else cat("Availability checked only. Add --execute to restore this bundle.\n")
