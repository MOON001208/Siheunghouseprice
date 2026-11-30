if (.Platform$OS.type == "windows") invisible(Sys.setlocale("LC_CTYPE", "English_United States.utf8"))
port <- as.integer(Sys.getenv("PORT", "3838"))
if (is.na(port) || port < 1024L || port > 65535L) stop("PORT must be between 1024 and 65535")
shiny::runApp("app", host = "127.0.0.1", port = port, launch.browser = FALSE)
