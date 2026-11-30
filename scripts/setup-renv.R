# One-time capture of the existing, tested versions. Do not run on each startup.
sources <- .libPaths()
deps <- c("shiny", "leaflet", "DT", "ggplot2", "ggrepel", "scales", "htmltools", "renv", "rsconnect", "sf", "jsonlite", "testthat", "fs")
options(repos = c(CRAN = "https://cloud.r-project.org"))
renv::init(bare = TRUE, restart = FALSE)
renv::settings$snapshot.type("explicit")
renv::hydrate(packages = deps, sources = sources, prompt = FALSE)
renv::snapshot(type = "explicit", prompt = FALSE)
