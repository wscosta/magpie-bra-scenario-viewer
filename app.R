local({
  flag <- grep("--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(flag)) setwd(dirname(normalizePath(sub("--file=", "", flag))))
})

# 00_data_sources.R builds the app for one or more data sources (see
# data_sources.example.csv); with no data_sources.csv it is the same single-
# folder app as before, reading output/.
source("00_data_sources.R")
app <- multi_source_app()

# Under Shiny Server, app.R must return the app object; run directly (the
# open_app_* launchers, or source("app.R") in RStudio) it starts the app and
# opens the browser.
if (nzchar(Sys.getenv("SHINY_SERVER_VERSION"))) {
  app
} else {
  options(shiny.launch.browser = TRUE)
  print(app)
}
