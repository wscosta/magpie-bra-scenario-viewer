local({
  flag <- grep("--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(flag)) setwd(dirname(normalizePath(sub("--file=", "", flag))))
})

options(shiny.launch.browser = TRUE)
source("02_shiny_app.R", print.eval = TRUE)
