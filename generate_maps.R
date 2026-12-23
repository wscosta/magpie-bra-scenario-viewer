# Makes the static map images of every data source ahead of time, outside the
# app (see "Map images made ahead" in 00_data_sources.R). Usage, from the app
# folder — flock makes sure only one runs at a time:
#   nice -n 19 flock -n cache/generate_maps.lock Rscript generate_maps.R
# Only runs without finished maps, or redone since, are worked on; with nothing
# to do it ends in about a second. What it did is in cache/generate_maps.log.
Sys.unsetenv("SHINY_SERVER_VERSION")
source("00_data_sources.R")
background_maps <- function() FALSE   # here the images are made on the spot

# Own copy of the processed data, so as never to write a file the app may be
# reading at that moment.
app_paths   <- cache_paths
cache_paths <- function(src) {
  p <- app_paths(src)
  p$processed <- file.path("cache", ".maps", src$id, "processed")
  p
}

dir.create("cache", showWarnings = FALSE)
LOG <- file.path("cache", "generate_maps.log")
if (isTRUE(file.size(LOG) > 1e6)) file.rename(LOG, paste0(LOG, ".old"))
log_line <- function(...) cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S "), ..., "\n", sep = "", file = LOG, append = TRUE)

# Runs of a source whose maps are not finished.
pending_runs <- function(src) {
  runs <- finished_runs(src$path)
  runs <- runs[file.exists(file.path(src$path, runs, "cell.land_0.5.mz"))]
  runs[vapply(runs, function(r) maps_state(src$path, app_paths(src)$maps, r) != "ready", logical(1))]
}

make_run_maps <- function(env, src, run) {
  maps_dir  <- app_paths(src)$maps
  run_dir   <- file.path(maps_dir, run)
  signature <- maps_signature(src$path, run)   # taken first: a later change makes the maps stale
  dir.create(run_dir, showWarnings = FALSE, recursive = TRUE)

  # Throw away images older than the results they should show.
  pngs    <- list.files(run_dir, pattern = "[.]png$", recursive = TRUE, full.names = TRUE)
  mz_time <- max(file.mtime(file.path(src$path, run, c("cell.land_0.5.mz", "cell.croparea_0.5_share.mz"))), na.rm = TRUE)
  if (maps_state(src$path, maps_dir, run) == "stale" || any(file.mtime(pngs) < mz_time)) {
    unlink(maps_marker(maps_dir, run)); unlink(pngs)
  }
  unlink(list.files(run_dir, pattern = "[.]part$", recursive = TRUE, full.names = TRUE))

  raster <- tryCatch(env$load_land_raster(run), error = function(e) { log_line("  ", run, ": ", conditionMessage(e)); NULL })
  if (!is.null(raster) && run %in% env$mz_scenarios) {
    env$ensure_land_maps_ready(run)
    if (run %in% env$mz_crop_scenarios) env$ensure_crop_maps_ready(run)
    env$ensure_defor_maps_ready(run)
  }
  writeLines(signature, maps_marker(maps_dir, run))
  length(list.files(run_dir, pattern = "[.]png$", recursive = TRUE))
}

sources  <- current_sources()
failed   <- character(0)   # not tried again until the next time this script runs
envs     <- list()
repeat {
  asked <- list.files(MAP_REQUESTS)
  todo  <- NULL
  for (i in order(!sources$id %in% asked)) {   # what a visitor is waiting for goes first
    src  <- sources[i, ]
    runs <- setdiff(pending_runs(src), sub("^[^:]*:", "", grep(paste0("^", src$id, ":"), failed, value = TRUE)))
    if (length(runs)) { todo <- list(src = src, run = runs[1]); break }
    unlink(file.path(MAP_REQUESTS, src$id))
  }
  if (is.null(todo)) break
  src <- todo$src; run <- todo$run; t0 <- Sys.time()
  n <- tryCatch({
    if (!identical(names(envs), src$id)) {     # one source in memory at a time
      envs <- list(); gc()
      utils::capture.output(env <- suppressWarnings(suppressMessages(build_source_app(src, sources))))
      env$withProgress <- function(expr, ...) expr   # no browser to show progress in
      env$incProgress  <- function(...) NULL
      envs <- setNames(list(env), src$id)
    }
    k <- suppressWarnings(suppressMessages(make_run_maps(envs[[1]], src, run)))
    rm(list = ls(envs[[1]]$.land_cache), envir = envs[[1]]$.land_cache)
    rm(list = ls(envs[[1]]$.crop_share_cache), envir = envs[[1]]$.crop_share_cache)
    k
  }, error = function(e) { log_line(src$id, " / ", run, " failed: ", conditionMessage(e)); NA })
  if (is.na(n)) failed <- c(failed, paste0(src$id, ":", run))
  else log_line(src$id, " / ", run, ": ", n, " images, ", round(as.numeric(Sys.time() - t0, units = "secs")), " s")
}
