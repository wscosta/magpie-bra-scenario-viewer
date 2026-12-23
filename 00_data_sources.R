# ── Data sources ──────────────────────────────────────────────────────────────
# Lets the app read MAgPIE scenarios from more than one folder, picked by the
# user from a "Data source" menu in the navbar (or by a ?source=<id> link).
#
# The list of folders is fixed by whoever runs the app, in data_sources.csv
# (see data_sources.example.csv) or in the file named by the environment
# variable MAGPIE_VIEWER_SOURCES. Users can only pick from that list — they
# can never type a path — because on a shared server the app reads files with
# the permissions of the account running it.
#
# A line whose path ends in /* (e.g. /mnt/magpie/*) is a folder of user
# folders: every MAgPIE output/ folder found inside each of them, holding at
# least one finished run (a report.rds), becomes a source by itself. The search
# is repeated while the app runs, so new users and new runs show up on the next
# page load, with nothing to configure (see discover_sources()).
#
# Without a data_sources.csv the app behaves exactly as before: one source,
# the output/ folder next to the code, no menu.
#
# How it works: 02_shiny_app.R is written around globals (df_magpie,
# available_scenarios, the scenario switches built into the UI, ...). Instead
# of rewriting it, each source gets its own environment into which
# 02_shiny_app.R is sourced once, with SOURCE_* variables pointing at that
# source's folders. Each browser session then uses the ui/server of the
# source in its URL. Sources are loaded on first use, kept in memory, and
# reloaded when their runs change.

library(shiny)
source("03_runs.R")   # "Rodadas" tab: progress of every user's runs

# group/folder/runs are what the menu shows: "<group>" as heading, then
# "<folder> (<runs> runs)".
source_row <- function(id, group, folder, path)
  data.frame(id = id, group = group, folder = folder, path = path, stringsAsFactors = FALSE)

DEFAULT_SOURCE <- source_row("default", "Viewer", "output/ (app folder)", "output")

# Finished runs in an output folder. A run still going (or one that failed) has
# no report.rds yet and is left out.
finished_runs <- function(output_dir) {
  dirs <- list.dirs(output_dir, recursive = FALSE, full.names = FALSE)
  sort(dirs[file.exists(file.path(output_dir, dirs, "report.rds"))])
}

# ── Finding every user's runs ─────────────────────────────────────────────────
# Folders of a MAgPIE copy that never hold another copy. Skipping them (and
# hidden folders) is what keeps the search fast on a network disk.
SEARCH_SKIP  <- c("config", "core", "input", "logs", "modules", "output",
                  "patch_inputdata", "renv", "scripts", "standalone", "node_modules")
SEARCH_DEPTH <- 4     # <user>/a/b/c/output is the deepest place looked at
SEARCH_LIMIT <- 1500  # folders visited per user, in case of an odd folder tree

find_output_dirs <- function(user_dir) {
  found <- character(0); level <- user_dir; visited <- 0
  for (depth in seq_len(SEARCH_DEPTH)) {
    if (length(level) == 0 || visited > SEARCH_LIMIT) break
    visited <- visited + length(level)
    out   <- file.path(level, "output")
    found <- c(found, out[dir.exists(out)])
    level <- unlist(lapply(level, list.dirs, recursive = FALSE), use.names = FALSE)
    level <- level[!grepl("^\\.", basename(level)) & !basename(level) %in% SEARCH_SKIP]
    level <- level[!nzchar(Sys.readlink(level))]   # never follow links out of the folder
  }
  found
}

# Login -> full name ("getent" also knows domain users; without it, the login).
.full_names <- new.env(parent = emptyenv())
full_name <- function(login) {
  if (length(login) != 1 || is.na(login) || !nzchar(login)) return("Unknown user")
  if (is.null(.full_names[[login]])) {
    entry <- if (nzchar(Sys.which("getent")))
      tryCatch(suppressWarnings(system2("getent", c("passwd", shQuote(login)), stdout = TRUE, stderr = FALSE)),
               error = function(e) character(0)) else character(0)
    name <- if (length(entry) == 1) strsplit(entry, ":", fixed = TRUE)[[1]][5] else NA
    .full_names[[login]] <- if (is.na(name) || !nzchar(name)) login else name
  }
  .full_names[[login]]
}

# Every output folder seen in the last search, by root, including those with no
# finished run yet, which are not data sources but matter to the "Rodadas" tab.
KNOWN_OUTPUTS <- new.env(parent = emptyenv())

# One row per output folder found under root (root/<user>/.../output). Folders
# owned by root (the shared Public folder) are shown under their own name.
discover_sources <- function(root, prefix) {
  seen <- character(0)
  rows <- lapply(list.dirs(root, recursive = FALSE), function(user_dir) {
    top <- basename(user_dir)
    if (grepl("^\\.", top) || top == "lost+found") return(NULL)
    outs <- find_output_dirs(user_dir)
    seen <<- c(seen, outs)
    outs <- outs[vapply(outs, function(o) length(finished_runs(o)) > 0, logical(1))]
    if (length(outs) == 0) return(NULL)
    owner <- file.info(user_dir)$uname
    group <- if (is.null(owner) || is.na(owner)) top else if (owner == "root") top else full_name(owner)
    model <- substring(dirname(outs), nchar(user_dir) + 2)
    slug  <- gsub("[^A-Za-z0-9_]+", "-", ifelse(nzchar(model), paste(top, model, sep = "-"), top))
    if (nzchar(prefix)) slug <- paste(prefix, slug, sep = "-")
    # In a home folder the user's name already says whose it is; elsewhere the
    # top folder is needed to tell two copies of the same user apart.
    shown <- if (nzchar(prefix) && nzchar(top)) sub("/$", "", paste(top, model, sep = "/")) else ifelse(nzchar(model), model, top)
    source_row(slug, group, shown, outs)
  })
  KNOWN_OUTPUTS[[root]] <- seen
  do.call(rbind, rows)
}

read_data_sources <- function(file = Sys.getenv("MAGPIE_VIEWER_SOURCES", "data_sources.csv")) {
  if (!nzchar(file) || !file.exists(file)) return(DEFAULT_SOURCE)
  s <- tryCatch(read.csv(file, stringsAsFactors = FALSE, strip.white = TRUE,
                         comment.char = "#", colClasses = "character"),
                error = function(e) {
                  warning("Could not read ", file, ": ", conditionMessage(e))
                  NULL
                })
  if (is.null(s) || !all(c("id", "label", "path") %in% names(s))) {
    warning(file, " needs the columns id, label, path; using output/ only")
    return(DEFAULT_SOURCE)
  }
  is_root <- grepl("/\\*$", s$path)
  fixed   <- s[!is_root, , drop = FALSE]
  roots   <- s[is_root, , drop = FALSE]

  ok_id   <- grepl("^[A-Za-z0-9_-]+$", fixed$id) & !duplicated(fixed$id)
  ok_path <- dir.exists(fixed$path)
  if (any(!ok_id))   warning("Ignoring data sources with invalid or repeated id: ",
                             paste(fixed$id[!ok_id], collapse = ", "))
  if (any(ok_id & !ok_path)) warning("Ignoring data sources whose folder does not exist: ",
                                     paste(fixed$id[ok_id & !ok_path], collapse = ", "))
  fixed <- fixed[ok_id & ok_path, , drop = FALSE]
  sources <- if (nrow(fixed)) source_row(fixed$id, "Viewer", fixed$label, fixed$path)

  # The first root has plain ids (<user>-<folder>); the others start with the
  # id of their line, so the same user can have runs in more than one place.
  for (i in seq_len(nrow(roots))) {
    root <- sub("/\\*$", "", roots$path[i])
    if (!dir.exists(root)) next
    found <- tryCatch(discover_sources(root, if (i == 1) "" else gsub("[^A-Za-z0-9_]+", "-", roots$id[i])),
                      error = function(e) { message("Search in ", root, " failed: ", conditionMessage(e)); NULL })
    if (is.null(found)) next
    if (i > 1) found$folder <- paste0(roots$label[i], ": ", found$folder)
    # A folder also listed by hand keeps the id given there (old links go on
    # working) but is shown under its user, like the others.
    if (!is.null(sources)) {
      m <- match(found$path, sources$path)
      sources[m[!is.na(m)], c("group", "folder")] <- found[!is.na(m), c("group", "folder")]
      found <- found[is.na(m), , drop = FALSE]
    }
    sources <- rbind(sources, found)
  }
  if (is.null(sources) || nrow(sources) == 0) return(DEFAULT_SOURCE)
  sources$id <- make.unique(sources$id, sep = "-")
  sources <- sources[order(match(sources$group, unique(sources$group))), , drop = FALSE]
  rownames(sources) <- NULL
  sources
}

# The list above, looked up again at most once a minute.
SOURCES_TTL <- 60
.sources_cache <- new.env(parent = emptyenv())
current_sources <- function() {
  age <- if (is.null(.sources_cache$at)) Inf else as.numeric(Sys.time()) - .sources_cache$at
  if (age > SOURCES_TTL) {
    s <- read_data_sources()
    s$runs <- vapply(s$path, function(p) length(finished_runs(p)), integer(1), USE.NAMES = FALSE)
    .sources_cache$value <- s
    .sources_cache$at    <- as.numeric(Sys.time())
  }
  .sources_cache$value
}

# The built-in output/ folder keeps its original cache locations
# (data/processed/, maps/), so existing caches and the maps shipped in the
# repository keep working. Any other folder gets its own cache under cache/<id>/.
is_builtin_output <- function(path) {
  identical(normalizePath(path, winslash = "/", mustWork = FALSE),
            normalizePath("output", winslash = "/", mustWork = FALSE))
}

cache_paths <- function(src) {
  builtin <- is_builtin_output(src$path)
  list(processed = if (builtin) "data/processed" else file.path("cache", src$id, "processed"),
       maps      = if (builtin) "maps" else file.path("cache", src$id, "maps"),
       maps_url  = if (builtin) "maps" else paste0("maps-", src$id))
}

# ── Map images made ahead, in another process ─────────────────────────────────
# A run's static maps are some 160 PNGs and take a minute or more. Made inside
# the app, they freeze it for everybody, since all visitors share one R
# process. On a server the app therefore never makes them: generate_maps.R
# does, on a schedule (see README) and whenever a visitor opens a map that is
# not there yet — the page then shows a notice and updates by itself.
# Run on someone's own computer, the app makes them on the spot, as before.
background_maps <- function()
  nzchar(Sys.getenv("SHINY_SERVER_VERSION")) || Sys.getenv("MAGPIE_VIEWER_BACKGROUND_MAPS") == "1"

# When a run's maps are finished, generate_maps.R writes this marker with the
# size and date of the files they came from. "ready": marker matches; "stale":
# the run was redone since; "none": not finished yet.
maps_marker <- function(maps_dir, scen) file.path(maps_dir, scen, "maps_done.txt")

maps_signature <- function(output_dir, scen) {
  info <- file.info(file.path(output_dir, scen, c("cell.land_0.5.mz", "cell.croparea_0.5_share.mz")))
  paste(info$size, format(info$mtime, "%Y%m%d%H%M%S"), collapse = "|")
}

maps_state <- function(output_dir, maps_dir, scen) {
  marker <- maps_marker(maps_dir, scen)
  if (!file.exists(marker)) return("none")
  saved <- tryCatch(readLines(marker, n = 1, warn = FALSE), error = function(e) "")
  if (identical(saved, maps_signature(output_dir, scen))) "ready" else "stale"
}

# Ask for a source's maps: leave a note (served before anything else) and start
# generate_maps.R. flock lets only one run at a time; if one is already going,
# it finds the note by itself.
MAP_REQUESTS <- file.path("cache", "map_requests")
.last_request <- new.env(parent = emptyenv())
request_maps <- function(id) {
  dir.create(MAP_REQUESTS, showWarnings = FALSE, recursive = TRUE)
  file.create(file.path(MAP_REQUESTS, id), showWarnings = FALSE)
  now <- as.numeric(Sys.time())
  if (!is.null(.last_request$at) && now - .last_request$at < 10) return(invisible())
  .last_request$at <- now
  system(paste("nice -n 19 flock -n cache/generate_maps.lock",
               "sh -c 'Rscript generate_maps.R > cache/generate_maps.err 2>&1'"), wait = FALSE)
  invisible()
}

.source_apps <- new.env(parent = emptyenv())

# Changes whenever a run is added, removed or redone in a source's folder.
source_signature <- function(path) {
  runs <- finished_runs(path)
  info <- file.info(file.path(path, runs, "report.rds"))
  paste(path, paste(runs, info$size, as.numeric(info$mtime), collapse = "|"))
}

# refresh = TRUE (a page being opened) also checks for new or changed runs, and
# loads the source again when there are any. Sessions already open keep the
# data they started with. If the new load fails, the previous one stays.
load_source_app <- function(src, sources, refresh = FALSE) {
  old <- .source_apps[[src$id]]
  if (!is.null(old)) {
    old$DATA_SOURCES <- sources
    if (!refresh || identical(source_signature(src$path), old$SOURCE_SIGNATURE)) return(old)
    return(tryCatch(build_source_app(src, sources), error = function(e) {
      message("Reload of '", src$id, "' failed, keeping the previous data: ", conditionMessage(e))
      old
    }))
  }
  build_source_app(src, sources)
}

build_source_app <- function(src, sources) {
  paths <- cache_paths(src)
  env <- new.env(parent = globalenv())
  env$DATA_SOURCES         <- sources
  env$SOURCE_ID            <- src$id
  env$SOURCE_SIGNATURE     <- source_signature(src$path)
  env$SOURCE_OUTPUT_DIR    <- src$path
  env$SOURCE_PROCESSED_DIR <- paths$processed
  env$SOURCE_MAPS_DIR      <- paths$maps
  env$SOURCE_MAPS_URL      <- paths$maps_url
  env$MAPS_BACKGROUND      <- background_maps()
  message("Loading data source '", src$id, "' from ", src$path)
  source("02_shiny_app.R", local = env)
  .source_apps[[src$id]] <- env
  env
}

pick_source <- function(sources, id) {
  if (!is.null(id) && length(id) == 1 && id %in% sources$id) sources[sources$id == id, ]
  else sources[1, ]
}

# Page shown when a source exists in the list but cannot be loaded (e.g. its
# folder has no scenario with a report.rds yet).
source_error_page <- function(sources, src, err) {
  bslib::page_fillable(
    title = "IPEA - MAgPIE-Brazil - Scenario Viewer",
    tags$div(style = "max-width: 720px; margin: 40px auto;",
      tags$h3("Could not load this data source"),
      tags$p(tags$b(src$group), " \u2014 ", src$folder, tags$br(), tags$code(src$path)),
      tags$pre(conditionMessage(err)),
      tags$p("Pick another source:"),
      tags$ul(lapply(seq_len(nrow(sources)), function(i)
        tags$li(tags$a(href = paste0("?source=", sources$id[i]),
                       paste0(sources$group[i], " \u2014 ", sources$folder[i])))))
    )
  )
}

searches_user_folders <- function(file = Sys.getenv("MAGPIE_VIEWER_SOURCES", "data_sources.csv"))
  nzchar(file) && file.exists(file) && any(grepl("/\\*$", trimws(readLines(file, warn = FALSE))))

multi_source_app <- function() {
  sources <- current_sources()

  # One source and no user folders to search: same app as always, no menu.
  if (nrow(sources) == 1 && identical(sources$id, DEFAULT_SOURCE$id) && !searches_user_folders()) {
    env <- load_source_app(sources[1, ], sources)
    return(shinyApp(env$ui, env$server))
  }

  # The page is now built per request (ui is a function), when sass can't tell
  # which app folder to cache the compiled theme in — it would warn "Error
  # using cache directory at ''" on every visit. Point it at the same
  # app_cache/sass folder Shiny Server uses.
  if (is.null(getOption("sass.cache")) && requireNamespace("sass", quietly = TRUE)) {
    cache_dir <- file.path(getwd(), "app_cache", "sass")
    dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)
    if (dir.exists(cache_dir)) options(sass.cache = sass::sass_file_cache(cache_dir))
  }

  # Load the first (default) source up front so the first visitor doesn't wait.
  tryCatch(load_source_app(sources[1, ], sources),
           error = function(e) message("Default data source failed to load: ", conditionMessage(e)))

  ui <- function(req) {
    sources <- current_sources()
    src <- pick_source(sources, parseQueryString(req$QUERY_STRING)$source)
    tryCatch(load_source_app(src, sources, refresh = TRUE)$ui,
             error = function(e) source_error_page(sources, src, e))
  }

  server <- function(input, output, session) {
    sources <- current_sources()
    src <- pick_source(sources, parseQueryString(isolate(session$clientData$url_search))$source)
    env <- tryCatch(load_source_app(src, sources), error = function(e) NULL)
    if (!is.null(env)) env$server(input, output, session)
  }

  shinyApp(ui, server)
}
