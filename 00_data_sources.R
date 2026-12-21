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
# Without a data_sources.csv the app behaves exactly as before: one source,
# the output/ folder next to the code, no menu.
#
# How it works: 02_shiny_app.R is written around globals (df_magpie,
# available_scenarios, the scenario switches built into the UI, ...). Instead
# of rewriting it, each source gets its own environment into which
# 02_shiny_app.R is sourced once, with SOURCE_* variables pointing at that
# source's folders. Each browser session then uses the ui/server of the
# source in its URL. Sources are loaded on first use and kept in memory.

library(shiny)

DEFAULT_SOURCE <- data.frame(id = "default", label = "output/ (app folder)",
                             path = "output", stringsAsFactors = FALSE)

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
  s <- s[, c("id", "label", "path")]
  ok_id   <- grepl("^[A-Za-z0-9_-]+$", s$id) & !duplicated(s$id)
  ok_path <- dir.exists(s$path)
  if (any(!ok_id))   warning("Ignoring data sources with invalid or repeated id: ",
                             paste(s$id[!ok_id], collapse = ", "))
  if (any(ok_id & !ok_path)) warning("Ignoring data sources whose folder does not exist: ",
                                     paste(s$id[ok_id & !ok_path], collapse = ", "))
  s <- s[ok_id & ok_path, , drop = FALSE]
  if (nrow(s) == 0) return(DEFAULT_SOURCE)
  rownames(s) <- NULL
  s
}

# The built-in output/ folder keeps its original cache locations
# (data/processed/, maps/), so existing caches and the maps shipped in the
# repository keep working. Any other folder gets its own cache under cache/<id>/.
is_builtin_output <- function(path) {
  identical(normalizePath(path, winslash = "/", mustWork = FALSE),
            normalizePath("output", winslash = "/", mustWork = FALSE))
}

.source_apps <- new.env(parent = emptyenv())

load_source_app <- function(src, sources) {
  if (!is.null(.source_apps[[src$id]])) return(.source_apps[[src$id]])
  builtin <- is_builtin_output(src$path)
  env <- new.env(parent = globalenv())
  env$DATA_SOURCES         <- sources
  env$SOURCE_ID            <- src$id
  env$SOURCE_LABEL         <- src$label
  env$SOURCE_OUTPUT_DIR    <- src$path
  env$SOURCE_PROCESSED_DIR <- if (builtin) "data/processed" else file.path("cache", src$id, "processed")
  env$SOURCE_MAPS_DIR      <- if (builtin) "maps" else file.path("cache", src$id, "maps")
  env$SOURCE_MAPS_URL      <- if (builtin) "maps" else paste0("maps-", src$id)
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
    title = "MAgPIE-Brazil Scenario Viewer",
    tags$div(style = "max-width: 720px; margin: 40px auto;",
      tags$h3("Could not load this data source"),
      tags$p(tags$b(src$label), tags$br(), tags$code(src$path)),
      tags$pre(conditionMessage(err)),
      tags$p("Pick another source:"),
      tags$ul(lapply(seq_len(nrow(sources)), function(i)
        tags$li(tags$a(href = paste0("?source=", sources$id[i]), sources$label[i]))))
    )
  )
}

multi_source_app <- function() {
  sources <- read_data_sources()

  # One source: same app as always, no menu.
  if (nrow(sources) == 1) {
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
    src <- pick_source(sources, parseQueryString(req$QUERY_STRING)$source)
    tryCatch(load_source_app(src, sources)$ui,
             error = function(e) source_error_page(sources, src, e))
  }

  server <- function(input, output, session) {
    src <- pick_source(sources, parseQueryString(isolate(session$clientData$url_search))$source)
    env <- tryCatch(load_source_app(src, sources), error = function(e) NULL)
    if (!is.null(env)) env$server(input, output, session)
  }

  shinyApp(ui, server)
}
