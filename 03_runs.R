# ── "Rodadas" tab: every user's MAgPIE runs ───────────────────────────────────
# Read-only: what is in the Slurm queue, how far each run got, how much memory
# it uses, whether it is a Brazil or a global run, and the end of the log of the
# runs that stopped. It never starts, changes or cancels anything — the viewer
# has no login, so any visitor could do that to somebody else's run.
#
# Sourced by 00_data_sources.R. The tab only exists where there are user folders
# to search (a "/*" line in data_sources.csv) and Slurm; elsewhere the app has
# no trace of it. The text is in Portuguese, for the team running the model.
#
# Where each piece comes from:
#   queue     squeue. `Rscript start.R` submits one job (work dir = the model
#             folder) that prepares the data and then submits a second one,
#             "mag-run" (work dir = output/<run>), that solves and reports.
#   memory    the job's cgroup, which is where Slurm enforces the limit.
#   progress  files in output/<run>: full.log (GAMS), magpie_y<year>.gdx (one per
#             solved year), report.rds (written at the end).
#   ending    slurm.log in output/<run>, or logs/<job name>-<job id>.out for a
#             run that stopped while preparing the data.
# Slurm forgets a job minutes after it ends, hence the logs.

RUNS_TTL     <- 10        # seconds one reading is shared by all visitors
RUNS_REFRESH <- 15000     # ms between readings while the tab is open
RUNS_IDLE    <- 15 * 60   # s without a file changing = not running any more

runs_tab_available <- function() nzchar(Sys.which("squeue")) && searches_user_folders()

# ── Reading files ─────────────────────────────────────────────────────────────
read_part <- function(file, bytes, from_end) {
  size <- file.info(file)$size
  if (is.na(size) || size == 0) return(character(0))
  tryCatch({
    con <- file(file, "rb")
    on.exit(close(con))
    if (from_end && size > bytes) seek(con, size - bytes)
    raw   <- readBin(con, "raw", bytes)
    txt   <- iconv(rawToChar(raw[raw != 0]), "UTF-8", "UTF-8", sub = "?")
    lines <- strsplit(txt, "\r?\n|\r")[[1]]
    if (from_end && size > bytes) lines[-1] else lines
  }, error = function(e) character(0))
}
read_tail <- function(file, bytes = 6000) read_part(file, bytes, TRUE)
read_head <- function(file, bytes = 6000) read_part(file, bytes, FALSE)

last_change <- function(files) {
  t <- file.info(files)$mtime
  if (all(is.na(t))) as.POSIXct(NA) else max(t, na.rm = TRUE)
}

# ── Slurm ─────────────────────────────────────────────────────────────────────
# NULL when the queue could not be read, which is not the same as an empty queue.
slurm_jobs <- function() {
  out <- tryCatch(suppressWarnings(
    system2("squeue", c("-h", "-o", shQuote("%i|%u|%T|%S|%V|%r|%Z|%j")),
            stdout = TRUE, stderr = FALSE, timeout = 5)), error = function(e) NULL)
  if (is.null(out) || !is.null(attr(out, "status"))) return(NULL)
  parts <- regmatches(out, regexec("^([^|]*)\\|([^|]*)\\|([^|]*)\\|([^|]*)\\|([^|]*)\\|([^|]*)\\|([^|]*)\\|(.*)$", out))
  parts <- parts[lengths(parts) == 9]
  col   <- function(i) vapply(parts, `[`, character(1), i + 1)
  time  <- function(x) as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%S")
  data.frame(job = col(1), user = col(2), state = col(3), start = time(col(4)),
             submitted = time(col(5)), reason = col(6),
             dir = normalizePath(col(7), winslash = "/", mustWork = FALSE),
             name = col(8), stringsAsFactors = FALSE)
}

# Memory in GB. "anon" is what the programs really hold; the rest of the cgroup's
# usage is file cache, which the system takes back before the limit matters.
job_memory <- function(job) {
  none <- c(used = NA_real_, limit = NA_real_)
  dir <- Sys.glob(paste0("/sys/fs/cgroup/system.slice/*slurmstepd.scope/job_", job))
  if (length(dir) == 0) return(none)
  tryCatch(suppressWarnings({
    stat <- readLines(file.path(dir[1], "memory.stat"))
    anon <- as.numeric(sub("^anon ", "", grep("^anon ", stat, value = TRUE)))
    max  <- as.numeric(readLines(file.path(dir[1], "memory.max"))[1])
    c(used = anon / 1024^3, limit = max / 1024^3)
  }), error = function(e) none)
}

# ── One run ───────────────────────────────────────────────────────────────────
run_started <- function(run)
  as.POSIXct(sub("^.*_([0-9]{4}-[0-9]{2}-[0-9]{2}_[0-9]{2}\\.[0-9]{2}\\.[0-9]{2})$", "\\1", run),
             format = "%Y-%m-%d_%H.%M.%S")

# start.R's own log says which output folder it created.
start_logs <- function(model_dir) {
  files <- list.files(file.path(model_dir, "logs"), pattern = "\\.(out|log)$", full.names = TRUE)
  files <- head(files[order(file.info(files)$mtime, decreasing = TRUE)], 40)
  runs  <- vapply(files, function(f) {
    hit <- regmatches(txt <- paste(read_head(f), collapse = "\n"), regexpr("output/[^/'\"\\s]+", txt, perl = TRUE))
    if (length(hit)) basename(hit) else NA_character_
  }, character(1), USE.NAMES = FALSE)
  data.frame(file = files, run = runs, stringsAsFactors = FALSE)[!is.na(runs), ]
}

# "Brasil", "Global" or NA (not known yet). config.yml only exists once the data
# is in place; before that, the run's title or the packages being downloaded.
run_model <- function(path, start_log) {
  config <- grep("^ +regional:", read_head(file.path(path, "config.yml"), 4000), value = TRUE)
  if (length(config) == 0 && !is.na(start_log))
    config <- grep("-> +rev", read_head(start_log, 12000), value = TRUE)
  if (length(config) > 0) return(if (grepl("BRA", config[1])) "Brasil" else "Global")
  if (grepl("brazil|brasil", basename(path), ignore.case = TRUE)) "Brasil" else NA_character_
}

run_stage <- function(path) {
  log <- file.path(path, "full.log")
  if (!file.exists(log)) return("Preparando os dados")
  if (any(grepl("^--- Job .* Stop ", read_tail(log)))) return("Gerando os relatórios")
  years <- list.files(path, pattern = "^magpie_y[0-9]{4}\\.gdx$")
  if (length(years) == 0) return("Modelo: primeiro ano")
  paste("Modelo: resolvido até", max(gsub("[^0-9]", "", years)))
}

# Why a run that is no longer going has no report.
run_ending <- function(path, start_log) {
  slurm <- file.path(path, "slurm.log")
  gams  <- file.path(path, "full.log")
  log   <- if (file.exists(slurm)) slurm else if (!is.na(start_log)) start_log else gams
  lines <- read_tail(log)
  all   <- paste(lines, collapse = "\n")
  why <- if (grepl("oom[-_ ]kill|out of memory", all, ignore.case = TRUE)) "Passou do limite de memória"
         else if (grepl("DUE TO TIME LIMIT", all))          "Passou do tempo limite"
         else if (grepl("CANCELLED AT", all))               "Cancelada"
         else if (grepl("Execution halted|(^|\n)Error", all)) "Parou com erro"
         else "Parou antes do fim"
  # The solver's log says more than "Starting MAgPIE..." when GAMS was cut short.
  if (why == "Parou antes do fim" && file.exists(gams)) lines <- read_tail(gams, 3000)
  lines <- lines[grepl("\\S", lines)]
  list(why = why, log = paste(tail(lines, 12), collapse = "\n"))
}

# A run with a report does not change any more: read it once.
.finished <- new.env(parent = emptyenv())

read_run <- function(path, login, start_log, jobs) {
  run  <- basename(path)
  row  <- data.frame(user = if (identical(login, "root")) "Pasta compartilhada" else full_name(login), login = login, run = run, path = path,
                     model = NA_character_, state = "", stage = "", why = "", log = "",
                     start = run_started(run), end = as.POSIXct(NA),
                     job = "", used = NA_real_, limit = NA_real_, stringsAsFactors = FALSE)
  report <- file.path(path, "report.rds")
  ended  <- file.info(report)$mtime
  mine   <- jobs[jobs$dir == path, , drop = FALSE]
  if (nrow(mine) == 0 && !is.na(start_log))   # still inside start.R's job
    mine <- jobs[paste0(jobs$name, "-", jobs$job, ".out") == basename(start_log) &
                 jobs$dir == dirname(dirname(path)), , drop = FALSE]

  if (nrow(mine) == 0 && !is.na(ended)) {
    key <- paste(path, as.numeric(ended))
    if (is.null(.finished[[key]])) {
      row$model <- run_model(path, start_log)
      row$state <- "done"
      # In a copied run the report may carry the date of the copy, not of the run
      if (isTRUE(difftime(ended, row$start, units = "days") < 3)) row$end <- ended
      .finished[[key]] <- row
    }
    return(.finished[[key]])
  }

  row$model <- run_model(path, start_log)
  if (nrow(mine) > 0) {
    row$job   <- mine$job[1]
    row$state <- if (mine$state[1] == "PENDING") "queued" else "running"
    row$stage <- if (row$state == "queued") "Esperando vaga na fila" else run_stage(path)
    row[c("used", "limit")] <- as.list(job_memory(row$job))
    return(row)
  }

  files  <- file.path(path, c("full.log", "slurm.log", "log_renv.txt", "config.yml"))
  newest <- last_change(c(files, path, if (!is.na(start_log)) start_log))
  by_slurm <- file.exists(file.path(path, "slurm.log")) || grepl("-[0-9]+\\.out$", start_log)
  if (!by_slurm && !is.na(newest) && difftime(Sys.time(), newest, units = "secs") < RUNS_IDLE) {
    row$state <- "outside"
    row$stage <- run_stage(path)
    return(row)
  }
  ending <- run_ending(path, start_log)
  row$state <- "stopped"; row$end <- newest
  row$why <- ending$why;  row$log <- ending$log
  row$stage <- run_stage(path)
  row
}

# ── All runs ──────────────────────────────────────────────────────────────────
read_runs <- function() {
  current_sources()                     # refreshes KNOWN_OUTPUTS (see 00_data_sources.R)
  jobs  <- slurm_jobs()
  queue <- !is.null(jobs)
  if (!queue) jobs <- data.frame(job = character(0), user = character(0), state = character(0),
                                 start = as.POSIXct(character(0)), submitted = as.POSIXct(character(0)),
                                 reason = character(0), dir = character(0), name = character(0))
  outputs <- unique(c(unlist(as.list(KNOWN_OUTPUTS), use.names = FALSE),
                      file.path(jobs$dir, "output")[dir.exists(file.path(jobs$dir, "output"))]))
  rows <- lapply(outputs, function(out) tryCatch({
    paths <- list.dirs(out, recursive = FALSE)
    paths <- paths[!is.na(run_started(basename(paths)))]
    if (length(paths) == 0) return(NULL)
    logs  <- start_logs(dirname(out))
    owner <- file.info(paths)$uname
    do.call(rbind, lapply(seq_along(paths), function(i)
      read_run(paths[i], owner[i], logs$file[match(basename(paths[i]), logs$run)], jobs)))
  }, error = function(e) { message("Runs in ", out, ": ", conditionMessage(e)); NULL }))
  runs <- do.call(rbind, rows)

  # Jobs with no output folder: not created yet, or not a model run (check code).
  other <- jobs[!jobs$job %in% runs$job, , drop = FALSE]
  if (nrow(other) > 0) {
    mem <- vapply(other$job, job_memory, numeric(2))
    pending <- other$state == "PENDING"
    runs <- rbind(runs, data.frame(
      user = vapply(other$user, full_name, character(1)), login = other$user, run = other$name,
      path = "", model = NA_character_, state = ifelse(pending, "queued", "running"),
      stage = ifelse(pending, "Esperando vaga na fila", "Começando"), why = "", log = "",
      start = as.POSIXct(ifelse(pending, other$submitted, other$start), origin = "1970-01-01"),
      end = as.POSIXct(NA), job = other$job, used = mem["used", ], limit = mem["limit", ],
      stringsAsFactors = FALSE))
  }
  if (!is.null(runs)) {
    runs <- runs[order(runs$start, decreasing = TRUE), , drop = FALSE]
    rownames(runs) <- NULL
  }
  list(runs = runs, queue = queue, at = Sys.time())
}

.runs_cache <- new.env(parent = emptyenv())
current_runs <- function() {
  if (is.null(.runs_cache$value) ||
      difftime(Sys.time(), .runs_cache$value$at, units = "secs") > RUNS_TTL)
    .runs_cache$value <- read_runs()
  .runs_cache$value
}

# ── Tab ───────────────────────────────────────────────────────────────────────
RUNS_CSS <- "
  .runs-page { padding: 12px 16px; max-width: 1400px; }
  .runs-page h5 { margin: 22px 0 8px; }
  .runs-head { display: flex; flex-wrap: wrap; gap: 8px 24px; align-items: center;
               justify-content: space-between; margin-top: 22px; }
  .runs-head h5 { margin: 0; }
  .runs-head .form-group { margin: 0; width: 190px; }
  .runs-scroll { overflow-x: auto; }
  .runs-table { width: 100%; font-size: 0.86rem; border-collapse: collapse; }
  .runs-table th { text-align: left; font-weight: 600; color: #071d41; border-bottom: 2px solid #0c326f;
                   padding: 6px 10px; white-space: nowrap; }
  .runs-table td { padding: 7px 10px; border-bottom: 1px solid #e3e3e3; vertical-align: top; }
  .runs-table td.nowrap { white-space: nowrap; }
  .runs-tag { display: inline-block; padding: 1px 8px; border-radius: 10px; white-space: nowrap;
              font-size: 0.8rem; font-weight: 600; }
  .runs-ok    { background: #DDF0DE; color: #1B5E20; }
  .runs-go    { background: #DCE9F9; color: #0D47A1; }
  .runs-wait  { background: #ECECEC; color: #424242; }
  .runs-alert { background: #FFE9C7; color: #7A4100; }
  .runs-bad   { background: #FBDCDC; color: #8E1414; }
  .runs-note  { color: #666; font-size: 0.82rem; }
  .runs-bar   { width: 130px; height: 7px; border-radius: 4px; background: #e3e3e3; margin-top: 4px; }
  .runs-bar > div { height: 100%; border-radius: 4px; background: #1351b4; }
  .runs-bar > div.high { background: #C62828; }
  .runs-table details summary { cursor: pointer; color: #1351b4; }
  .runs-table details pre { max-width: 720px; max-height: 260px; overflow: auto; margin: 6px 0 0;
                            padding: 8px; font-size: 0.75rem; background: #f6f6f6; }
"

runs_tab_ui <- function()
  tags$div(class = "runs-page",
    tags$style(HTML(RUNS_CSS)),
    tags$div(class = "runs-note",
      "Rodadas do MAgPIE de todos os usuários, qualquer que seja o Data source escolhido. ",
      "Só para consulta; atualiza sozinha enquanto a aba está aberta."),
    tags$h5("Em andamento"),
    uiOutput("runs_active"),
    tags$div(class = "runs-head",
      tags$h5("Encerradas"),
      selectInput("runs_days", NULL, selectize = FALSE,
                  c("Últimos 7 dias" = "7", "Últimos 30 dias" = "30", "Todas" = "0"))),
    uiOutput("runs_ended"))

runs_table <- function(headers, rows)
  tags$div(class = "runs-scroll",
    tags$table(class = "runs-table",
      tags$thead(tags$tr(lapply(headers, tags$th))), tags$tbody(rows)))

run_tag <- function(text, kind) tags$span(class = paste0("runs-tag runs-", kind), text)

model_cell <- function(model) {
  if (is.na(model)) return(tags$td(tags$span(class = "runs-note", "—")))
  if (model == "Brasil") return(tags$td(run_tag("Brasil", "ok")))
  tags$td(run_tag("Global", "alert"),
          tags$div(class = "runs-note", "Não é a rodada do Brasil"))
}

duration_text <- function(from, to) {
  m <- as.numeric(difftime(to, from, units = "mins"))
  if (is.na(m) || m < 0) return("—")
  if (m < 1) "menos de 1 min"
  else if (m < 60) sprintf("%d min", floor(m))
  else sprintf("%d h %02d min", floor(m / 60), floor(m %% 60))
}

memory_cell <- function(used, limit) {
  if (is.na(used)) return(tags$td(tags$span(class = "runs-note", "—")))
  gb <- function(x) format(round(x, 1), nsmall = 1, decimal.mark = ",")
  if (is.na(limit)) return(tags$td(class = "nowrap", paste(gb(used), "GB")))
  share <- min(1, used / limit)
  tags$td(class = "nowrap", sprintf("%s de %s GB", gb(used), format(round(limit))),
    tags$div(class = "runs-bar",
      tags$div(class = if (share >= 0.8) "high", style = sprintf("width:%.0f%%", 100 * share))))
}

user_cell <- function(r) tags$td(title = r$login, r$user)
when_cell <- function(t) tags$td(class = "nowrap", if (is.na(t)) "—" else format(t, "%d/%m/%Y %H:%M"))

active_runs_ui <- function(now) {
  runs <- now$runs[now$runs$state %in% c("queued", "running", "outside"), , drop = FALSE]
  tagList(
    if (!now$queue) tags$p(run_tag("Não consegui ler a fila do Slurm agora", "bad")),
    if (is.null(runs) || nrow(runs) == 0)
      tags$p(class = "runs-note", "Nenhuma rodada em andamento.")
    else runs_table(
      c("Usuário", "Rodada", "Modelo", "Situação", "Etapa", "Início", "Duração", "Memória"),
      lapply(seq_len(nrow(runs)), function(i) {
        r <- runs[i, ]
        tags$tr(user_cell(r),
          tags$td(r$run, if (nzchar(r$job)) tags$div(class = "runs-note", paste("Trabalho", r$job))),
          model_cell(r$model),
          tags$td(switch(r$state,
            queued  = run_tag("Na fila", "wait"),
            running = run_tag("Rodando", "go"),
            # "Direct execution" prepares the data in the user's terminal and then
            # submits the model by itself: normal, unless the model runs there too
            outside = if (r$stage == "Preparando os dados") run_tag("Preparando", "go")
                      else tagList(run_tag("Rodando fora da fila", "alert"),
                              tags$div(class = "runs-note", "Sem limite de CPU e memória")))),
          tags$td(r$stage), when_cell(r$start),
          tags$td(class = "nowrap", duration_text(r$start, now$at)),
          memory_cell(r$used, r$limit))
      })),
    tags$p(class = "runs-note", paste("Lido às", format(now$at, "%H:%M:%S"))))
}

ended_runs <- function(runs, days) {
  runs <- runs[runs$state %in% c("done", "stopped"), , drop = FALSE]
  if (days > 0) runs <- runs[runs$start > Sys.time() - days * 86400, , drop = FALSE]
  if (!is.null(runs)) rownames(runs) <- NULL
  runs
}

ended_runs_ui <- function(runs, sources) {
  if (is.null(runs) || nrow(runs) == 0)
    return(tags$p(class = "runs-note", "Nenhuma rodada encerrada neste período."))
  runs_table(c("Usuário", "Rodada", "Modelo", "Situação", "Início", "Duração", ""),
    lapply(seq_len(nrow(runs)), function(i) {
      r   <- runs[i, ]
      src <- sources$id[match(dirname(r$path), sources$path)]
      tags$tr(user_cell(r), tags$td(r$run), model_cell(r$model),
        tags$td(if (r$state == "done") run_tag("Terminou", "ok")
                else tagList(run_tag(r$why, if (r$why == "Cancelada") "wait" else "bad"),
                             tags$div(class = "runs-note", r$stage))),
        when_cell(r$start),
        tags$td(class = "nowrap", duration_text(r$start, r$end)),
        tags$td(
          if (r$state == "done" && identical(r$model, "Brasil") && !is.na(src))
            tags$a(href = paste0("?source=", src), "Ver resultados"),
          if (r$state == "stopped" && nzchar(r$log))
            tags$details(tags$summary("Fim do registro"), tags$pre(r$log))))
    }))
}

make_runs_server <- function(input, output, session) {
  now <- reactiveVal(NULL)
  observe({
    req(identical(input$main_nav, "runs"))   # nothing is read while the tab is closed
    invalidateLater(RUNS_REFRESH, session)
    now(tryCatch(current_runs(), error = function(e) {
      message("Runs tab: ", conditionMessage(e))
      list(runs = NULL, queue = FALSE, at = Sys.time())
    }))
  })
  # Apart from the active runs, so an open "Fim do registro" is not closed by
  # every refresh: a reactiveVal only fires when the value changes.
  ended <- reactiveVal(NULL)
  observe({
    req(now(), input$runs_days)
    ended(list(runs = ended_runs(now()$runs, as.numeric(input$runs_days))))
  })
  output$runs_active <- renderUI({ req(now()); active_runs_ui(now()) })
  output$runs_ended  <- renderUI(ended_runs_ui(req(ended())$runs, current_sources()))
}
