# Long runs that outlive a chat turn.
#
# A chat turn is one `claude -p` process, and anything Claude starts in the
# background ends with it. So Claude does not start a long script itself: it
# ends its reply with a line `treehouse-job: Rscript analysis/x.R`, and
# treehouse runs that command in the project folder, apart from the turn.
# When it ends, treehouse sends Claude a message with the exit status and the
# last lines of the output, and Claude carries on.
#
# A job is two files under ~/.treehouse/projects/<id>/jobs/: NNNN.json and
# NNNN.log. Jobs keep running when the treehouse window closes; the message
# goes out once treehouse runs again.

job_marker <- "(?m)^[ \t>*_`]*treehouse-job:[ \t]*`?([^`\r\n]+?)`?[ \t]*$"

# the commands Claude asked treehouse to run, from the text of its reply
job_requests <- function(text) {
  text <- paste(unlist(text), collapse = "\n")
  if (!nzchar(text)) return(character())
  m <- regmatches(text, gregexpr(job_marker, text, perl = TRUE))[[1]]
  unique(trimws(sub(job_marker, "\\1", m, perl = TRUE)))
}

# the marker lines are for treehouse, not for the reader
strip_job_lines <- function(text) gsub(paste0(job_marker, "\n?"), "", text, perl = TRUE)

# Rscript or quarto, one command, nothing a shell would treat specially
job_command_ok <- function(cmd) grepl("^(Rscript|quarto)[ \t]+[^;&|<>`$\r\n]+$", cmd)

# allowed without asking: R is allowed in the settings, or the user allowed
# this exact call in the turn that asked for it
job_allowed <- function(cmd, cfg, extra = character()) {
  rules <- unlist(extra)
  isTRUE(cfg$run_r) || paste0("Bash(", cmd, ")") %in% rules ||
    any(rules == paste0("Bash(", sub("[ \t].*$", "", cmd), ":*)"))
}

jobs_dir <- function(dir) {
  d <- file.path(dir, "jobs")
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

job_files <- function(dir, id) {
  b <- file.path(jobs_dir(dir), id)
  list(meta = paste0(b, ".json"), log = paste0(b, ".log"))
}

job_ids <- function(dir) {
  f <- list.files(file.path(dir, "jobs"), "^\\d{4}\\.json$")
  sort(sub("\\.json$", "", f))
}

job_list <- function(dir) lapply(job_ids(dir), function(id) read_json_file(job_files(dir, id)$meta))

th_state$jobs <- list()   # "<dir>/<id>" -> processx process

# the program and its arguments
job_argv <- function(cmd) {
  parts <- scan(text = cmd, what = "", quiet = TRUE)
  prog <- switch(parts[1],
    Rscript = file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"),
    quarto = quarto_bin(),
    "")
  list(prog = prog, args = parts[-1])
}

#' Run a command for Claude, apart from the chat turn
#' @param path The project folder.
#' @param cmd The command, `Rscript ...` or `quarto ...`.
#' @param turn The chat turn that asked for it.
#' @return The job id, as text.
#' @keywords internal
job_start <- function(path, cmd, turn = "") {
  path <- norm_path(path)
  if (!job_command_ok(cmd)) stop("treehouse runs only Rscript and quarto commands.", call. = FALSE)
  dir <- chat_dir(path)
  if (any(vapply(job_list(dir), function(j) identical(j$status, "running") && identical(j$cmd, cmd), logical(1))))
    stop("This command is already running.", call. = FALSE)
  a <- job_argv(cmd)
  if (!nzchar(a$prog %||% "")) stop("Cannot find the program for: ", cmd, call. = FALSE)
  ids <- job_ids(dir)
  id <- sprintf("%04d", if (length(ids)) as.integer(max(ids)) + 1L else 1L)
  f <- job_files(dir, id)
  px <- processx::process$new(a$prog, a$args, wd = path, stdout = f$log, stderr = "2>&1",
                              env = chat_env(), cleanup = FALSE, cleanup_tree = FALSE)
  pid <- px$get_pid()
  write_json_file(list(id = id, cmd = cmd, turn = turn, status = "running",
                       started = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                       pid = pid, created = job_created(pid), notified = FALSE), f$meta)
  th_state$jobs[[job_key(dir, id)]] <- px
  id
}

# the key of a running job's process: the same folder can be written with
# \ or / (on Windows Sys.glob() and chat_dir() differ), so normalise it
job_key <- function(dir, id) file.path(norm_path(dir), id)

# when a process started, to tell it from a later one with the same pid
job_created <- function(pid) {
  if (!requireNamespace("ps", quietly = TRUE)) return(NA_real_)
  tryCatch(as.numeric(ps::ps_create_time(ps::ps_handle(as.integer(pid)))), error = function(e) NA_real_)
}

job_alive <- function(dir, j) {
  px <- th_state$jobs[[job_key(dir, j$id)]]
  if (!is.null(px)) return(isTRUE(tryCatch(px$is_alive(), error = function(e) FALSE)))
  # started before treehouse last restarted: look the pid up
  if (is.null(j$pid) || !requireNamespace("ps", quietly = TRUE)) return(FALSE)
  now <- job_created(j$pid)
  !is.na(now) && (is.null(j$created) || is.na(j$created) || abs(now - as.numeric(j$created)) < 1)
}

#' Stop a job
#' @param path The project folder.
#' @param id The job id.
#' @keywords internal
job_stop <- function(path, id) {
  dir <- chat_dir(path)
  f <- job_files(dir, id)
  j <- read_json_file(f$meta)
  if (!identical(j$status, "running")) return(invisible(FALSE))
  px <- th_state$jobs[[job_key(dir, id)]]
  if (!is.null(px)) tryCatch(px$kill_tree(), error = function(e) tryCatch(px$kill(), error = function(e) NULL))
  else if (job_alive(dir, j)) tryCatch(ps::ps_kill(ps::ps_handle(as.integer(j$pid))), error = function(e) NULL)
  j$status <- "stopped"; j$ended <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  j$notified <- TRUE   # the user stopped it; Claude hears it from them
  write_json_file(j, f$meta)
  th_state$jobs[[job_key(dir, id)]] <- NULL
  invisible(TRUE)
}

log_tail <- function(file, n = 30) {
  if (!file.exists(file)) return(character())
  x <- tryCatch(read_lines_utf8(file), error = function(e) character())
  utils::tail(x, n)
}

job_minutes <- function(j) {
  t0 <- as.POSIXct(j$started %||% NA, format = "%Y-%m-%d %H:%M:%S")
  t1 <- as.POSIXct(j$ended %||% format(Sys.time(), "%Y-%m-%d %H:%M:%S"), format = "%Y-%m-%d %H:%M:%S")
  if (is.na(t0) || is.na(t1)) return(NA_integer_)
  as.integer(round(as.numeric(difftime(t1, t0, units = "mins"))))
}

# the message that tells Claude a job ended
job_message <- function(j, tail) {
  how <- if (is.null(j$exit)) "treehouse \u91cd\u958b\u904e\uff0c\u4e0d\u77e5\u9053\u7d50\u675f\u78bc"
         else if (identical(as.integer(j$exit), 0L)) "\u7d50\u675f\u78bc 0"
         else paste0("\u7d50\u675f\u78bc ", j$exit, "\uff0c\u51fa\u932f\u4e86")
  paste0("treehouse \u5728\u80cc\u666f\u8dd1\u7684 `", j$cmd, "` \u7d50\u675f\u4e86\uff08", how, "\uff0c\u7528\u4e86 ",
         job_minutes(j), " \u5206\u9418\uff09\u3002",
         if (length(tail)) paste0("\u8f38\u51fa\u7684\u6700\u5f8c\u5e7e\u884c\uff1a\n\n```\n", paste(tail, collapse = "\n"), "\n```\n\n")
         else "\u6c92\u6709\u8f38\u51fa\u3002",
         "\u8acb\u8b80\u5b83\u5beb\u51fa\u7684\u6a94\u6848\uff0c\u63a5\u8457\u505a\u525b\u624d\u7684\u4e8b\u3002")
}

#' Look after the jobs of every project
#'
#' Marks ended jobs and tells Claude about each one, once no turn is running
#' in that project. Safe to call often.
#' @keywords internal
jobs_check <- function() {
  metas <- Sys.glob(file.path(th_home(), "projects", "*", "jobs", "*.json"))
  for (mf in metas) {
    j <- read_json_file(mf)
    if (isTRUE(j$notified) || is.null(j$id)) next
    dir <- dirname(dirname(mf))
    if (identical(j$status, "running")) {
      if (job_alive(dir, j)) next
      px <- th_state$jobs[[job_key(dir, j$id)]]
      ex <- if (!is.null(px)) tryCatch(px$get_exit_status(), error = function(e) NULL)
      j$exit <- ex
      j$status <- if (is.null(ex)) "ended" else if (identical(as.integer(ex), 0L)) "done" else "failed"
      j$ended <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      th_state$jobs[[job_key(dir, j$id)]] <- NULL
      write_json_file(j, mf)
    }
    pf <- file.path(dir, "path.txt")
    if (!file.exists(pf)) next
    path <- read_lines_utf8(pf)[1]
    # a chat on the phone cannot be told; it waits until it comes back
    if (!dir.exists(path) || chat_running(dir) || remote_active(dir)) next
    msg <- job_message(j, log_tail(job_files(dir, j$id)$log))
    res <- tryCatch(chat_send(path, msg, origin = "job"), error = function(e) e)
    j$notified <- TRUE
    if (inherits(res, "error")) j$notify_error <- conditionMessage(res) else j$notified_turn <- res
    write_json_file(j, mf)
  }
  invisible(TRUE)
}

# checked every ten seconds for as long as the app runs, open browser or not
jobs_loop <- function() {
  if (isTRUE(th_state$jobs_loop)) return(invisible())
  th_state$jobs_loop <- TRUE
  # Shiny's own timer (kit_every), not later::later()
  kitDesign::kit_every(10000, function() {
    tryCatch(jobs_check(), error = function(e) NULL)
    tryCatch(auto_check(), error = function(e) NULL)
  }, session = NULL, on_error = function(e) NULL)
  invisible()
}

# What happened to the commands a finished turn asked for
jobs_from_turn <- function(path, turn, text, extra, cfg = chat_config()) {
  lapply(job_requests(text), function(cmd) {
    if (!job_command_ok(cmd)) return(list(cmd = cmd, state = "bad"))
    if (!job_allowed(cmd, cfg, extra)) return(list(cmd = cmd, state = "ask"))
    id <- tryCatch(job_start(path, cmd, turn), error = function(e) e)
    if (inherits(id, "error")) list(cmd = cmd, state = "error", error = conditionMessage(id))
    else list(cmd = cmd, state = "started", id = id)
  })
}

job_state_label <- c(running = "\u8dd1\u4e2d", done = "\u8dd1\u5b8c\u4e86", failed = "\u51fa\u932f", ended = "\u7d50\u675f\u4e86",
                     stopped = "\u5df2\u505c\u6b62")

# under a turn: what became of the commands it asked for
turn_jobs_ui <- function(jobs, turn, latest) {
  if (!length(jobs)) return(NULL)
  kitDesign::kit_chat_alert(NULL, warn = FALSE,
    lapply(seq_along(jobs), function(i) {
      j <- jobs[[i]]
      switch(j$state,
        started = htmltools::div("\u5df2\u4ea4\u7d66 treehouse \u5728\u80cc\u666f\u8dd1\uff1a", htmltools::code(j$cmd),
                                 "\u3002\u8dd1\u5b8c\u6703\u81ea\u52d5\u544a\u8a34 Claude\uff0c\u95dc\u6389\u9019\u500b\u8996\u7a97\u4e5f\u6703\u7e7c\u7e8c\u8dd1\u3002"),
        ask = htmltools::div("Claude \u60f3\u5728\u80cc\u666f\u8dd1\uff1a", htmltools::code(j$cmd), " ",
          if (latest) htmltools::tags$button(type = "button", class = "btn btn-sm btn-outline-warning th-allow",
            onclick = sprintf("Shiny.setInputValue('chat_job', {turn: %s, i: %d, n: Math.random()}, {priority: 'event'})",
                              js_quote(turn), i),
            "\u5728\u80cc\u666f\u8dd1")),
        bad = htmltools::div("treehouse \u53ea\u4ee3\u8dd1 Rscript \u548c quarto\uff0c\u9019\u500b\u6c92\u6709\u8dd1\uff1a", htmltools::code(j$cmd)),
        htmltools::div("\u6c92\u80fd\u5728\u80cc\u666f\u8dd1 ", htmltools::code(j$cmd), "\uff1a", j$error %||% ""))
    }))
}

# above the input: the jobs of this project that run now or ended lately
jobs_ui <- function(dir) {
  js <- Filter(function(j) identical(j$status, "running") || !isTRUE(j$notified), job_list(dir))
  if (!length(js)) return(NULL)
  kitDesign::kit_chat_alert("\u80cc\u666f\u57f7\u884c", warn = FALSE,
    lapply(js, function(j) htmltools::div(
      htmltools::code(j$cmd), " \u00b7 ", job_state_label[[j$status]] %||% j$status,
      " \u00b7 ", job_minutes(j), " \u5206\u9418",
      if (identical(j$status, "running")) htmltools::tags$button(type = "button",
        class = "btn btn-sm btn-outline-secondary th-allow",
        onclick = sprintf("Shiny.setInputValue('chat_job_stop', {id: %s, n: Math.random()}, {priority: 'event'})",
                          js_quote(j$id)),
        "\u505c\u6b62"))))
}
