# Auto-run: when a step's turn ends and the step is done, send the next
# step's request without waiting for the author. Optional steps run too,
# unless the author skipped them. It stops wherever the author has to decide
# something, and after a few turns in a row. Several treehouse windows may
# be open: a lock lets one look at a time, and a turn still running in
# another window is waited for.

auto_max <- 6L                       # turns in a row before it stops
auto_never <- c("plan", "lang")      # steps the author always starts
auto_note <- "\n\n\uff08\u81ea\u52d5\u63a5\u7e8c\uff1a\u53ea\u505a\u9019\u4e00\u6b65\uff0c\u505a\u5b8c\u5c31\u505c\uff0c\u4e0d\u5fc5\u554f\u6211\u8981\u4e0d\u8981\u7e7c\u7e8c\uff1b\u9047\u5230\u8981\u6211\u6c7a\u5b9a\u7684\u4e8b\uff0c\u505c\u4e0b\u4f86\u5217\u51fa\u4f86\u3002\uff09"

auto_file <- function(dir) file.path(dir, "auto.json")

auto_get <- function(dir) {
  f <- auto_file(dir)
  a <- if (file.exists(f)) tryCatch(read_json_file(f), error = function(e) list()) else list()
  a$on <- isTRUE(a$on)
  a$count <- as.integer(a$count %||% 0L)
  a
}

#' Turn auto-run on or off for a project
#' @param path The project folder.
#' @param on TRUE or FALSE.
#' @keywords internal
auto_set <- function(path, on) {
  dir <- chat_dir(path)
  # the turns before it was turned on are not news: it starts with the
  # next step the author runs, as the switch says
  turns <- chat_turns(dir)
  a <- list(on = isTRUE(on), count = 0L,
            seen = if (length(turns)) turns[length(turns)] else "", note = NULL)
  write_json_file(a, auto_file(dir))
  invisible(a)
}

# say where it stopped; with off = TRUE it is also turned off
auto_stop <- function(dir, a, note, off = FALSE) {
  a$note <- note
  if (off) a$on <- FALSE
  write_json_file(a, auto_file(dir))
  invisible(a)
}

#' Send the next step in every project that has auto-run on
#'
#' Called with the job loop every ten seconds. A project moves on only when
#' its last turn ended cleanly (no refused call, no command left waiting for
#' a button, no job running), the step that turn worked on is now done, and
#' the next step is one Claude can start alone.
#' @keywords internal
auto_check <- function() {
  for (f in Sys.glob(file.path(th_home(), "projects", "*", "auto.json")))
    tryCatch(auto_check_one(dirname(f)), error = function(e) NULL)
  invisible(TRUE)
}

# Several treehouse windows may be open; each checks every ten seconds.
# Only one at a time may look and send: the others wait for the next round.
auto_lock <- function(dir) {
  lk <- file.path(dir, "auto.lock")
  if (dir.exists(lk)) {
    age <- as.numeric(difftime(Sys.time(), file.mtime(lk), units = "secs"))
    if (is.na(age) || age < 120) return(FALSE)
    unlink(lk, recursive = TRUE)
  }
  dir.create(lk, showWarnings = FALSE)
}

auto_check_one <- function(dir) {
  a <- auto_get(dir)
  if (!a$on) return(invisible())
  if (!auto_lock(dir)) return(invisible())
  on.exit(unlink(file.path(dir, "auto.lock"), recursive = TRUE), add = TRUE)
  a <- auto_get(dir)
  if (!a$on) return(invisible())
  pf <- file.path(dir, "path.txt")
  if (!file.exists(pf)) return(invisible())
  path <- read_lines_utf8(pf)[1]
  if (!dir.exists(path)) return(invisible())
  if (remote_active(dir) || chat_check(path) || jobs_busy(dir)) return(invisible())
  turns <- chat_turns(dir)
  if (!length(turns)) return(invisible())
  last <- turns[length(turns)]
  if (identical(a$seen, last)) return(invisible())
  m <- read_json_file(turn_files(dir, last)$meta)
  # a turn another window runs is still running here: wait for it
  if (identical(m$status, "running")) return(invisible())
  a$seen <- last
  if (!identical(m$origin, "auto")) a$count <- 0L
  if (identical(m$subtype, "error_max_budget_usd"))
    return(auto_stop(dir, a, "\u4e0a\u4e00\u8f2a\u8d85\u904e\u6bcf\u4e00\u8f2a\u7684\u9810\u7b97\u800c\u505c\u4e0b\uff08\u5c0d\u8a71\u7684\u8a2d\u5b9a\u53ef\u4ee5\u8abf\u9ad8\uff09\uff1b\u518d\u6309\u4e00\u6b21\u9019\u4e00\u6b65\u7684\u300c\u57f7\u884c\u300d\u63a5\u8457\u505a\u3002"))
  if (!identical(m$status, "done"))
    return(auto_stop(dir, a, "\u4e0a\u4e00\u8f2a\u6c92\u6709\u8dd1\u5b8c\uff0c\u770b\u5c0d\u8a71\u3002"))
  if (summary_needs_author(m$summary))
    return(auto_stop(dir, a, paste0("\u7b49\u4f60\u6c7a\u5b9a\uff1a",
      m$summary$ask %||% m$summary$result %||% "\u770b\u5c0d\u8a71\u6700\u5f8c\u7684\u5361\u7247\u3002")))
  if (length(m$denials))
    return(auto_stop(dir, a, "\u6709\u52d5\u4f5c\u88ab\u64cb\u4e0b\u4f86\uff0c\u770b\u5c0d\u8a71\u3002"))
  if (any(vapply(m$jobs %||% list(), function(j) !identical(j$state, "started"), TRUE)))
    return(auto_stop(dir, a, "\u6709\u80cc\u666f\u5de5\u4f5c\u5728\u7b49\u4f60\u6309\u6309\u9215\uff0c\u770b\u5c0d\u8a71\u3002"))

  p <- read_project(path)
  if (!identical(p$state, "ok")) return(auto_stop(dir, a, "\u8b80\u4e0d\u5230 plan.md\u3002"))
  s <- flow_steps(p)
  metas <- lapply(turns, function(t) read_json_file(turn_files(dir, t)$meta))
  steps <- turn_steps(metas, s)
  steps <- steps[!is.na(steps)]
  if (!length(steps)) return(auto_stop(dir, a, "\u5148\u6309\u4e00\u6b21\u67d0\u4e00\u6b65\u7684\u300c\u57f7\u884c\u300d\uff0c\u4e4b\u5f8c\u5c31\u6703\u81ea\u52d5\u63a5\u4e0b\u53bb\u3002"))
  was <- steps[length(steps)]
  i <- which(s$current)
  if (!s$done[match(was, s$id)] || (length(i) && identical(s$id[i], was)))
    return(auto_stop(dir, a, paste0("\u300c", s$label[match(was, s$id)],
                                    "\u300d\u9084\u6c92\u5b8c\u6210\uff1aClaude \u53ef\u80fd\u5728\u7b49\u4f60\u56de\u7b54\u6216\u6c7a\u5b9a\uff0c\u770b\u5c0d\u8a71\u3002")))
  if (!length(i)) return(auto_stop(dir, a, "\u5168\u90e8\u6b65\u9a5f\u90fd\u505a\u5b8c\u4e86\u3002", off = TRUE))
  if (s$act[i] != "send" || s$id[i] %in% auto_never)
    return(auto_stop(dir, a, paste0("\u4e0b\u4e00\u6b65\u300c", s$label[i], "\u300d\u8981\u4f60\u81ea\u5df1\u4f86\u3002")))
  if (a$count >= auto_max)
    return(auto_stop(dir, a, sprintf("\u5df2\u7d93\u9023\u8dd1 %d \u8f2a\uff0c\u5148\u505c\u4e0b\u4f86\u7d66\u4f60\u770b\u3002", auto_max), off = TRUE))

  turn <- tryCatch(chat_send(path, paste0(s$prompt[i], auto_note),
                             step = s$id[i], origin = "auto"), error = function(e) e)
  if (inherits(turn, "error"))
    return(auto_stop(dir, a, paste0("\u9001\u4e0d\u51fa\u4e0b\u4e00\u6b65\uff1a", conditionMessage(turn))))
  a$count <- a$count + 1L
  a$seen <- turn
  a$note <- paste0("\u6b63\u5728\u505a\u300c", s$label[i], "\u300d\u3002")
  write_json_file(a, auto_file(dir))
  invisible(turn)
}

# the switch above the steps, with where auto-run stands
auto_ui <- function(a) {
  if (is.null(a)) return(NULL)
  htmltools::div(class = paste("th-auto", if (a$on) "th-auto-on"),
    htmltools::tags$label(
      htmltools::tags$input(type = "checkbox", checked = if (a$on) NA,
        onchange = "Shiny.setInputValue('auto_toggle', {on: this.checked, n: Math.random()}, {priority: 'event'})"),
      htmltools::strong(" \u81ea\u52d5\u63a5\u7e8c"),
      "\uff1a\u4e00\u6b65\u505a\u5b8c\uff0c\u81ea\u52d5\u9001\u51fa\u4e0b\u4e00\u6b65\uff08\u9078\u586b\u7684\u4e5f\u505a\uff0c\u4e0d\u505a\u5c31\u5148\u6309\u300c\u8df3\u904e\u300d\uff09\uff1b\u9047\u5230\u8981\u4f60\u6c7a\u5b9a\u7684\u4e8b\u6703\u505c\uff0c\u6700\u591a\u9023\u8dd1 ", auto_max, " \u8f2a\u3002"),
    if (!is.null(a$note) && nzchar(a$note)) htmltools::div(class = "th-auto-note", a$note)
    else if (a$on) htmltools::div(class = "th-auto-note", "\u958b\u8457\u3002\u6309\u4e00\u6b21\u67d0\u4e00\u6b65\u7684\u300c\u57f7\u884c\u300d\u958b\u59cb\u3002"))
}
