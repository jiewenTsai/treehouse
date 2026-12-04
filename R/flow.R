# The three phases of mentor, as steps with a button each.
#
# A step is done when the project's files say so (a gate in plan.md, a file
# in paper/). The button does not run anything itself: it opens the chat
# panel and sends the step's request to Claude, who runs mentor. The
# assembly step only opens the export tab, where the Word file is made.

# The writing language: plan.md's "Writing language", else the
# lang of paper/main.qmd. NA when neither says.
manuscript_lang <- function(p) {
  # "Writing language" since mentor 8.4; "Manuscript language" before
  x <- grep("^(Writing|Manuscript) language:", p$plan$raw %||% character(), value = TRUE)[1]
  if (!is.na(x)) {
    v <- trimws(sub("^(Writing|Manuscript) language:\\s*", "", x))
    v <- trimws(sub("[ (\uff08].*$", "", v))
    if (nzchar(v) && !grepl("^\\[", v)) return(v)
  }
  q <- file.path(p$path, "paper", "main.qmd")
  if (file.exists(q)) {
    l <- grep("^lang:", read_lines_utf8(q), value = TRUE)[1]
    if (!is.na(l)) return(trimws(gsub("[\"']", "", sub("^lang:", "", l))))
  }
  NA_character_
}

lang_label <- function(x) {
  if (is.na(x)) return("\u9084\u6c92\u5b9a")
  if (grepl("^zh", x, ignore.case = TRUE)) return(paste0("\u4e2d\u6587\uff08", x, "\uff09"))
  if (grepl("^en", x, ignore.case = TRUE)) return(paste0("\u82f1\u6587\uff08", x, "\uff09"))
  x
}

#' The steps of the three phases for one project
#'
#' @param p A project from [read_project()].
#' @return A data frame: phase, id, label, done, prompt (the request sent to
#'   Claude; "" for the assembly step, which opens the export tab), current.
#' @keywords internal
flow_steps <- function(p) {
  started <- identical(p$state, "ok")
  g <- p$plan$gates %||% data.frame(gate = character(), state = character())
  ok <- function(k) {
    i <- match(k, g$gate)
    !is.na(i) && gate_kind(g$state[i]) == "ok"
  }
  decided <- !is.na(p$plan$decision$exit %||% NA) ||
    (!is.na(match("decision", g$gate)) && gate_kind(g$state[match("decision", g$gate)]) %in% c("ok", "other"))
  has <- function(f) started && file.exists(file.path(p$path, "paper", f))
  # the idea step is done once a framing is chosen: a framing file, or a
  # DECISION line about the framing in log.md
  lg <- p$log
  framed <- started && (any(file.exists(file.path(p$path, framing_files))) ||
    (!is.null(lg) && any(lg$type == "DECISION" & !lg$withdrawn &
                         grepl("framing", lg$part, ignore.case = TRUE))))
  lang <- if (started) manuscript_lang(p) else NA_character_
  ph <- p$plan$phase$number %||% NA
  # the plan is ready for Gate 1 once it has a top and a kill leaf with a
  # test; the blank template (an empty TOP line, "1a test:") does not count
  filled <- function(x) !is.na(x) & nzchar(trimws(x)) & !grepl("^\\[", trimws(x))
  planned <- started && isTRUE(filled(p$plan$top %||% NA)) &&
    isTRUE(any(p$leaves$kill & filled(p$leaves$test)))
  s <- data.frame(
    phase = c(0, 0, 1, 1, 1, 1, 1, 2, 2, 2, 2, 2, 2, 3, 3, 4),
    id = c("create", "idea", "plan", "gate1", "kill", "leaves", "pyramid",
           "lang", "dots", "write", "adversarial", "gate4", "word",
           "polish", "gate5", "close"),
    label = c(
      "\u5efa\u7acb\u5c08\u6848\u8cc7\u6599\u593e",
      "\u69cb\u60f3\uff1a\u548c Claude \u8ac7\u4f60\u7684\u60f3\u6cd5\uff0c\u9078\u5b9a framing",
      "\u8a08\u756b\uff1a\u6bcd\u8ad6\u6587\u3001\u5dee\u7570\u3001\u5047\u8a2d\u6a39\u3001\u9580\u6abb",
      "\u95dc\u5361 1",
      "\u8dd1\u95dc\u9375\u8449\u5b50\uff0c\u505a\u6c7a\u7b56\u9ede",
      "\u8dd1\u5176\u4ed6\u8449\u5b50\uff0c\u5831\u544a\u8207\u5716\uff0c\u95dc\u5361 2",
      "\u91d1\u5b57\u5854\u5927\u7db1\uff0c\u95dc\u5361 3\uff08\u51cd\u7d50\uff09",
      paste0("\u5beb\u4f5c\u8a9e\u8a00\uff1a", lang_label(lang)),
      "\u9ede\u53e5\uff08\u9aa8\u67b6\uff09\u8207\u9aa8\u67b6\u8b80",
      "\u5beb\u6bb5\u843d",
      "\u5c0d\u6297\u6aa2\u67e5",
      "\u51b7\u8b80\uff0c\u95dc\u5361 4",
      "\u7d44\u88dd Word",
      "\u4f60\u6539 Word\uff0c\u4ea4\u56de\u4f86\uff0cClaude \u4f75\u56de\u4e26\u6f64\u7a3f",
      "\u95dc\u5361 5\uff0c\u6295\u7a3f",
      "\u6295\u7a3f\u5f8c\u6536\u5c3e\uff1a\u5c01\u5b58\uff0c\u6216\u5f9e treehouse \u79fb\u9664"),
    done = c(TRUE, framed, planned, ok("1"), decided, ok("2"), ok("3"),
             !is.na(lang), has("dots.md"), has("main.qmd"), has("adversarial-report.md"),
             ok("4"), !is.na(ph) && ph >= 3,
             ok("5"), ok("5"), FALSE),
    prompt = c(
      "",
      "\u6211\u6709\u4e00\u500b\u7814\u7a76\u60f3\u6cd5\uff0c\u8acb\u7528 mentor-framing \u5e6b\u6211\u770b\u9019\u7b97\u4e0d\u7b97\u4e00\u7bc7\u8ad6\u6587\u3001\u8b80\u8005\u6703\u5e36\u8d70\u4ec0\u9ebc\uff1a",
      "\u7528 mentor \u505a\u7b2c 1 \u671f\u7684\u8a08\u756b\uff1a\u6bcd\u8ad6\u6587\u3001\u5dee\u7570\u3001\u5047\u8a2d\u6a39\u548c\u9580\u6abb\uff0c\u505a\u5230\u53ef\u4ee5\u8dd1\u95dc\u5361 1\u3002\u6bcf\u6b21\u6700\u591a\u554f\u6211\u4e09\u500b\u554f\u984c\u3002",
      "\u7528\u4e00\u500b\u65b0\u7684\u4e0a\u4e0b\u6587\uff08subagent\uff0c\u6a21\u578b\u7528 sonnet\uff09\u8dd1 mentor-testing\uff0c\u53ea\u7d66\u5b83\u8981\u6e2c\u7684\u6a94\u6848\u548c\u4e0a\u6b21\u8dd1\u95dc\u5361\u4e4b\u5f8c\u6539\u904e\u7684\u6a94\u6848\u6e05\u55ae\uff0c\u4e0d\u7d66\u9019\u6bb5\u5c0d\u8a71\uff1b\u8dd1\u95dc\u5361 1\uff0c\u7d50\u679c\u5beb\u56de plan.md \u7684\u95dc\u5361\u8868\uff0c\u518d\u544a\u8a34\u6211\u54ea\u4e9b\u6c92\u904e\u3001\u8981\u88dc\u4ec0\u9ebc\u3002",
      "\u8dd1\u95dc\u9375\u8449\u5b50\uff1a\u5beb\u7a0b\u5f0f\u3001\u8dd1\u3001\u5c0d\u7167\u9580\u6abb\uff0c\u7136\u5f8c\u548c\u6211\u4e00\u8d77\u505a\u6c7a\u7b56\u9ede\uff08GO\u3001NARROW\u3001PIVOT\u3001STOP\uff09\u3002",
      "\u7167\u5047\u8a2d\u6a39\u8dd1\u5176\u4ed6\u8449\u5b50\uff0c\u7d50\u679c\u5beb\u9032\u5831\u544a\uff0c\u6bcf\u5f35\u5716\u9644\u8cc7\u6599\u548c\u7a0b\u5f0f\uff0c\u7136\u5f8c\u8dd1\u95dc\u5361 2\u3002",
      "\u628a\u5047\u8a2d\u6a39\u8f49\u6210\u91d1\u5b57\u5854\u5927\u7db1\u7d66\u6211\u770b\uff1b\u6211\u78ba\u8a8d\u5f8c\u8dd1\u95dc\u5361 3\uff0c\u51cd\u7d50\u3002",
      "\u554f\u6211\u7528\u54ea\u7a2e\u8a9e\u8a00\u5beb\u7a3f\uff08\u5beb\u4f5c\u8a9e\u8a00\uff0c\u53ef\u4ee5\u548c\u6295\u7a3f\u8a9e\u8a00\u4e0d\u540c\uff1b\u8f38\u51fa\u8a9e\u8a00\u7d44\u88dd Word \u6642\u518d\u9078\uff0c\u53e6\u4e00\u7a2e\u8a9e\u8a00\u7531\u4f60\u7ffb\u6210\u5c0d\u7167\u7a3f\uff09\uff0c\u5beb\u9032 plan.md \u7684 Writing language\u3002",
      "\u958b\u59cb\u7b2c 2 \u671f\uff1a\u5f9e\u51cd\u7d50\u7684\u91d1\u5b57\u5854\u5beb\u6bcf\u6bb5\u7684\u9ede\u53e5\u548c\u4f50\u8b49\uff08paper/dots.md\uff09\uff0c\u505a\u9aa8\u67b6\u8b80\uff0c\u628a\u7d50\u679c\u7d66\u6211\u770b\u3002",
      "\u7167\u9ede\u53e5\u5beb\u6bb5\u843d\uff1aresults\u3001method\u3001discussion\u3001introduction\u3001abstract\u3002\u7528 plan.md \u7684\u7a3f\u4ef6\u8a9e\u8a00\uff0cmain.qmd \u7684 lang \u7167\u5b83\u8a2d\u3002",
      "\u505a\u5c0d\u6297\u6aa2\u67e5\uff08\u6bcf\u500b\u89d2\u8272\u4e09\u6b21\u3001\u5404\u81ea\u65b0\u7684\u4e0a\u4e0b\u6587\uff09\uff0c\u5831\u544a\u5beb\u5728 paper/adversarial-report.md\uff0c\u8981\u6211\u6c7a\u5b9a\u7684\u5217\u51fa\u4f86\u3002",
      "\u7528\u65b0\u7684\u4e0a\u4e0b\u6587\uff08subagent\uff09\u4ee5 mentor-coldread \u51b7\u8b80\u7a3f\u5b50\uff1b\u7136\u5f8c\u7528\u4e00\u500b\u65b0\u7684\u4e0a\u4e0b\u6587\uff08subagent\uff0c\u6a21\u578b\u7528 sonnet\uff09\u8dd1 mentor-testing\uff0c\u53ea\u7d66\u5b83\u8981\u6e2c\u7684\u6a94\u6848\u548c\u4e0a\u6b21\u8dd1\u95dc\u5361\u4e4b\u5f8c\u6539\u904e\u7684\u6a94\u6848\u6e05\u55ae\uff0c\u4e0d\u7d66\u9019\u6bb5\u5c0d\u8a71\uff1b\u8dd1\u95dc\u5361 4\u3002",
      "",
      "\u6211\u6539\u597d\u7a3f\u5b50\u4e86\uff0c\u5e6b\u6211\u6f64\u7a3f\uff1a\u4e0d\u6539\u4e3b\u5f35\u548c\u6578\u5b57\uff0c\u53ea\u6539\u8868\u9054\u3002",
      "\u7528\u4e00\u500b\u65b0\u7684\u4e0a\u4e0b\u6587\uff08subagent\uff0c\u6a21\u578b\u7528 sonnet\uff09\u8dd1 mentor-testing\uff0c\u53ea\u7d66\u5b83\u8981\u6e2c\u7684\u6a94\u6848\u548c\u4e0a\u6b21\u8dd1\u95dc\u5361\u4e4b\u5f8c\u6539\u904e\u7684\u6a94\u6848\u6e05\u55ae\uff0c\u4e0d\u7d66\u9019\u6bb5\u5c0d\u8a71\uff1b\u8dd1\u95dc\u5361 5\uff08\u53ef\u4ee5\u6295\u4e86\u55ce\uff09\u3002",
      ""),
    stringsAsFactors = FALSE)
  # how the step's button acts: send the request, fill the chat box for the
  # author to finish, open the export tab, open the project dialog, or none
  s$act <- ifelse(s$id == "create", "none", ifelse(s$id == "idea", "fill",
    ifelse(s$id == "word", "export", ifelse(s$id == "close", "manage",
    ifelse(s$id == "polish", "paper", "send")))))
  # optional at this rigor level, or skipped by the author (a SKIP line in
  # log.md, or a gate marked skipped); a skipped step counts as passed
  s$optional <- s$id %in% rigor_optional[[if (started) paper_rigor(p) else "standard"]]
  gskip <- vapply(s$id, function(id) {
    k <- step_gates[id]
    i <- if (is.na(k)) NA else match(k, g$gate)
    !is.na(i) && gate_kind(g$state[i]) == "skip"
  }, TRUE)
  s$skipped <- s$optional & !s$done & (s$id %in% (if (started) step_skips(p) else character()) | gskip)
  # the current step: the first one not done and not skipped; an optional
  # one counts only while no later step is done (else it was passed over)
  later_done <- rev(cumsum(rev(s$done))) - s$done > 0
  s$current <- FALSE
  i <- which(!s$done & !s$skipped & !(s$optional & later_done))[1]
  if (!is.na(i)) s$current[i] <- TRUE
  s
}

framing_files <- c("framings.md", "framing.md", "paper/framings.md")

phase_names <- c("0" = "\u958b\u59cb", "1" = "\u7b2c 1 \u671f \u63a2\u7d22\uff08\u2264 21 \u5929\uff09",
                 "2" = "\u7b2c 2 \u671f \u5f62\u6210\uff081 \u5929\uff09",
                 "3" = "\u7b2c 3 \u671f \u4fee\u8a02\uff08\u7d04 1 \u9031\uff09",
                 "4" = "\u7d50\u675f")
phase_hints <- c(
  "0" = "\u5148\u548c Claude \u628a\u60f3\u6cd5\u8ac7\u6e05\u695a\uff0c\u518d\u9032\u8a08\u756b\u3002",
  "1" = "\u5148\u6a39\u5f8c\u5716\uff1a\u5716\u8868\u662f\u8dd1\u8449\u5b50\u7684\u7d50\u679c\uff0c\u4e0d\u662f\u5148\u756b\u7684\u3002",
  "2" = "\u5f9e\u51cd\u7d50\u7684\u91d1\u5b57\u5854\u9577\u51fa\u7a3f\u5b50\uff0c\u4e0d\u6539\u6a39\u548c\u6578\u5b57\u3002",
  "3" = "\u4f60\u6539\uff0cClaude \u6f64\uff1b\u6539\u6a39\u8981\u8a18 REOPEN\u3002",
  "4" = "\u8cc7\u6599\u593e\u548c\u6a94\u6848\u90fd\u4e0d\u6703\u52d5\uff0c\u53ea\u6539 treehouse \u7684\u6e05\u55ae\u3002")

# The tab of each phase: the end of the flow sits with phase 3
phase_tabs <- c("0" = "start", "1" = "p1", "2" = "p2", "3" = "p3", "4" = "p3")

#' The tab of the phase the project is in now
#'
#' The phase of the first step not yet done; a project that is not started
#' is at the start, one with every step done is in phase 3.
#' @param p A project from [read_project()].
#' @return "start", "p1", "p2" or "p3".
#' @keywords internal
current_tab <- function(p) {
  if (!identical(p$state, "ok")) return("start")
  s <- flow_steps(p)
  k <- s$phase[s$current][1]
  if (is.na(k)) return("p3")
  phase_tabs[[as.character(k)]]
}

# the gate each step ends with, so a failed gate shows on its step
step_gates <- c(gate1 = "1", leaves = "2", pyramid = "3", gate4 = "4", gate5 = "5")

#' What the last run of each step did
#'
#' A step's button sends its request as a chat message, so the turn whose
#' prompt is the step's request is that step's run. The step counts as still
#' running while that turn, or a turn or a background job after it, is
#' going and no other step was started since.
#' @param p A project from [read_project()].
#' @param s Its steps, from [flow_steps()].
#' @return One value per step: NA (never run here), "running", "done",
#'   "fail" (its gate failed), "open" (ended, step not done yet) or
#'   "broken" (the turn stopped or failed).
#' @keywords internal
step_runs <- function(p, s = flow_steps(p)) {
  out <- rep(NA_character_, nrow(s))
  if (is.null(p$path) || !dir.exists(p$path)) return(out)
  dir <- chat_dir(p$path)
  turns <- chat_turns(dir)
  if (!length(turns)) return(out)
  metas <- lapply(turns, function(t) read_json_cached(turn_files(dir, t)$meta))
  steps <- turn_steps(metas, s)
  busy <- chat_running(dir) || jobs_busy(dir)
  g <- p$plan$gates %||% data.frame(gate = character(), state = character())
  for (i in which(s$id %in% steps)) {
    k <- max(which(steps == s$id[i]))
    later <- steps[-seq_len(k)]
    if (busy && all(is.na(later))) { out[i] <- "running"; next }
    gi <- match(step_gates[s$id[i]], g$gate)
    out[i] <- if (s$done[i]) "done"
      else if (!is.na(gi) && gate_kind(g$state[gi]) == "fail") "fail"
      else if (identical(metas[[k]]$status, "done")) "open"
      else "broken"
  }
  out
}

# the step each turn carried out (NA for other messages): recorded since
# 0.17.1, found by its request before that
turn_steps <- function(metas, s) {
  sent <- s$act == "send" & nzchar(s$prompt)
  vapply(metas, function(m) {
    st <- as.character(m$step %||% NA)[1]
    if (!is.na(st) && nzchar(st)) return(st)
    i <- match(as.character(m$prompt %||% "")[1], s$prompt[sent])
    if (is.na(i)) NA_character_ else s$id[sent][i]
  }, "")
}

# a background job is running, or has ended and Claude has not heard yet
jobs_busy <- function(dir) any(vapply(job_list(dir), function(j)
  identical(j$status, "running") || !isTRUE(j$notified), TRUE))

# the tag beside a step that says how its last run went
step_badge <- function(state, gate) {
  if (is.na(state)) return(NULL)
  txt <- switch(state,
    running = "\u57f7\u884c\u4e2d\u2026",
    done = if (gate) "\u901a\u904e" else "\u5b8c\u6210",
    fail = "\u95dc\u5361\u6c92\u904e",
    open = "\u8dd1\u5b8c\u4e86\uff0c\u9084\u6c92\u5b8c\u6210",
    broken = "\u6c92\u8dd1\u5b8c")
  look <- state %in% c("fail", "open", "broken")
  htmltools::span(class = paste0("th-run th-run-", state),
    title = if (look) "\u770b\u5c0d\u8a71",
    onclick = if (look) "thChatToggle(true)",
    txt)
}

flow_ui <- function(p, phases = 0:4, runs = NULL, auto = NULL) {
  s <- flow_steps(p)
  runs <- runs %||% rep(NA_character_, nrow(s))
  s$run <- runs
  any_running <- any(runs %in% "running")
  ph <- if (identical(p$state, "ok")) p$plan$phase$number %||% NA else 0
  cur_phase <- s$phase[s$current][1]
  btn <- function(r, here) {
    cls <- function(primary) paste("btn btn-sm th-step-btn", if (primary) "btn-primary")
    switch(r$act,
      none = NULL,
      export = htmltools::tags$button(type = "button", class = paste("btn btn-sm th-step-btn", if (r$current) "btn-primary"),
        onclick = "thGoTo('p3', 'th-word')",
        "\u53bb\u7d44\u88dd"),
      manage = htmltools::tags$button(type = "button", class = "btn btn-sm th-step-btn",
        onclick = "Shiny.setInputValue('manage', Math.random(), {priority: 'event'})",
        "\u7ba1\u7406"),
      paper = htmltools::tags$button(type = "button", class = paste("btn btn-sm th-step-btn", if (r$current) "btn-primary"),
        onclick = "thGoTo('p3', 'th-return')",
        "\u4ea4\u56de\u6539\u7a3f"),
      fill = htmltools::tags$button(type = "button",
        class = paste("btn btn-sm th-fill-btn", if (r$current) "btn-primary"),
        `data-fill` = r$prompt, title = r$prompt,
        if (r$done) "\u518d\u8ac7" else "\u958b\u59cb\u8ac7"),
      send = if (any_running) NULL
      else if (r$current || (!r$done && here))
        htmltools::tags$button(type = "button", class = cls(r$current),
          `data-prompt` = r$prompt, `data-step` = r$id, title = r$prompt, "\u57f7\u884c")
      else if (r$done && here)
        htmltools::tags$button(type = "button", class = "btn btn-sm th-step-btn th-step-again",
          `data-prompt` = r$prompt, `data-step` = r$id, title = r$prompt, "\u518d\u505a\u4e00\u6b21"))
  }
  flow <- htmltools::div(class = paste("th-flow", if (length(phases) <= 2) "th-flow-one"),
    lapply(phases, function(k) {
      sk <- s[s$phase == k, ]
      here <- (!is.na(ph) && ph == k) || identical(cur_phase, k)
      htmltools::div(class = paste("th-flow-phase", if (k %in% c(0, 4)) "th-flow-end",
                                   if (here) "th-flow-here",
                                   if (all(sk$done)) "th-flow-done"),
        htmltools::div(class = "th-flow-head", phase_names[[as.character(k)]],
          if (here) htmltools::span(class = "th-flow-now", "\u73fe\u5728")),
        htmltools::div(class = "th-flow-hint", phase_hints[[as.character(k)]]),
        htmltools::tags$ol(lapply(seq_len(nrow(sk)), function(j) {
          r <- sk[j, ]
          htmltools::tags$li(class = paste(if (r$done) "th-step-done", if (r$current) "th-step-current",
                                           if (r$skipped) "th-step-skipped"),
            htmltools::span(class = "th-step-mark", if (r$done) "\u2713" else if (r$skipped) "\u2013"
                            else if (r$current) "\u25b6" else "\u25cb"),
            htmltools::span(class = "th-step-label", r$label,
              if (r$optional) htmltools::span(class = "th-step-opt",
                if (r$skipped) "\u5df2\u8df3\u904e" else "\u9078\u586b")),
            step_badge(r$run, r$id %in% names(step_gates)),
            if (!r$skipped) btn(r, here),
            skip_btn(r))
        })))
    }))
  # the rigor level sits above the steps; the auto-run switch on the tabs
  # of phases 1 to 3
  htmltools::tagList(
    if (identical(p$state, "ok") && any(phases %in% 0:1)) rigor_ui(paper_rigor(p)),
    if (any(phases %in% 1:3)) auto_ui(auto),
    flow)
}

# skip an optional step that is not done, or take a skip back
skip_btn <- function(r) {
  if (r$done || !r$optional || r$id %in% c("create", "close")) return(NULL)
  undo <- isTRUE(r$skipped)
  htmltools::tags$button(type = "button", class = "btn btn-sm th-step-btn th-step-skip",
    title = if (undo) "\u6539\u56de\u8981\u505a\u9019\u4e00\u6b65" else "\u9019\u4e00\u6b65\u662f\u9078\u586b\uff0c\u53ef\u4ee5\u8df3\u904e",
    onclick = sprintf("Shiny.setInputValue('step_skip', {id: '%s', undo: %s, n: Math.random()}, {priority: 'event'})",
                      r$id, if (undo) "true" else "false"),
    if (undo) "\u6062\u5fa9" else "\u8df3\u904e")
}

# the three rigor levels, the current one marked
rigor_ui <- function(level) {
  htmltools::div(class = "th-rigor",
    htmltools::span(class = "th-rigor-head", "\u56b4\u683c\u5ea6"),
    lapply(rigor_levels, function(k) htmltools::tags$button(type = "button",
      class = paste("btn btn-sm th-rigor-btn", if (k == level) "btn-primary"),
      title = rigor_hints[[k]],
      onclick = if (k != level) sprintf("Shiny.setInputValue('rigor_set', {level: '%s', n: Math.random()}, {priority: 'event'})", k),
      rigor_labels[[k]])),
    htmltools::span(class = "th-rigor-hint", rigor_hints[[level]]))
}

# A step's button sends its request through the chat panel, so the turn
# shows there like any other message
flow_js <- "
// open a tab and scroll to a part of it (an element id)
function thGoTo(tab, id){
  Shiny.setInputValue('tabs_go', tab, {priority: 'event'});
  setTimeout(function(){ var e = document.getElementById(id); if (e) e.scrollIntoView({behavior: 'smooth'}); }, 250);
}
// mark the tab of the phase the project is in now
Shiny.addCustomMessageHandler('th_now', function(tab){
  document.querySelectorAll('[data-kit-tab]').forEach(function(a){
    a.classList.toggle('th-tab-now', a.getAttribute('data-kit-tab') === tab);
  });
});
$(document).on('click', '.th-step-btn[data-prompt]', function(){
  var t = document.getElementById('chat_text');
  if (!t) return;
  thChatToggle(true);
  t.value = this.getAttribute('data-prompt');
  Shiny.setInputValue('chat_submit', {text: t.value, step: this.getAttribute('data-step') || '', n: Math.random()}, {priority: 'event'});
});
// fill the chat box without sending, for the author to finish the sentence
$(document).on('click', '.th-fill-btn[data-fill]', function(){
  var t = document.getElementById('chat_text');
  if (!t) return;
  thChatToggle(true);
  t.value = this.getAttribute('data-fill');
  t.focus(); t.setSelectionRange(t.value.length, t.value.length);
});
"

flow_css <- "
.th-flow { display:grid; grid-template-columns: repeat(auto-fit, minmax(260px, 1fr)); gap:14px; margin: 6px 0 18px 0; }
.th-flow-phase { border: 2px solid var(--nb-ink); border-radius: 10px; padding: 10px 14px; background: var(--nb-card); opacity: .75; }
.th-flow-here { opacity: 1; box-shadow: 3px 3px 0 var(--nb-ink); border-color: #8be9fd; }
.th-flow-done { opacity: .6; }
.th-flow-end { border-style: dashed; }
.th-flow li .btn { margin-left: auto; }
.th-flow-head { font-weight: 700; display:flex; align-items:center; gap:8px; }
.th-flow-now { font-size:.72rem; padding:0 8px; border-radius:999px; background:#8be9fd; color:#21222c; }
.th-flow-hint { font-size:.8rem; color: var(--nb-text-hint, #a3a8c3); margin: 2px 0 6px 0; }
.th-flow ol { list-style:none; padding:0; margin:0; }
.th-flow li { display:flex; align-items:center; gap:8px; padding:4px 0; font-size:.9rem; border-top: 1px dashed rgba(255,255,255,.08); }
.th-flow li:first-child { border-top: 0; }
.th-step-mark { width: 1.1em; text-align:center; color: #a3a8c3; }
.th-step-done .th-step-mark { color: #50fa7b; }
.th-step-done .th-step-label { color: #a3a8c3; }
.th-step-current .th-step-mark { color: #8be9fd; }
.th-step-current .th-step-label { font-weight: 700; }
.th-step-label { flex: 1; }
.th-step-btn { padding: 0 10px; font-size: .8rem; white-space: nowrap; }
.th-step-again { opacity: .7; }
.th-step-opt { font-size: .7rem; margin-left: 6px; padding: 0 6px; border-radius: 999px; border: 1px dashed #a3a8c3; color: #a3a8c3; font-weight: 400; }
.th-step-skipped .th-step-label { color: #a3a8c3; text-decoration: line-through; }
.th-step-skipped .th-step-opt { text-decoration: none; display: inline-block; }
.th-step-skip { opacity: .7; }
.th-rigor { display:flex; flex-wrap: wrap; align-items:center; gap:6px; font-size:.85rem; margin: 4px 0 8px 0; }
.th-rigor-head { font-weight: 700; margin-right: 4px; }
.th-rigor-btn { padding: 0 10px; font-size: .8rem; }
.th-rigor-hint { color: var(--nb-text-hint, #a3a8c3); font-size: .8rem; }
.th-run { font-size: .75rem; padding: 0 8px; border-radius: 999px; white-space: nowrap; border: 1px solid currentColor; }
.th-run-running { color: #8be9fd; animation: th-run-pulse 1.4s ease-in-out infinite; }
.th-run-done { color: #21222c; background: #50fa7b; border-color: #50fa7b; }
.th-run-fail, .th-run-broken { color: #ff5555; cursor: pointer; }
.th-run-open { color: #f1fa8c; cursor: pointer; }
@keyframes th-run-pulse { 50% { opacity: .45; } }
.th-auto { font-size: .85rem; margin: 4px 0 8px 0; padding: 6px 10px; border: 1px dashed rgba(255,255,255,.15); border-radius: 8px; }
.th-auto label { margin: 0; cursor: pointer; font-weight: 400; }
.th-auto-on { border: 1px solid #8be9fd; }
.th-auto-note { color: #f1fa8c; margin-top: 2px; }
.th-flow-one { grid-template-columns: 1fr; }
a.th-tab-now::after { content: '\\73fe\\5728'; font-size: .68rem; margin-left: 6px; padding: 0 6px; border-radius: 999px; background: #8be9fd; color: #21222c; vertical-align: middle; }
"

#' What the start tab shows: the idea, the framing and the parent
#'
#' The top of plan.md (title, journal, the takeaway, before the first `## `
#' heading) and its section on the parent paper and the diff, then a
#' framing file Claude wrote with mentor-framing, if there is one.
#' @param p A project from [read_project()].
#' @return Markdown text, "" when there is nothing yet.
#' @keywords internal
start_summary <- function(p) {
  # the "Key: value" lines at the top of plan.md, one per line, would run
  # together as one paragraph in markdown: show them as a list, key in bold
  header_fields <- function(x) {
    # "Key: value", also "Key (note): value" with full-width brackets or colon
    # (code points, not literal characters, so it works in any locale)
    x <- enc2utf8(x)
    re <- "(*UTF)^([A-Z][A-Za-z ]{1,24}?)\\s*((?:\\x{FF08}[^\\x{FF09}]*\\x{FF09}|\\([^)]*\\))?)\\s*([:\\x{FF1A}])\\s*(?=\\S)"
    key <- grepl(re, x, perl = TRUE)
    x[key] <- sub(re, "- **\\1**\\2\\3 ", x[key], perl = TRUE)
    nxt <- c(key[-1], FALSE)
    # a list ends before the next line that is not a field (a table, say)
    end <- which(key & !nxt & c(nzchar(trimws(x[-1])), FALSE))
    for (i in rev(end)) x <- append(x, "", i)
    x
  }
  raw <- p$plan$raw %||% character()
  out <- character()
  h2 <- grep("^## ", raw)
  top <- if (length(h2)) raw[seq_len(h2[1] - 1)] else raw
  if (any(nzchar(trimws(top)))) out <- c(out, header_fields(top))
  h <- grep("^#{2,4} ", raw)
  par <- grep("^#{2,4} .*(Parent|\u6bcd\u8ad6\u6587)", raw)[1]
  if (!is.na(par)) {
    lvl <- nchar(sub("^(#+).*", "\\1", raw[par]))
    nxt <- h[h > par & nchar(sub("^(#+).*", "\\1", raw[h])) <= lvl][1]
    end <- if (is.na(nxt)) length(raw) else nxt - 1
    out <- c(out, "", raw[par:end])
  }
  fr <- file.path(p$path, framing_files)
  fr <- fr[file.exists(fr)][1]
  if (!is.na(fr))
    out <- c(out, "", paste0("## Framing\uff08", basename(fr), "\uff09"), "", read_lines_utf8(fr))
  paste(out, collapse = "\n")
}
