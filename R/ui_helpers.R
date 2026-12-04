leaf_state_label <- c(
  todo = "\u672a\u8dd1", running = "\u5728\u8dd1", passed = "\u901a\u904e", failed = "\u5931\u6557",
  inconclusive = "\u4e0d\u78ba\u5b9a", described = "\u63cf\u8ff0", dropped = "\u5df2\u522a",
  unknown = "\u4e0d\u660e"
)

# leaf colours follow kitDesign's semantic colours: mint done, yellow
# needs attention, salmon stopped, sky information
# leaf states: the colour is the border and the text; the fill stays dark,
# so the tree reads calmly and colour is never the only signal (the state is
# also written in the node)
leaf_state_colors <- function() {
  d <- dracula
  c(todo = "#a3a8c3", running = d[["cyan"]], passed = d[["green"]],
    failed = d[["red"]], inconclusive = d[["yellow"]],
    described = d[["pink"]], dropped = d[["comment"]], unknown = d[["comment"]])
}

phase_label <- function(n) {
  lab <- c("1" = "\u7b2c 1 \u671f \u63a2\u7d22", "2" = "\u7b2c 2 \u671f \u5f62\u6210", "3" = "\u7b2c 3 \u671f \u4fee\u8a02")
  if (is.na(n)) return("\u671f\u5225\u4e0d\u660e")
  lab[[as.character(n)]]
}

gate_kind <- function(state) {
  s <- tolower(state %||% "")
  if (grepl("^(pass|go)", s)) return("ok")
  if (grepl("^(narrow|pivot)", s)) return("other")
  if (grepl("^(fail|stop|not clear)", s)) return("fail")
  if (grepl("^not run|^$", s)) return("none")
  if (grepl("^skip", s)) return("skip")
  "other"
}

gate_text <- function(gate, state) {
  short <- if (gate == "decision") "\u6c7a\u7b56" else paste("\u95dc\u5361", gate)
  k <- gate_kind(state)
  s <- toupper(state %||% "")
  word <- switch(k,
    ok = if (grepl("^GO", s)) "GO" else "\u901a\u904e",
    other = if (grepl("^(NARROW|PIVOT)", s)) sub("\\s.*", "", s) else state,
    fail = if (grepl("^STOP", s)) "STOP" else "\u672a\u904e",
    none = "\u672a\u8dd1",
    skip = "\u8df3\u904e",
    state)
  paste(short, word)
}

#' Countdown status for phase 1
#'
#' Checkpoints: decision point by day 7, most verdicts by day 14, exit by
#' day 21.
#' @keywords internal
countdown_status <- function(p) {
  ph <- p$plan$phase
  if (is.na(ph$number) || ph$number != 1 || is.na(ph$day)) return(NULL)
  day <- ph$day
  decided <- !is.na(p$plan$decision$exit)
  st <- p$leaves$state
  open <- sum(st %in% c("todo", "running", "unknown"))
  msg <- NULL
  level <- "ok"
  if (day > 21) {
    level <- "over"
    msg <- "\u5df2\u904e\u7b2c 21 \u5929\uff1a\u5df2\u9a57\u8b49\u7684\u51cd\u7d50\uff0c\u5176\u9918\u79fb\u5230 next-fork\u3002"
  } else if (day > 14 && open > length(st) / 2) {
    level <- "late"
    msg <- sprintf("\u7b2c %d \u5929\uff1a\u9084\u6709 %d \u7247\u8449\u5b50\u6c92\u6709\u7d50\u679c\u3002", day, open)
  } else if (day > 7 && !decided) {
    level <- "late"
    msg <- sprintf("\u7b2c %d \u5929\uff1a\u6c7a\u7b56\u9ede\u9084\u6c92\u505a\u3002", day)
  }
  list(day = day, level = level, msg = msg)
}

countdown_bar <- function(cd) {
  if (is.null(cd)) return(NULL)
  pct <- min(100, round(100 * cd$day / 21))
  htmltools::div(
    class = paste("th-countdown", paste0("th-cd-", cd$level)),
    htmltools::div(class = "th-cd-track",
      htmltools::div(class = "th-cd-fill", style = sprintf("width:%d%%", pct)),
      htmltools::span(class = "th-cd-mark", style = "left:33.3%"),
      htmltools::span(class = "th-cd-mark", style = "left:66.6%")
    ),
    htmltools::div(class = "kit-hint", sprintf("\u7b2c %d \u5929\uff0f\u5171 21 \u5929", cd$day)),
    if (!is.null(cd$msg)) htmltools::div(class = "th-cd-msg", cd$msg)
  )
}

gate_chips <- function(gates) {
  htmltools::div(class = "th-gates",
    lapply(seq_len(nrow(gates)), function(i) {
      htmltools::span(
        class = paste("th-chip", paste0("th-chip-", gate_kind(gates$state[i]))),
        title = paste0(gates$label[i], ": ", gates$state[i],
                       if (!is.na(gates$date[i])) paste0(" (", gates$date[i], ")")),
        gate_text(gates$gate[i], gates$state[i]))
    }))
}

#' Problems of a project, in plain words
#' @keywords internal
project_problems <- function(p) {
  out <- character()
  g <- p$plan$gates
  bad <- g$label[vapply(g$state, gate_kind, "") == "fail"]
  if (length(bad)) out <- c(out, paste0(bad, " \u6c92\u904e\uff1a", g$state[g$label %in% bad]))
  cd <- countdown_status(p)
  if (!is.null(cd$msg)) out <- c(out, cd$msg)
  if (is.null(p$status)) out <- c(out, "\u6c92\u6709 status.yaml\uff1a\u770b\u4e0d\u5230\u8449\u5b50\u7684\u72c0\u614b\u3002")
  # while Claude is writing, files disagree for a moment: wait until quiet
  if (length(p$mismatches) && !isTRUE(p$busy))
    out <- c(out, paste0("status.yaml \u548c plan.md \u4e0d\u4e00\u81f4\uff1a", p$mismatches))
  tf <- p$figures %||% trace_figures(p$path)
  if (nrow(tf) && any(!tf$ok))
    out <- c(out, paste0("\u5716\u4e0d\u80fd\u8ffd\u6eaf\uff1a", paste(tf$stem[!tf$ok], collapse = "\u3001")))
  out
}

project_overview <- function(p) {
  probs <- project_problems(p)
  ph <- p$plan$phase
  day <- if (!is.na(ph$day)) sprintf("\uff0c\u7b2c %d \u5929", ph$day) else ""
  dec <- p$plan$decision$exit
  lv <- p$leaves
  points <- c(
    if (!is.na(dec)) paste0("\u6c7a\u7b56\u9ede\uff1a", dec, "\uff08", format(p$plan$decision$date), "\uff09")
    else "\u6c7a\u7b56\u9ede\uff1a\u9084\u6c92\u505a",
    if (nrow(lv)) sprintf("\u8449\u5b50 %d \u7247\uff1a%s", nrow(lv),
      paste(vapply(names(table(lv$state)), function(s)
        paste0(leaf_state_label[[if (s %in% names(leaf_state_label)) s else "unknown"]],
               " ", table(lv$state)[[s]]), ""), collapse = "\u3001"))
  )
  # a callout, not a status box: the status box labels (\u3010\u5b8c\u6210\u3011 ...)
  # describe a finished run, and a project is never "done" here
  kitDesign::kit_callout(
    htmltools::h5(paste0(phase_label(ph$number), day)),
    htmltools::tags$ul(lapply(points, htmltools::tags$li)),
    if (length(probs)) htmltools::tagList(
      htmltools::strong(sprintf("\u8981\u6ce8\u610f %d \u4ef6", length(probs))),
      htmltools::tags$ul(lapply(probs, htmltools::tags$li))),
    warn = length(probs) > 0
  )
}

app_css <- "
.th-home-head { display:flex; align-items:center; justify-content:space-between; gap:12px; }
.th-manage-acts { display: flex; flex-wrap: wrap; gap: 8px; margin-top: 8px; }
.th-grid { display:grid; grid-template-columns: repeat(auto-fill, minmax(300px, 1fr)); gap:20px; margin-bottom: 24px; }
.th-card { background: var(--nb-card); border: 2px solid var(--nb-ink); border-radius: 10px;
  box-shadow: 3px 3px 0 var(--nb-ink); padding: 14px 16px; cursor: pointer; }
.th-card:hover { transform: translate(-1px,-1px); box-shadow: 4px 4px 0 var(--nb-ink); }
.th-card:focus-visible { outline: 3px solid var(--nb-ink); outline-offset: 3px; }
.th-card h5 { margin: 0 0 2px 0; }
.th-sub { font-size: .85rem; color: var(--nb-text-hint, #5c5c5c); word-break: break-all; }
.th-phase { display:inline-block; font-size:.82rem; padding:1px 10px; border:2px solid var(--nb-ink);
  border-radius: 999px; background: var(--nb-bg-new); margin: 8px 6px 4px 0; }
.th-next { font-size: .92rem; margin-top: 8px; }
.th-warn { font-size: .85rem; margin-top: 6px; }
.th-gates { display:flex; flex-wrap:wrap; gap:4px; margin-top:8px; }
.th-chip { font-size:.75rem; padding:0 6px; border:1.5px solid var(--nb-ink); border-radius:6px; background: var(--nb-card); }
.th-chip-ok { background: var(--nb-mint); }
.th-chip-fail { background: var(--nb-salmon); }
.th-chip-none { border-style: dashed; color: #5c5c5c; }
.th-chip-other { background: var(--nb-yellow); }
.th-chip-skip { border-style: dotted; color: #5c5c5c; text-decoration: line-through; }
.th-countdown { margin-top: 6px; }
.th-countdown .kit-hint { margin-top: 4px; }
.th-cd-track { position:relative; height:10px; border:1.5px solid var(--nb-ink); border-radius:6px; overflow:hidden; background: var(--nb-card); }
.th-cd-fill { height:100%; background: var(--nb-green); }
.th-cd-late .th-cd-fill { background: var(--nb-yellow); }
.th-cd-over .th-cd-fill { background: var(--nb-salmon); }
.th-cd-mark { position:absolute; top:0; width:1.5px; height:100%; background: var(--nb-ink); opacity:.35; }
.th-cd-msg { font-size:.85rem; font-weight:700; }
.th-legend { margin: 8px 0; }
.th-legend span { display:inline-block; margin-right:12px; font-size:.85rem; }
.th-legend i { display:inline-block; width:14px; height:14px; border:1.5px solid var(--nb-ink); border-radius:3px; margin-right:4px; vertical-align:-2px; }
.th-tree { border: 2px solid var(--nb-ink); border-radius: 10px; background: var(--nb-card); }
.th-fig { max-width: 100%; border: 1.5px solid var(--nb-ink); border-radius: 6px; }
.th-figrow { display:grid; grid-template-columns: minmax(0,1fr) minmax(0,1fr); gap: 16px; margin-bottom: 20px; }
@media (max-width: 768px) { .th-figrow { grid-template-columns: 1fr; } }
pre.th-raw { white-space: pre-wrap; font-size: .8rem; }
"
