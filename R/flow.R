# The three phases of mentor, as steps with a button each.
#
# A step is done when the project's files say so (a gate in plan.md, a file
# in paper/). The button does not run anything itself: it opens the chat
# panel and sends the step's request to Claude, who runs mentor. The
# assembly step only opens the export tab, where the Word file is made.

# The manuscript's language: plan.md's "Manuscript language", else the
# lang of paper/main.qmd. NA when neither says.
manuscript_lang <- function(p) {
  x <- grep("^Manuscript language:", p$plan$raw %||% character(), value = TRUE)[1]
  if (!is.na(x)) {
    v <- trimws(sub("^Manuscript language:\\s*", "", x))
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
  g <- p$plan$gates
  ok <- function(k) {
    i <- match(k, g$gate)
    !is.na(i) && gate_kind(g$state[i]) == "ok"
  }
  decided <- !is.na(p$plan$decision$exit %||% NA) ||
    (!is.na(match("decision", g$gate)) && gate_kind(g$state[match("decision", g$gate)]) %in% c("ok", "other"))
  has <- function(f) file.exists(file.path(p$path, "paper", f))
  lang <- manuscript_lang(p)
  ph <- p$plan$phase$number
  s <- data.frame(
    phase = c(1, 1, 1, 1, 1, 2, 2, 2, 2, 2, 2, 3, 3),
    id = c("plan", "gate1", "kill", "leaves", "pyramid",
           "lang", "dots", "write", "adversarial", "gate4", "word",
           "polish", "gate5"),
    label = c(
      "\u8a08\u756b\uff1a\u6bcd\u8ad6\u6587\u3001\u5dee\u7570\u3001\u5047\u8a2d\u6a39\u3001\u9580\u6abb",
      "\u95dc\u5361 1",
      "\u8dd1\u95dc\u9375\u8449\u5b50\uff0c\u505a\u6c7a\u7b56\u9ede",
      "\u8dd1\u5176\u4ed6\u8449\u5b50\uff0c\u5831\u544a\u8207\u5716\uff0c\u95dc\u5361 2",
      "\u91d1\u5b57\u5854\u5927\u7db1\uff0c\u95dc\u5361 3\uff08\u51cd\u7d50\uff09",
      paste0("\u7a3f\u4ef6\u8a9e\u8a00\uff1a", lang_label(lang)),
      "\u9ede\u53e5\uff08\u9aa8\u67b6\uff09\u8207\u9aa8\u67b6\u8b80",
      "\u5beb\u6bb5\u843d",
      "\u5c0d\u6297\u6aa2\u67e5",
      "\u51b7\u8b80\uff0c\u95dc\u5361 4",
      "\u7d44\u88dd Word",
      "\u4f60\u6539\u7a3f\uff0cClaude \u6f64\u7a3f",
      "\u95dc\u5361 5\uff0c\u6295\u7a3f"),
    done = c(ok("1"), ok("1"), decided, ok("2"), ok("3"),
             !is.na(lang), has("dots.md"), has("main.qmd"), has("adversarial-report.md"),
             ok("4"), !is.na(ph) && ph >= 3,
             ok("5"), ok("5")),
    prompt = c(
      "\u7528 mentor \u505a\u7b2c 1 \u671f\u7684\u8a08\u756b\uff1a\u6bcd\u8ad6\u6587\u3001\u5dee\u7570\u3001\u5047\u8a2d\u6a39\u548c\u9580\u6abb\uff0c\u505a\u5230\u53ef\u4ee5\u8dd1\u95dc\u5361 1\u3002\u6bcf\u6b21\u6700\u591a\u554f\u6211\u4e09\u500b\u554f\u984c\u3002",
      "\u8dd1\u95dc\u5361 1\u3002",
      "\u8dd1\u95dc\u9375\u8449\u5b50\uff1a\u5beb\u7a0b\u5f0f\u3001\u8dd1\u3001\u5c0d\u7167\u9580\u6abb\uff0c\u7136\u5f8c\u548c\u6211\u4e00\u8d77\u505a\u6c7a\u7b56\u9ede\uff08GO\u3001NARROW\u3001PIVOT\u3001STOP\uff09\u3002",
      "\u7167\u5047\u8a2d\u6a39\u8dd1\u5176\u4ed6\u8449\u5b50\uff0c\u7d50\u679c\u5beb\u9032\u5831\u544a\uff0c\u6bcf\u5f35\u5716\u9644\u8cc7\u6599\u548c\u7a0b\u5f0f\uff0c\u7136\u5f8c\u8dd1\u95dc\u5361 2\u3002",
      "\u628a\u5047\u8a2d\u6a39\u8f49\u6210\u91d1\u5b57\u5854\u5927\u7db1\u7d66\u6211\u770b\uff1b\u6211\u78ba\u8a8d\u5f8c\u8dd1\u95dc\u5361 3\uff0c\u51cd\u7d50\u3002",
      "\u7a3f\u5b50\u8981\u7528\u4e2d\u6587\u9084\u662f\u82f1\u6587\uff1f\u4f9d\u6295\u7a3f\u671f\u520a\u554f\u6211\uff0c\u7136\u5f8c\u5728 plan.md \u5beb Manuscript language\u3002",
      "\u958b\u59cb\u7b2c 2 \u671f\uff1a\u5f9e\u51cd\u7d50\u7684\u91d1\u5b57\u5854\u5beb\u6bcf\u6bb5\u7684\u9ede\u53e5\u548c\u4f50\u8b49\uff08paper/dots.md\uff09\uff0c\u505a\u9aa8\u67b6\u8b80\uff0c\u628a\u7d50\u679c\u7d66\u6211\u770b\u3002",
      "\u7167\u9ede\u53e5\u5beb\u6bb5\u843d\uff1aresults\u3001method\u3001discussion\u3001introduction\u3001abstract\u3002\u7528 plan.md \u7684\u7a3f\u4ef6\u8a9e\u8a00\uff0cmain.qmd \u7684 lang \u7167\u5b83\u8a2d\u3002",
      "\u505a\u5c0d\u6297\u6aa2\u67e5\uff08\u6bcf\u500b\u89d2\u8272\u4e09\u6b21\u3001\u5404\u81ea\u65b0\u7684\u4e0a\u4e0b\u6587\uff09\uff0c\u5831\u544a\u5beb\u5728 paper/adversarial-report.md\uff0c\u8981\u6211\u6c7a\u5b9a\u7684\u5217\u51fa\u4f86\u3002",
      "\u51b7\u8b80\u7a3f\u5b50\uff0c\u7136\u5f8c\u8dd1\u95dc\u5361 4\u3002",
      "",
      "\u6211\u6539\u597d\u7a3f\u5b50\u4e86\uff0c\u5e6b\u6211\u6f64\u7a3f\uff1a\u4e0d\u6539\u4e3b\u5f35\u548c\u6578\u5b57\uff0c\u53ea\u6539\u8868\u9054\u3002",
      "\u8dd1\u95dc\u5361 5\uff08\u53ef\u4ee5\u6295\u4e86\u55ce\uff09\u3002"),
    stringsAsFactors = FALSE)
  s$current <- FALSE
  i <- which(!s$done)[1]
  if (!is.na(i)) s$current[i] <- TRUE
  s
}

phase_names <- c("1" = "\u7b2c 1 \u671f \u63a2\u7d22\uff08\u2264 21 \u5929\uff09",
                 "2" = "\u7b2c 2 \u671f \u5f62\u6210\uff081 \u5929\uff09",
                 "3" = "\u7b2c 3 \u671f \u7cbe\u4fee\uff08\u7d04 1 \u9031\uff09")
phase_hints <- c(
  "1" = "\u5148\u6a39\u5f8c\u5716\uff1a\u5716\u8868\u662f\u8dd1\u8449\u5b50\u7684\u7d50\u679c\uff0c\u4e0d\u662f\u5148\u756b\u7684\u3002",
  "2" = "\u5f9e\u51cd\u7d50\u7684\u91d1\u5b57\u5854\u9577\u51fa\u7a3f\u5b50\uff0c\u4e0d\u6539\u6a39\u548c\u6578\u5b57\u3002",
  "3" = "\u4f60\u6539\uff0cClaude \u6f64\uff1b\u6539\u6a39\u8981\u8a18 REOPEN\u3002")

flow_ui <- function(p) {
  s <- flow_steps(p)
  ph <- p$plan$phase$number
  htmltools::div(class = "th-flow",
    lapply(1:3, function(k) {
      sk <- s[s$phase == k, ]
      here <- !is.na(ph) && ph == k
      htmltools::div(class = paste("th-flow-phase", if (here) "th-flow-here",
                                   if (all(sk$done)) "th-flow-done"),
        htmltools::div(class = "th-flow-head", phase_names[[as.character(k)]],
          if (here) htmltools::span(class = "th-flow-now", "\u73fe\u5728")),
        htmltools::div(class = "th-flow-hint", phase_hints[[as.character(k)]]),
        htmltools::tags$ol(lapply(seq_len(nrow(sk)), function(j) {
          r <- sk[j, ]
          htmltools::tags$li(class = paste(if (r$done) "th-step-done", if (r$current) "th-step-current"),
            htmltools::span(class = "th-step-mark", if (r$done) "\u2713" else if (r$current) "\u25b6" else "\u25cb"),
            htmltools::span(class = "th-step-label", r$label),
            if (r$id == "word")
              htmltools::tags$button(type = "button", class = "btn btn-sm th-step-btn",
                onclick = "Shiny.setInputValue('tabs_go', 'export', {priority: 'event'})",
                "\u53bb\u7d44\u88dd")
            else if (r$current || (!r$done && here))
              htmltools::tags$button(type = "button",
                class = paste("btn btn-sm th-step-btn", if (r$current) "btn-primary"),
                `data-prompt` = r$prompt, title = r$prompt, "\u57f7\u884c")
            else if (r$done && here)
              htmltools::tags$button(type = "button", class = "btn btn-sm th-step-btn th-step-again",
                `data-prompt` = r$prompt, title = r$prompt, "\u518d\u505a\u4e00\u6b21"))
        })))
    }))
}

# A step's button sends its request through the chat panel, so the turn
# shows there like any other message
flow_js <- "
$(document).on('click', '.th-step-btn[data-prompt]', function(){
  var t = document.getElementById('chat_text');
  if (!t) return;
  thChatToggle(true);
  t.value = this.getAttribute('data-prompt');
  Shiny.setInputValue('chat_submit', {text: t.value, n: Math.random()}, {priority: 'event'});
});
"

flow_css <- "
.th-flow { display:grid; grid-template-columns: repeat(auto-fit, minmax(260px, 1fr)); gap:14px; margin: 6px 0 18px 0; }
.th-flow-phase { border: 2px solid var(--nb-ink); border-radius: 10px; padding: 10px 14px; background: var(--nb-card); opacity: .75; }
.th-flow-here { opacity: 1; box-shadow: 3px 3px 0 var(--nb-ink); border-color: #8be9fd; }
.th-flow-done { opacity: .6; }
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
"
