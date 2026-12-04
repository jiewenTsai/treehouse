# The author's notes: short memos the author writes for Claude.
#
# They live in author-notes.md at the top of the project, in the form that
# mentor's references/files.md gives:
#
#   ## A3 | 2026-12-04 | open
#   The author's text, one or more lines.
#
#   > Claude 2026-12-04: what was done, or why it cannot be done.
#   > author 2026-12-05: a follow-up from the author.
#
# Status is open (not answered yet), done, cannot, or kept (a rule for all
# later work). treehouse adds notes and reopens them; Claude answers them,
# sets the status and never changes the author's text.

notes_file <- "author-notes.md"
note_states <- c("open", "done", "cannot", "kept")
note_state_label <- c(open = "\u5f85\u8655\u7406", done = "\u5df2\u8655\u7406", cannot = "\u7121\u6cd5\u8655\u7406", kept = "\u9577\u671f\u7167\u505a")

notes_path <- function(path) file.path(path, notes_file)

note_head_re <- "^##\\s+(A[0-9]+)\\s*\\|\\s*([0-9]{4}-[0-9]{2}-[0-9]{2})\\s*\\|\\s*([A-Za-z]+)\\s*$"
note_reply_re <- "^>\\s*(Claude|author)\\s+([0-9]{4}-[0-9]{2}-[0-9]{2})\\s*:\\s?(.*)$"

#' The author's notes of a project
#'
#' @param path The project folder.
#' @return A data frame: id, date, status, text, and thread (a list column
#'   of data frames with who, date, text). No rows when there are none.
#' @noRd
read_notes <- function(path) {
  out <- data.frame(id = character(), date = character(), status = character(),
                    text = character(), stringsAsFactors = FALSE)
  out$thread <- list()
  f <- notes_path(path)
  if (!file.exists(f)) return(out)
  x <- read_lines_utf8(f)
  h <- which(grepl(note_head_re, x))
  if (!length(h)) return(out)
  ends <- c(h[-1] - 1L, length(x))
  rows <- lapply(seq_along(h), function(k) {
    body <- if (ends[k] > h[k]) x[(h[k] + 1L):ends[k]] else character()
    # a reply runs on over the lines that follow it until a blank line
    th <- list(); cur <- NULL
    txt <- character()
    for (ln in body) {
      if (grepl(note_reply_re, ln)) {
        if (!is.null(cur)) th[[length(th) + 1]] <- cur
        cur <- list(who = sub(note_reply_re, "\\1", ln), date = sub(note_reply_re, "\\2", ln),
                    text = sub(note_reply_re, "\\3", ln))
      } else if (!is.null(cur) && grepl("^>", ln)) {
        cur$text <- paste(cur$text, sub("^>\\s?", "", ln), sep = "\n")
      } else {
        if (!is.null(cur)) { th[[length(th) + 1]] <- cur; cur <- NULL }
        txt <- c(txt, ln)
      }
    }
    if (!is.null(cur)) th[[length(th) + 1]] <- cur
    st <- tolower(sub(note_head_re, "\\3", x[h[k]]))
    list(id = sub(note_head_re, "\\1", x[h[k]]), date = sub(note_head_re, "\\2", x[h[k]]),
         status = if (st %in% note_states) st else "open",
         text = trimws(paste(txt, collapse = "\n")),
         thread = if (length(th)) do.call(rbind, lapply(th, as.data.frame, stringsAsFactors = FALSE))
                  else data.frame(who = character(), date = character(), text = character()))
  })
  out <- data.frame(id = vapply(rows, `[[`, "", "id"), date = vapply(rows, `[[`, "", "date"),
                    status = vapply(rows, `[[`, "", "status"), text = vapply(rows, `[[`, "", "text"),
                    stringsAsFactors = FALSE)
  out$thread <- lapply(rows, `[[`, "thread")
  out
}

notes_header <- c("# author-notes", "",
  "Notes from the author. treehouse adds them; Claude answers each one under it",
  "(`> Claude YYYY-MM-DD: ...`) and sets its status: open, done, cannot or kept.",
  "The author's text is never changed. See mentor's references/files.md.", "")

notes_write <- function(path, x) {
  f <- notes_path(path)
  tmp <- paste0(f, ".tmp")
  writeLines(enc2utf8(x), tmp, useBytes = TRUE)
  file.rename(tmp, f)
}

#' Add a note
#' @param path The project folder.
#' @param text What the author wrote.
#' @param date The day, "YYYY-MM-DD".
#' @return The new note's id.
#' @noRd
add_note <- function(path, text, date = format(Sys.Date())) {
  text <- trimws(gsub("\r\n?", "\n", text %||% ""))
  if (!nzchar(text)) stop("\u610f\u898b\u662f\u7a7a\u7684\u3002", call. = FALSE)
  f <- notes_path(path)
  x <- if (file.exists(f)) read_lines_utf8(f) else notes_header
  ids <- sub(note_head_re, "\\1", x[grepl(note_head_re, x)])
  n <- if (length(ids)) max(as.integer(sub("^A", "", ids))) + 1L else 1L
  id <- paste0("A", n)
  # a line that starts like a heading or a reply would break the form
  body <- strsplit(text, "\n", fixed = TRUE)[[1]]
  body <- sub("^(#+|>)", "\\\\\\1", body)
  while (length(x) && !nzchar(x[length(x)])) x <- x[-length(x)]
  notes_write(path, c(x, "", sprintf("## %s | %s | open", id, date), body))
  id
}

# the lines of one note: its heading and the lines up to the next
note_lines <- function(x, id) {
  h <- which(grepl(note_head_re, x))
  k <- h[sub(note_head_re, "\\1", x[h]) == id]
  if (!length(k)) stop("\u627e\u4e0d\u5230\u9019\u5247\u610f\u898b\u3002", call. = FALSE)
  nxt <- h[h > k[1]]
  c(k[1], if (length(nxt)) nxt[1] - 1L else length(x))
}

#' Open a note again, with a follow-up from the author
#' @noRd
reopen_note <- function(path, id, text = "", date = format(Sys.Date())) {
  x <- read_lines_utf8(notes_path(path))
  r <- note_lines(x, id)
  x[r[1]] <- sprintf("## %s | %s | open", id, sub(note_head_re, "\\2", x[r[1]]))
  text <- trimws(gsub("\r\n?", "\n", text %||% ""))
  if (nzchar(text)) {
    body <- x[r[1]:r[2]]
    while (length(body) && !nzchar(body[length(body)])) body <- body[-length(body)]
    lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
    add <- c(sprintf("> author %s: %s", date, lines[1]), if (length(lines) > 1) paste(">", lines[-1]))
    x <- c(x[seq_len(r[1] - 1L)], body, add, if (r[2] < length(x)) c("", x[(r[2] + 1L):length(x)]))
  }
  notes_write(path, x)
  invisible(id)
}

#' Take back a note Claude has not answered
#' @noRd
delete_note <- function(path, id) {
  n <- read_notes(path)
  i <- match(id, n$id)
  if (is.na(i)) stop("\u627e\u4e0d\u5230\u9019\u5247\u610f\u898b\u3002", call. = FALSE)
  if (n$status[i] != "open" || nrow(n$thread[[i]]))
    stop("Claude \u5df2\u7d93\u56de\u904e\u7684\u610f\u898b\u4e0d\u80fd\u522a\uff0c\u53ef\u4ee5\u91cd\u65b0\u6253\u958b\u3002", call. = FALSE)
  x <- read_lines_utf8(notes_path(path))
  r <- note_lines(x, id)
  x <- x[-(r[1]:r[2])]
  while (length(x) && !nzchar(x[length(x)])) x <- x[-length(x)]
  notes_write(path, x)
  invisible(id)
}

# the request that asks Claude to answer the open notes
notes_prompt <- function(n) {
  open <- n$id[n$status == "open"]
  paste0("\u8b80 author-notes.md\uff0c\u8655\u7406\u72c0\u614b\u662f open \u7684\u610f\u898b\uff08",
         paste(open, collapse = "\u3001"), "\uff09\u3002\u6bcf\u5247\u7167\u505a\uff0c\u6216\u8aaa\u660e\u70ba\u4ec0\u9ebc\u4e0d\u80fd\u505a\uff1b",
         "\u505a\u5b8c\u5728\u90a3\u5247\u4e0b\u9762\u52a0\u4e00\u884c `> Claude YYYY-MM-DD: ...`\uff0c\u628a\u72c0\u614b\u6539\u6210 done\u3001cannot \u6216 kept\uff08\u4ee5\u5f8c\u90fd\u8981\u7167\u505a\u7684\u539f\u5247\uff09\u3002",
         "\u4e0d\u6539\u4f5c\u8005\u5beb\u7684\u5b57\u3002\u52d5\u5230\u4e3b\u5f35\u6216\u6578\u5b57\u7684\uff0c\u5148\u505c\u4e0b\u4f86\u554f\u6211\u3002")
}

# ---- the tab -----------------------------------------------------------------

notes_tab_ui <- function() {
  htmltools::tagList(
    htmltools::h4("\u5beb\u7d66 Claude \u7684\u610f\u898b"),
    htmltools::p(class = "kit-hint",
      "\u50cf\u4fbf\u689d\u7d19\u4e00\u6a23\uff0c\u60f3\u5230\u4ec0\u9ebc\u5c31\u5beb\u3002\u610f\u898b\u5b58\u5728\u5c08\u6848\u7684 author-notes.md\uff0cClaude \u6bcf\u4e00\u8f2a\u958b\u59cb\u6703\u5148\u8b80\uff0c",
      "\u56de\u8986\u5df2\u8655\u7406\u3001\u7121\u6cd5\u8655\u7406\uff0c\u6216\u8a18\u6210\u300c\u9577\u671f\u7167\u505a\u300d\uff08\u4f8b\u5982\u300c\u4ee5\u5f8c\u90fd\u4e0d\u8981\u7528\u88ab\u52d5\u53e5\u300d\uff09\uff1b\u9577\u671f\u7167\u505a\u7684\u5f8c\u9762\u5beb\u4f5c\u90fd\u6703\u9075\u5b88\u3002"),
    shiny::textAreaInput("note_text", NULL, width = "100%", rows = 3,
      placeholder = "\u4f8b\u5982\uff1a\u7b2c\u4e8c\u7bc0\u7684\u4f8b\u5b50\u63db\u6210 PROMIS \u7684\u8cc7\u6599\uff1b\u4ee5\u5f8c\u6458\u8981\u4e0d\u8d85\u904e 200 \u5b57\u3002"),
    kitDesign::kit_button("note_add", "\u8cbc\u4e0a", kind = "primary"),
    shiny::uiOutput("notes_list"))
}

note_card <- function(n, i, busy = FALSE) {
  st <- n$status[i]; id <- n$id[i]
  th <- n$thread[[i]]
  htmltools::div(class = paste("th-note", paste0("th-note-", st)),
    htmltools::div(class = "th-note-head",
      htmltools::span(class = "th-note-id", id), " ",
      htmltools::span(class = "th-note-date", n$date[i]), " ",
      htmltools::span(class = paste("th-note-state", paste0("th-note-state-", st)), note_state_label[[st]])),
    htmltools::div(class = "th-note-text", n$text[i]),
    if (nrow(th)) htmltools::div(class = "th-note-thread", lapply(seq_len(nrow(th)), function(k)
      htmltools::div(class = paste("th-note-reply", if (th$who[k] == "Claude") "th-note-claude" else "th-note-author"),
        htmltools::strong(if (th$who[k] == "Claude") "Claude" else "\u4f60"),
        htmltools::span(class = "th-note-date", paste0(" ", th$date[k], "\uff1a")),
        htmltools::div(class = "th-md", kitDesign::kit_safe_markdown(th$text[k]))))),
    if (!busy) htmltools::div(class = "th-note-acts",
      if (st == "open" && !nrow(th))
        htmltools::tags$button(type = "button", class = "btn btn-sm btn-link th-note-act",
          `data-act` = "delete", `data-id` = id, "\u522a\u6389"),
      if (st != "open")
        htmltools::tags$button(type = "button", class = "btn btn-sm btn-link th-note-act",
          `data-act` = "reopen", `data-id` = id, "\u518d\u8aaa\u4e00\u53e5\u2026")))
}

notes_list_ui <- function(n, busy = FALSE) {
  if (!nrow(n)) return(htmltools::p(class = "kit-hint", "\u9084\u6c92\u6709\u610f\u898b\u3002"))
  open <- n$status == "open"
  # open first, newest first within each group
  ord <- order(!open, n$status != "kept", -as.integer(sub("^A", "", n$id)))
  htmltools::tagList(
    if (any(open) && !busy) htmltools::div(class = "th-note-send",
      htmltools::tags$button(type = "button", class = "btn btn-sm btn-primary th-step-btn",
        `data-prompt` = notes_prompt(n), `data-step` = "",
        sprintf("\u8acb Claude \u73fe\u5728\u8655\u7406 %d \u5247\u5f85\u8655\u7406\u7684\u610f\u898b", sum(open))),
      htmltools::span(class = "kit-hint", " \u4e0d\u6309\u4e5f\u53ef\u4ee5\uff1a\u4e0b\u4e00\u8f2a\u958b\u59cb Claude \u6703\u5148\u8b80\u3002")),
    if (busy) htmltools::p(class = "kit-hint", "Claude \u6b63\u5728\u5beb\uff0c\u9019\u4e00\u8f2a\u7d50\u675f\u5f8c\u6703\u8b80\u5230\u65b0\u7684\u610f\u898b\u3002"),
    htmltools::div(class = "th-notes", lapply(ord, function(i) note_card(n, i, busy))))
}

notes_css <- "
.th-notes{display:grid;grid-template-columns:repeat(auto-fill,minmax(260px,1fr));gap:12px;margin-top:12px}
.th-note{border:1.5px solid var(--th-edge);border-left:5px solid #f1fa8c;border-radius:8px;padding:10px 12px;background:var(--th-raise)}
.th-note-done{border-left-color:#50fa7b;opacity:.8}.th-note-cannot{border-left-color:#ff5555;opacity:.8}
.th-note-kept{border-left-color:#8be9fd}
.th-note-head{font-size:.85em;color:var(--th-muted);margin-bottom:4px}
.th-note-id{font-weight:600}
.th-note-state{border-radius:10px;padding:0 8px;font-size:.9em;margin-left:4px;color:#282a36}
.th-note-state-open{background:#f1fa8c}.th-note-state-done{background:#50fa7b}
.th-note-state-cannot{background:#ff5555}.th-note-state-kept{background:#8be9fd}
.th-note-text{white-space:pre-wrap}
.th-note-thread{margin-top:8px;border-top:1px dashed var(--th-edge);padding-top:6px;font-size:.92em}
.th-note-reply .th-md p{margin:0 0 4px}
.th-note-acts{margin-top:4px;text-align:right}
.th-note-send{margin-top:12px}
[data-kit-tab][data-th-count]::after{content:attr(data-th-count);margin-left:6px;background:#f1fa8c;color:#282a36;border-radius:10px;padding:0 7px;font-size:.8em}
"

notes_js <- "
$(document).on('click', '.th-note-act', function(){
  Shiny.setInputValue('note_act', {act: this.getAttribute('data-act'), id: this.getAttribute('data-id'), n: Math.random()}, {priority: 'event'});
});
// the number of open notes on the tab
Shiny.addCustomMessageHandler('th_notes', function(n){
  document.querySelectorAll('[data-kit-tab=\"notes\"]').forEach(function(a){
    if (n > 0) a.setAttribute('data-th-count', n); else a.removeAttribute('data-th-count');
  });
});
"

notes_server <- function(input, output, session, cur, notify) {
  v <- shiny::reactiveVal(0)
  notes <- shiny::reactive({
    v(); p <- cur(); shiny::req(p$state %in% c("ok", "not started"))
    tryCatch(read_notes(p$path), error = function(e) read_notes(tempfile()))
  })
  shiny::observe({
    n <- tryCatch(notes(), error = function(e) NULL)
    session$sendCustomMessage("th_notes", if (is.null(n)) 0L else sum(n$status == "open"))
  })
  output$notes_list <- shiny::renderUI(notes_list_ui(notes(), busy = isTRUE(cur()$busy)))
  shiny::observeEvent(input$note_add, {
    p <- cur(); shiny::req(p$state %in% c("ok", "not started"))
    r <- tryCatch(add_note(p$path, input$note_text), error = function(e) structure(conditionMessage(e), class = "th_err"))
    if (inherits(r, "th_err")) return(notify(unclass(r), "error"))
    shiny::updateTextAreaInput(session, "note_text", value = "")
    v(v() + 1)
    notify(paste0("\u5df2\u8cbc\u4e0a ", r, "\u3002"))
  })
  shiny::observeEvent(input$note_act, {
    p <- cur(); a <- input$note_act; shiny::req(p$state %in% c("ok", "not started"), a$id)
    if (identical(a$act, "delete")) {
      r <- tryCatch(delete_note(p$path, a$id), error = function(e) structure(conditionMessage(e), class = "th_err"))
      if (inherits(r, "th_err")) return(notify(unclass(r), "error"))
      v(v() + 1)
    } else if (identical(a$act, "reopen")) {
      session$userData$note_reopen <- a$id
      shiny::showModal(shiny::modalDialog(
        title = paste0("\u518d\u8aaa\u4e00\u53e5\uff08", a$id, "\uff09"),
        htmltools::p(class = "kit-hint", "\u9019\u5247\u6703\u56de\u5230\u5f85\u8655\u7406\uff0cClaude \u4e0b\u4e00\u8f2a\u6703\u518d\u770b\u3002"),
        shiny::textAreaInput("note_reopen_text", NULL, width = "100%", rows = 3),
        footer = htmltools::tagList(shiny::modalButton("\u53d6\u6d88"),
          kitDesign::kit_button("note_reopen_ok", "\u9001\u51fa", kind = "primary")),
        easyClose = TRUE))
    }
  })
  shiny::observeEvent(input$note_reopen_ok, {
    p <- cur(); id <- session$userData$note_reopen; shiny::req(p$state %in% c("ok", "not started"), id)
    r <- tryCatch(reopen_note(p$path, id, input$note_reopen_text), error = function(e) structure(conditionMessage(e), class = "th_err"))
    if (inherits(r, "th_err")) return(notify(unclass(r), "error"))
    shiny::removeModal(); v(v() + 1)
  })
  invisible(notes)
}
