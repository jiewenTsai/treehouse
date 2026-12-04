# The end of a turn: what came out, and what the author has to decide.
# Claude ends its reply with a fenced block
#
#   ```treehouse
#   status: fail
#   result: Gate 4 not passed: D18
#   ask: How should sentence 2 change?
#   option: Drop the location phrase
#   option: Point to Table 2
#   suggest: The first; it changes the least
#   ```
#
# treehouse takes it out of the text and draws it as a card at the end of
# the turn, with one button per option, so a decision is not lost in the
# log of what Claude ran.

summary_re <- "(?s)```treehouse[ \t]*\r?\n(.*?)\r?\n?```[ \t]*"
summary_states <- c("pass", "fail", "done", "wait")
# The status word is asked for in English, but Claude sometimes answers in
# the user's language; a failure must not be read as "done". Checked in
# this order, on the start of the value.
summary_words <- list(
  fail = c("fail", "not pass", "not clear", "\u6c92\u904e", "\u672a\u904e", "\u672a\u901a\u904e",
           "\u4e0d\u901a\u904e", "\u6c92\u901a\u904e", "\u6c92\u6709\u901a\u904e", "\u5931\u6557"),
  wait = c("wait", "\u7b49"),
  pass = c("pass", "ok", "clear", "\u901a\u904e", "\u904e\u4e86", "\u6210\u529f"),
  done = c("done", "\u5b8c\u6210", "\u505a\u5b8c"))
# a status that cannot be read waits for the author, the safe side
summary_state <- function(x) {
  x <- tolower(trimws(x %||% ""))
  if (!nzchar(x)) return(NULL)
  for (k in names(summary_words)) if (any(startsWith(x, summary_words[[k]]))) return(k)
  "wait"
}

#' Read the summary block at the end of Claude's reply
#' @param text Claude's reply.
#' @return A list with `status`, `result`, `ask`, `options` and `suggest`,
#'   or NULL when the reply has no block.
#' @keywords internal
turn_summary <- function(text) {
  text <- paste(unlist(text), collapse = "\n")
  if (!nzchar(text)) return(NULL)
  m <- regmatches(text, gregexpr(summary_re, text, perl = TRUE))[[1]]
  if (!length(m)) return(prose_summary(text))
  body <- sub(summary_re, "\\1", m[length(m)], perl = TRUE)
  lines <- trimws(strsplit(body, "\r?\n")[[1]])
  # a full-width colon after the key is read too
  keyed <- grepl("^[A-Za-z]+[ \t]*(:|\uff1a)", lines)
  key <- tolower(sub("^([A-Za-z]+).*$", "\\1", lines))
  val <- trimws(sub("^[A-Za-z]+[ \t]*(:|\uff1a)", "", lines))
  get <- function(k) { v <- val[keyed & key == k]; v[nzchar(v)] }
  one <- function(k) { v <- get(k); if (length(v)) v[1] }
  out <- list(status = summary_state(one("status")),
              result = one("result"), ask = one("ask"),
              options = as.list(utils::head(get("option"), 6)), suggest = one("suggest"))
  if (is.null(out$status) && length(out$options)) out$status <- "wait"
  out[!vapply(out, is.null, TRUE)]
}

# A reply without the block: in a long conversation Claude may follow its
# own earlier replies instead of the system prompt. Its question and
# choices are then read from the end of the text: replies it asks for in
# quotes (reply "follow the suggestion"), or a numbered list right after
# a question.
prose_summary <- function(text) {
  x <- trimws(strsplit(gsub("\r", "", text), "\n")[[1]])
  x <- x[nzchar(x)]
  if (!length(x)) return(NULL)
  tail_x <- utils::tail(x, 14)
  is_q <- function(l) grepl("[\uff1f?]\\s*$|[\uff1f?][^\uff1f?]{0,40}$", l)
  clean <- function(o) trimws(gsub("\\*\\*|__|`", "", o))
  ask <- NULL; opts <- character()
  # a reply asked for in corner quotes after hui, huifu, xuan, ...
  q <- unlist(regmatches(tail_x, gregexpr("(\u56de\u8986|\u56de|\u9078|\u8f38\u5165|\u6253)\\s*\u300c([^\u300d]{1,40})\u300d", tail_x, perl = TRUE)))
  if (length(q)) {
    opts <- unique(sub("^.*\u300c([^\u300d]+)\u300d$", "\\1", q, perl = TRUE))
    hit <- tail_x[grepl("\u300c", tail_x) & (is_q(tail_x) | grepl("\u56de", tail_x))]
    qs <- tail_x[is_q(tail_x)]
    ask <- if (length(qs)) qs[length(qs)] else hit[length(hit)]
  } else {
    item <- "^(\\d+)[.\u3001)\uff09]\\s*(.+)$"
    for (i in rev(seq_along(tail_x))) {
      if (!is_q(tail_x[i]) && !grepl("[\uff1a:]\\s*$", tail_x[i])) next
      after <- if (i < length(tail_x)) tail_x[(i + 1):length(tail_x)] else character()
      k <- 0
      while (k < length(after) && grepl(item, after[k + 1], perl = TRUE)) k <- k + 1
      # a question with numbered choices under it, and at most a line after
      items <- clean(sub(item, "\\2", after[seq_len(k)], perl = TRUE))
      # numbered yes/no questions ("please confirm: 1. ... ok? 2. ..."): one yes for all
      if (k >= 1 && length(after) - k <= 2 && all(is_q(items))) {
        ask <- paste(c(clean(tail_x[i]), paste0(seq_len(k), ". ", items)), collapse = " ")
        opts <- "\u90fd\u53ef\u4ee5"
        break
      }
      if (k >= 2 && length(after) - k <= 2 && (is_q(tail_x[i]) || grepl("\u9078", tail_x[i]))) {
        opts <- items
        # a bold label before a colon is the choice; the rest explains it
        lab <- sub("^([^\uff1a:]{1,30})[\uff1a:].*$", "\\1", opts)
        opts <- ifelse(nchar(lab) < nchar(opts), lab, opts)
        ask <- clean(tail_x[i])
        break
      }
    }
    if (is.null(ask)) {
      last <- utils::tail(tail_x, 3)
      qs <- last[is_q(last)]
      if (length(qs)) ask <- clean(qs[length(qs)])
    }
  }
  if (is.null(ask) && !length(opts)) return(NULL)
  out <- list(status = "wait", ask = if (!is.null(ask)) clean(ask),
              options = as.list(utils::head(opts, 6)), guessed = TRUE)
  out[!vapply(out, function(v) is.null(v) || !length(v), TRUE)]
}

strip_summary <- function(text) gsub(summary_re, "", text, perl = TRUE)

# the turn waits for the author: a question, choices, or a failed check
summary_needs_author <- function(s) {
  !is.null(s) && (identical(s$status, "fail") || identical(s$status, "wait") ||
                    length(s$ask) || length(s$options))
}

summary_chip <- c(pass = "\u901a\u904e", fail = "\u6c92\u904e", done = "\u5b8c\u6210", wait = "\u7b49\u4f60\u6c7a\u5b9a")

# the card at the end of a turn; option buttons only on the latest turn
summary_ui <- function(s, latest = TRUE) {
  if (is.null(s)) return(NULL)
  st <- s$status %||% "done"
  htmltools::div(class = paste0("th-sum th-sum-", st),
    htmltools::div(class = "th-sum-head",
      htmltools::span(class = "th-sum-chip", summary_chip[[st]]),
      if (length(s$result)) htmltools::span(class = "th-sum-result", s$result)),
    if (length(s$ask)) htmltools::div(class = "th-sum-ask", s$ask),
    if (length(s$options)) htmltools::div(class = "th-sum-opts",
      lapply(seq_along(s$options), function(i) {
        txt <- paste0(i, ". ", s$options[[i]])
        if (latest) htmltools::tags$button(type = "button", class = "btn btn-sm th-reply",
          `data-reply` = txt, txt)
        else htmltools::div(class = "th-sum-opt", txt)
      })),
    if (length(s$suggest)) htmltools::div(class = "th-sum-suggest",
      htmltools::strong("\u5efa\u8b70\uff1a"), s$suggest))
}

summary_note <- paste(
  "End every reply with a fenced block whose info string is treehouse, so the user",
  "sees at a glance what came out and what they must decide. One item per line:",
  "status: pass, fail, done or wait (wait when you need the user);",
  "result: one line on what came out (for a gate, which tests failed);",
  "ask: the one question for the user, if any;",
  "option: one line per choice, at most four, if there are choices;",
  "suggest: your recommendation and why, in one line.",
  "Keep the five keys and the status word in English, each followed by a plain colon (:);",
  "write the other values in the user's language and leave out lines that do not apply.",
  "Put every question for the user in this block, not only in the text above it.")

summary_css <- "
.th-sum { margin-top: 10px; padding: 10px 14px; border-radius: 8px; border: 2px solid #6272a4; background: #21222c; }
.th-sum-pass { border-color: #50fa7b; }
.th-sum-fail { border-color: #ff5555; }
.th-sum-wait { border-color: #f1fa8c; box-shadow: 0 0 0 3px rgba(241,250,140,.15); }
.th-sum-head { display: flex; gap: 8px; align-items: baseline; flex-wrap: wrap; }
.th-sum-chip { font-size: .75rem; font-weight: 700; padding: 0 8px; border-radius: 999px; background: #6272a4; color: #f8f8f2; }
.th-sum-pass .th-sum-chip { background: #50fa7b; color: #21222c; }
.th-sum-fail .th-sum-chip { background: #ff5555; color: #21222c; }
.th-sum-wait .th-sum-chip { background: #f1fa8c; color: #21222c; }
.th-sum-result { font-weight: 600; }
.th-sum-ask { margin-top: 6px; font-weight: 700; color: #f1fa8c; }
.th-sum-opts { display: flex; flex-direction: column; gap: 6px; margin-top: 6px; align-items: flex-start; }
.th-reply { text-align: left; white-space: normal; border: 1px solid #f1fa8c; color: #f8f8f2; }
.th-reply:hover { background: #f1fa8c; color: #21222c; }
.th-sum-suggest { margin-top: 8px; font-size: .9rem; color: #8be9fd; }
"

summary_js <- "
$(document).on('click', '.th-reply[data-reply]', function(){
  var t = document.getElementById('chat_text');
  var v = this.getAttribute('data-reply');
  if (t) t.value = v;
  Shiny.setInputValue('chat_submit', {text: v, n: Math.random()}, {priority: 'event'});
});
"

# the last turn ended on something for the author
latest_needs_author <- function(dir) {
  t <- chat_turns(dir)
  if (!length(t)) return(FALSE)
  m <- tryCatch(read_json_file(turn_files(dir, t[length(t)])$meta), error = function(e) list())
  summary_needs_author(m$summary)
}
