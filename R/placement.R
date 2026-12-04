# Where each figure, table and formula goes: the author ticks main (in the
# body), appendix or off (kept in report/ but left out of the paper). The
# choice lives in placement.yaml at the top of the project; Claude reads it
# and makes the paper match. treehouse also shows where each object sits in
# the draft now, so a mismatch is easy to see.

placement_file <- "placement.yaml"
placement_choices <- c(main = "\u6b63\u6587", appendix = "\u9644\u9304", off = "\u6536\u6389")

placement_header <- c(
  "# Where each object goes, set by the author in treehouse.",
  "# main: in the body; appendix: in the appendix; off: left out of the paper",
  "# (it stays in report/). Keys are object labels, or a figure's file stem.",
  "# Claude makes the paper match this file.")

#' The author's placement of objects
#' @param path The project folder.
#' @return A named character vector, label -> main, appendix or off.
#' @keywords internal
read_placement <- function(path) {
  f <- file.path(path, placement_file)
  if (!file.exists(f)) return(character())
  # read as lines: YAML would turn off into FALSE
  x <- read_lines_utf8(f)
  m <- regmatches(x, regexec("^\\s*([A-Za-z0-9_.-]+)\\s*:\\s*([A-Za-z]+)\\s*(#.*)?$", x))
  m <- Filter(length, m)
  if (!length(m)) return(character())
  v <- stats::setNames(tolower(vapply(m, `[`, "", 3)), vapply(m, `[`, "", 2))
  v[v %in% names(placement_choices)]
}

#' Set where one object goes
#' @param path The project folder.
#' @param key The object's label (or a figure's file stem).
#' @param place main, appendix or off.
#' @keywords internal
set_placement <- function(path, key, place) {
  stopifnot(place %in% names(placement_choices), grepl("^[A-Za-z0-9_.-]+$", key))
  v <- read_placement(path)
  v[[key]] <- place
  v <- v[order(names(v))]
  write_atomic(c(placement_header, paste0(names(v), ": ", v)), file.path(path, placement_file))
  invisible(v)
}

#' Where each object sits in the draft now
#'
#' Looks for the label in paper/*.qmd: as `#label`, `label: label` or an
#' image file stem. A file named appendix, or text under an Appendix (or
#' its Chinese word) heading, counts as the appendix.
#' @param path The project folder.
#' @param keys Labels or file stems.
#' @return A named character vector: main, appendix or off (not found).
#' @keywords internal
paper_placement <- function(path, keys) {
  keys <- unique(keys[nzchar(keys)])
  out <- stats::setNames(rep("off", length(keys)), keys)
  d <- file.path(path, "paper")
  if (!length(keys) || !dir.exists(d)) return(out)
  files <- list.files(d, "\\.qmd$", full.names = TRUE)
  files <- files[!grepl("\\.[a-z]{2}(-[A-Za-z]{2,4})?\\.qmd$", basename(files))]
  esc <- function(k) gsub("([^A-Za-z0-9_])", "\\\\\\1", k, perl = TRUE)
  for (f in files) {
    x <- read_lines_utf8(f)
    app_file <- grepl("append|\u9644\u9304", basename(f), ignore.case = TRUE)
    h <- grep("^#{1,3}\\s+.*(Appendix|\u9644\u9304)", x, ignore.case = TRUE)[1]
    for (k in keys) {
      re <- paste0("(#", esc(k), "\\b|label:\\s*\"?", esc(k), "\"?\\s*$|[/(]", esc(k), "\\.[A-Za-z]+\\b)")
      i <- grep(re, x, perl = TRUE)
      if (!length(i)) next
      here <- if (app_file || (!is.na(h) && i[1] > h)) "appendix" else "main"
      # the body wins when an object shows in both
      if (out[[k]] != "main") out[[k]] <- here
    }
  }
  out
}

# A figure's key: its label in the draft (fig-design for
# figures/fig1-design.png), else its file stem
figure_key <- function(labels, stem) {
  if (is.null(labels) || !nrow(labels)) return(stem)
  i <- match(stem, labels$key)
  cand <- labels$key[grepl("^fig-", labels$key)]
  if (!is.na(i) && !is.na(labels$caption[i])) {
    same <- cand[labels$caption[match(cand, labels$key)] %in% labels$caption[i]]
    if (length(same)) return(same[1])
  }
  core <- sub("^fig[0-9]*[-_]", "", stem)
  hit <- cand[sub("^fig-", "", cand) == core]
  if (length(hit)) hit[1] else stem
}

# the three choices under one object, and where the draft has it now
placement_ui <- function(key, place = NA, now = NA) {
  if (is.null(key) || is.na(key) || !nzchar(key)) return(NULL)
  place <- unname(as.character(place)[1]); now <- unname(as.character(now)[1])
  place <- if (is.na(place) || !place %in% names(placement_choices)) NA else place
  htmltools::div(class = "th-place",
    htmltools::span(class = "th-place-label", "\u653e\u54ea\u88e1"),
    lapply(names(placement_choices), function(p) htmltools::tags$button(
      type = "button",
      class = paste("btn btn-sm th-place-btn", if (identical(place, p)) "th-place-on"),
      onclick = sprintf("Shiny.setInputValue('obj_place', {key: %s, place: '%s', n: Math.random()}, {priority: 'event'})",
                        js_quote(key), p),
      placement_choices[[p]])),
    if (!is.na(now)) htmltools::span(class = "th-place-now",
      paste0("\u7a3f\u5b50\u73fe\u5728\uff1a", if (now == "off") "\u6c92\u6709\u7528\u5230" else placement_choices[[now]]),
      if (!is.na(place) && place != now) htmltools::strong(class = "th-place-diff",
        " \u00b7 \u9084\u6c92\u7167\u505a\uff0cClaude \u4e0b\u4e00\u8f2a\u6703\u6539")))
}

placement_css <- "
.th-place{display:flex;flex-wrap:wrap;align-items:center;gap:6px;margin:6px 0 10px}
.th-place-label{font-size:.85em;opacity:.75;margin-right:2px}
.th-place-btn{border:1.5px solid var(--th-edge,#6272a4);background:transparent;color:inherit;padding:1px 10px;border-radius:12px}
.th-place .btn.th-place-btn.th-place-on,.th-place .btn.th-place-btn.th-place-on:hover,.th-place .btn.th-place-btn.th-place-on:focus{background:#bd93f9 !important;border-color:#bd93f9 !important;color:#282a36 !important;font-weight:600}
.th-place .btn.th-place-btn:not(.th-place-on):hover{border-color:#bd93f9}
.th-place-now{font-size:.85em;opacity:.75;margin-left:6px}
.th-place-diff{color:#ffb86c;opacity:1}
"

placement_server <- function(input, cur, notify) {
  shiny::observeEvent(input$obj_place, {
    a <- input$obj_place
    p <- cur()
    if (is.null(p) || is.null(p$path)) return()
    ok <- tryCatch({ set_placement(p$path, a$key, a$place); TRUE },
                   error = function(e) { notify(conditionMessage(e), "error"); FALSE })
    if (ok) notify(paste0(a$key, "\uff1a", placement_choices[[a$place]]))
  })
}
