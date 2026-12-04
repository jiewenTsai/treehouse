# How strict a paper is, and which steps the author may skip.
#
# plan.md's "Rigor" line (mentor 8.7) says how strict the paper is:
# strict (a top journal), standard (a journal, a full conference paper) or
# light (a conference abstract, a short paper). Each level makes some steps
# optional. An optional step may be skipped: treehouse appends a SKIP line
# to log.md with the author's reason, and a WITHDRAW line takes it back.
# Required steps are never skipped. Gate 1 (thresholds before the run) is
# required at every level.

rigor_levels <- c("strict", "standard", "light")
rigor_labels <- c(strict = "\u56b4\u683c", standard = "\u6a19\u6e96", light = "\u8f15\u91cf")
rigor_hints <- c(
  strict = "\u9802\u5c16\u671f\u520a\uff1a\u6bcf\u4e00\u6b65\u90fd\u8981\u505a\u3002",
  standard = "\u4e00\u822c\u671f\u520a\u3001\u7814\u8a0e\u6703\u5168\u6587\uff1a\u9ede\u53e5\u548c\u5c0d\u6297\u6aa2\u67e5\u53ef\u4ee5\u8df3\u904e\u3002",
  light = "\u7814\u8a0e\u6703\u6458\u8981\u3001\u77ed\u6587\uff1a\u53ea\u6709\u8a08\u756b\u3001\u95dc\u5361 1\u3001\u95dc\u9375\u8449\u5b50\u3001\u5beb\u4f5c\u548c\u7d44\u88dd\u662f\u5fc5\u586b\u3002")

# the steps each level leaves optional (the others are required)
rigor_optional <- list(
  strict = c("idea", "polish", "close"),
  standard = c("idea", "dots", "adversarial", "polish", "close"),
  light = c("idea", "leaves", "pyramid", "dots", "adversarial", "gate4", "polish", "gate5", "close"))

#' How strict the paper is
#' @param p A project from [read_project()].
#' @return "strict", "standard" or "light"; "standard" when plan.md does
#'   not say.
#' @keywords internal
paper_rigor <- function(p) {
  x <- grep("^Rigor\\s*[:\uff1a]", p$plan$raw %||% character(), value = TRUE)[1]
  if (is.na(x)) return("standard")
  v <- tolower(trimws(sub("^Rigor\\s*[:\uff1a]\\s*", "", x)))
  v <- sub("[^a-z].*$", "", v)
  if (v %in% rigor_levels) v else "standard"
}

#' The steps the author skipped
#'
#' SKIP lines in log.md whose part is `step.<id>`, unless a WITHDRAW line
#' took them back.
#' @param p A project from [read_project()].
#' @return Step ids.
#' @keywords internal
step_skips <- function(p) {
  lg <- p$log
  if (is.null(lg) || !nrow(lg)) return(character())
  lg <- lg[lg$type == "SKIP" & !lg$withdrawn & grepl("^step\\.", lg$part, ignore.case = TRUE), , drop = FALSE]
  unique(sub("^step\\.", "", tolower(trimws(lg$part))))
}

# one log.md line; a pipe inside a field is written \|
log_line <- function(type, part, what, why, who = "author", date = Sys.Date()) {
  f <- function(x) gsub("|", "\\|", gsub("[\r\n]+", " ", trimws(x)), fixed = TRUE)
  paste(format(date, "%Y-%m-%d"), type, f(part), f(what), f(why), who, sep = " | ")
}

# add lines at the end of log.md, never rewriting what is there
log_append <- function(path, lines) {
  f <- file.path(path, "log.md")
  old <- if (file.exists(f)) read_lines_utf8(f) else character()
  write_atomic(c(old, lines), f)
  invisible(f)
}

#' Skip an optional step, or take a skip back
#'
#' Skipping appends a SKIP line with the reason. Taking it back appends one
#' WITHDRAW line for each date the step was skipped on.
#' @param path The project folder.
#' @param id The step id.
#' @param reason Why it is skipped (required).
#' @param undo TRUE to take the skip back.
#' @keywords internal
step_skip <- function(path, id, reason = "", undo = FALSE) {
  p <- read_project(path)
  s <- flow_steps(p)
  i <- match(id, s$id)
  if (is.na(i)) stop("\u6c92\u6709\u9019\u4e00\u6b65\u3002", call. = FALSE)
  part <- paste0("step.", id)
  if (undo) {
    lg <- p$log
    hit <- lg$type == "SKIP" & !lg$withdrawn & tolower(lg$part) == part
    if (!any(hit)) return(invisible(FALSE))
    days <- unique(lg$date[hit])
    log_append(path, vapply(seq_along(days), function(k)
      log_line("WITHDRAW", part, paste("withdraws", format(days[k], "%Y-%m-%d")),
               "\u4f5c\u8005\u6539\u56de\u8981\u505a\u9019\u4e00\u6b65"), ""))
    return(invisible(TRUE))
  }
  if (!s$optional[i])
    stop("\u9019\u4e00\u6b65\u5728\u9019\u500b\u56b4\u683c\u5ea6\u662f\u5fc5\u586b\uff0c\u4e0d\u80fd\u8df3\u904e\u3002", call. = FALSE)
  if (!nzchar(trimws(reason))) stop("\u8acb\u5beb\u4e00\u53e5\u70ba\u4ec0\u9ebc\u8df3\u904e\u3002", call. = FALSE)
  log_append(path, log_line("SKIP", part, s$label[i], reason))
  invisible(TRUE)
}

#' Set how strict the paper is
#'
#' Writes plan.md's Rigor line (after the writing language, or the target
#' journal) and logs the change as a DECISION.
#' @param path The project folder.
#' @param level "strict", "standard" or "light".
#' @keywords internal
rigor_set <- function(path, level) {
  level <- match.arg(level, rigor_levels)
  f <- file.path(path, "plan.md")
  x <- read_lines_utf8(f)
  line <- paste0("Rigor: ", level, "   [strict / standard / light]")
  i <- grep("^Rigor\\s*[:\uff1a]", x)[1]
  if (!is.na(i)) {
    if (identical(sub("\\s.*$", "", trimws(sub("^Rigor\\s*[:\uff1a]\\s*", "", x[i]))), level)) return(invisible(FALSE))
    x[i] <- line
  } else {
    j <- grep("^(Writing language|Manuscript language|Target journal)\\s*:", x)
    h <- grep("^(## |\\| *Gate)", x)[1]
    j <- if (length(j)) max(j) else if (!is.na(h)) h - 1L else length(x)
    x <- append(x, line, j)
  }
  write_atomic(x, f)
  log_append(path, log_line("DECISION", "plan.rigor", paste("rigor =", level),
                            rigor_hints[[level]]))
  invisible(TRUE)
}
