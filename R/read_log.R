#' Read a mentor log.md
#'
#' Each entry is one line: `YYYY-MM-DD | TYPE | part | what | why | who`.
#' Lines that do not match are skipped. A literal pipe inside a field is
#' written `\\|`; a line with extra bare pipes keeps the first three fields
#' and the last one, and glues the rest into what and why.
#'
#' @param path Path to log.md.
#' @return A data frame with columns date, type, part, what, why, who.
#' @export
read_log <- function(path) {
  empty <- data.frame(
    date = as.Date(character()), type = character(), part = character(),
    what = character(), why = character(), who = character(),
    stringsAsFactors = FALSE
  )
  if (!file.exists(path)) return(empty)
  lines <- read_lines_utf8(path)
  lines <- lines[grepl("^\\s*\\d{4}-\\d{2}-\\d{2}\\s*\\|", lines)]
  if (!length(lines)) return(empty)
  # fields are separated by " | "; a pipe with no space on one side (as in
  # |N(0, 1)|) or escaped as \\| belongs to the text
  split_line <- function(x) {
    f <- strsplit(x, "(?<!\\\\)\\s+\\|\\s+", perl = TRUE)[[1]]
    if (length(f) < 5) f <- strsplit(x, "(?<!\\\\)\\|", perl = TRUE)[[1]]
    trimws(gsub("\\|", "|", f, fixed = TRUE))
  }
  rows <- lapply(lines, function(x) {
    f <- split_line(x)
    # the "what" or "why" field may itself contain a pipe: keep the first
    # three, the last one, and glue the middle back together
    if (length(f) > 6) {
      mid <- f[4:(length(f) - 1)]
      f <- c(f[1:3], mid[1], paste(mid[-1], collapse = " | "), f[length(f)])
    }
    length(f) <- 6
    f[is.na(f)] <- ""
    f
  })
  m <- do.call(rbind, rows)
  out <- data.frame(
    date = as_ymd(m[, 1]), type = toupper(m[, 2]), part = m[, 3],
    what = m[, 4], why = m[, 5], who = m[, 6],
    stringsAsFactors = FALSE
  )
  out[!is.na(out$date), , drop = FALSE]
}
