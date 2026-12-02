leaf_states <- c("todo", "running", "passed", "failed", "inconclusive",
                 "described", "dropped")

#' Read a mentor status.yaml
#'
#' @param path Path to status.yaml.
#' @return The parsed list with leaves as a data frame, or NULL when the
#'   file is missing or cannot be parsed (attribute "error" holds why).
#' @export
read_status <- function(path) {
  if (!file.exists(path)) return(NULL)
  s <- tryCatch(yaml::yaml.load(paste(read_lines_utf8(path), collapse = "\n")),
                error = function(e) e)
  if (inherits(s, "error")) {
    return(structure(list(), error = conditionMessage(s)))
  }
  if (!is.list(s)) return(structure(list(), error = "not a YAML mapping"))
  lv <- s$leaves
  # leaves may be written as a list of items with an id field
  if (length(lv) && is.null(names(lv)))
    names(lv) <- vapply(lv, function(x) as.character(x$id %||% NA), "")
  if (length(lv) && is.list(lv) && all(vapply(lv, is.list, TRUE))) {
    s$leaves <- data.frame(
      id = names(lv),
      claim = vapply(lv, function(x) as.character(x$claim %||% NA), ""),
      kill = vapply(lv, function(x) isTRUE(x$kill), TRUE),
      state = vapply(lv, function(x) tolower(as.character(x$state %||% NA)), ""),
      object = vapply(lv, function(x) as.character(x$object %||% NA), ""),
      report = vapply(lv, function(x) as.character(x$report %||% NA), ""),
      stringsAsFactors = FALSE, row.names = NULL
    )
    s$leaves <- s$leaves[!is.na(s$leaves$id) & nzchar(s$leaves$id), , drop = FALSE]
  } else {
    s$leaves <- NULL
  }
  s
}

`%||%` <- function(a, b) if (is.null(a)) b else a
