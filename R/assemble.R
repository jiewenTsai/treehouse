#' Assemble the manuscript into a Word file
#'
#' Copies the project to a temporary folder and renders paper/main.qmd there
#' with Quarto, so the project folder is not touched. Uses apaquarto when
#' main.qmd asks for it (format apaquarto-docx), plain Word otherwise.
#' @param path Project folder.
#' @param outfile Where to write the .docx.
#' @param bin Path to quarto.
#' @return A list: the problems Quarto reported (character) and the log.
#' @export
assemble_word <- function(path, outfile, bin = quarto_bin()) {
  main <- file.path(path, "paper", "main.qmd")
  if (!file.exists(main)) stop("\u9084\u6c92\u6709 paper/main.qmd\uff0c\u5f62\u6210\u671f\u7b2c 3 \u6b65\u624d\u6703\u5efa\u3002", call. = FALSE)
  if (!nzchar(bin)) stop("\u627e\u4e0d\u5230 Quarto\uff08\u88dd\u4e86 Positron\u3001RStudio \u6216 Quarto \u5c31\u6709\uff09\u3002", call. = FALSE)
  to <- word_format(main)
  if (to == "apaquarto-docx" && !nzchar(apaquarto_version(path)))
    stop("\u9019\u500b\u5c08\u6848\u9084\u6c92\u6709 apaquarto\uff0c\u5148\u6309\u300c\u4e0b\u8f09 apaquarto\u300d\u3002", call. = FALSE)

  stage <- tempfile("th-word-")
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  dir.create(stage)
  for (f in export_files(path, "review")) {
    dir.create(dirname(file.path(stage, f)), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(path, f), file.path(stage, f))
  }
  wd <- file.path(stage, "paper")
  old <- list.files(stage, "\\.docx$", recursive = TRUE)
  r <- tryCatch(processx::run(bin, c("render", "main.qmd", "--to", to),
                              wd = wd, timeout = 600, error_on_status = FALSE),
                error = function(e) list(status = -1, stdout = "", stderr = conditionMessage(e)))
  log <- strip_ansi(paste(r$stdout, r$stderr, sep = "\n"))
  docx <- setdiff(list.files(stage, "\\.docx$", recursive = TRUE), old)
  if (r$status != 0 || !length(docx)) {
    tail <- utils::tail(strsplit(log, "\n")[[1]], 15)
    stop("Quarto \u6c92\u6709\u7522\u751f Word\uff1a\n", paste(tail, collapse = "\n"), call. = FALSE)
  }
  file.copy(file.path(stage, docx[1]), outfile, overwrite = TRUE)
  list(problems = render_problems(log), log = log)
}

# The Word format main.qmd asks for: apaquarto-docx, else docx.
word_format <- function(main) {
  x <- paste(read_lines_utf8(main), collapse = "\n")
  y <- tryCatch(yaml::yaml.load(sub("(?s)^\\s*---\\s*\n(.*?)\n---.*$", "\\1", x, perl = TRUE)),
                error = function(e) list())
  fmt <- y$format
  names <- if (is.list(fmt)) names(fmt) else as.character(fmt)
  if ("apaquarto-docx" %in% names) "apaquarto-docx" else "docx"
}

strip_ansi <- function(x) gsub("\033\\[[0-9;]*m", "", x)

# One line per WARNING or ERROR in a Quarto log, without the file path.
render_problems <- function(log) {
  lines <- strsplit(log, "\n")[[1]]
  hit <- grep("^\\s*(WARN(ING)?|ERROR)\\b", lines)
  out <- vapply(hit, function(i) {
    s <- sub("^\\s*(WARN(ING)?|ERROR)\\s*(\\([^)]*\\))?:?\\s*", "", lines[i])
    if (!nzchar(trimws(s)) && i < length(lines)) s <- lines[i + 1]
    trimws(s)
  }, "")
  unique(out[nzchar(out)])
}
