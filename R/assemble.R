#' Assemble the manuscript into a Word file
#'
#' Copies the project (less its package library and the files brought in
#' from outside) to a temporary folder and renders paper/main.qmd there
#' with Quarto, so the project folder is not touched. The format follows
#' main.qmd (see [word_format()]): a Chinese manuscript (`lang: zh-...`) gets
#' the layout of the Bulletin of Educational Psychology; otherwise apaquarto
#' when main.qmd asks for it, else plain Word. Figures and tables go one per
#' page (before the references for Chinese, after them for apaquarto) or stay
#' in the text, as `floats` says.
#' @param path Project folder.
#' @param outfile Where to write the .docx.
#' @param bin Path to quarto.
#' @param floats "pages" (one figure or table per page) or "text" (in the
#'   text, where it is first mentioned). NULL follows main.qmd: the
#'   apaquarto option `floatsintext: true` means "text". See [word_floats()].
#' @param main The main file in paper/: main.qmd, or a translation such as
#'   main.en.qmd (see [manuscript_versions()]).
#' @return A list: the format, the problems Quarto reported (character) and
#'   the log.
#' @export
assemble_word <- function(path, outfile, bin = quarto_bin(), floats = NULL,
                          main = "main.qmd") {
  w <- word_start(path, bin, floats, main)
  on.exit(word_cleanup(w), add = TRUE)
  w$process$wait(600 * 1000)
  if (w$process$is_alive()) w$process$kill()
  word_finish(w, outfile)
}

# The folders a render never reads: the package library, manuscripts and
# reviews from outside, and Word files the author sent back
word_skip <- "^(renv/(library|staging|local)|packrat/lib[^/]*|source|reviews|paper/returned)/"

# Start rendering in the background. Copies what the manuscript needs to a
# temporary folder and returns the running render, so the app can go on
# while Quarto works (see word_finish()).
word_start <- function(path, bin = quarto_bin(), floats = NULL, main = "main.qmd") {
  main_file <- main
  main <- file.path(path, "paper", main_file)
  if (!file.exists(main)) stop("\u9084\u6c92\u6709 paper/main.qmd\uff0c\u5f62\u6210\u671f\u7b2c 3 \u6b65\u624d\u6703\u5efa\u3002", call. = FALSE)
  if (!nzchar(bin)) stop("\u627e\u4e0d\u5230 Quarto\uff08\u88dd\u4e86 Positron\u3001RStudio \u6216 Quarto \u5c31\u6709\uff09\u3002", call. = FALSE)
  fmt <- word_format(main)
  if (is.null(floats)) floats <- word_floats(main)
  floats <- match.arg(floats, c("pages", "text"))
  if (fmt == "apaquarto" && !nzchar(apaquarto_version(path)))
    stop("\u9019\u500b\u5c08\u6848\u9084\u6c92\u6709 apaquarto\uff0c\u5148\u6309\u300c\u4e0b\u8f09 apaquarto\u300d\u3002", call. = FALSE)

  stage <- tempfile("th-word-")
  dir.create(stage)
  files <- export_files(path, "review")
  for (f in files[!grepl(word_skip, files)]) {
    dir.create(dirname(file.path(stage, f)), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(path, f), file.path(stage, f), copy.date = TRUE)
  }
  meta <- file.path(stage, "treehouse-word.yml")
  writeLines(word_metadata(fmt), meta, useBytes = TRUE)
  to <- switch(fmt, apaquarto = "apaquarto-docx", "docx")
  log <- file.path(stage, "treehouse-render.log")
  # an older main.docx may sit in the copy, so look for files the render wrote
  before <- Sys.time()
  px <- tryCatch(processx::process$new(bin, c("render", main_file, "--to", to, "--metadata-file", meta,
                                               "-M", paste0("floatsintext:", tolower(floats == "text"))),
                                       wd = file.path(stage, "paper"), env = c("current", pandoc_env(bin)),
                                       stdout = log, stderr = "2>&1", cleanup_tree = TRUE),
                 error = function(e) { unlink(stage, recursive = TRUE); stop(e) })
  list(process = px, stage = stage, log = log, main = main_file, format = fmt,
       floats = floats, before = before, started = Sys.time())
}

# After the render: copy the Word file to outfile, or stop with the last
# lines Quarto printed
word_finish <- function(w, outfile) {
  status <- w$process$get_exit_status() %||% -1L
  log <- if (file.exists(w$log)) strip_ansi(paste(read_lines_utf8(w$log), collapse = "\n")) else ""
  docx <- list.files(w$stage, "\\.docx$", recursive = TRUE)
  docx <- docx[!grepl("(^|/)_extensions/", docx) & file.mtime(file.path(w$stage, docx)) >= w$before]
  want <- file.path("paper", sub("\\.qmd$", ".docx", w$main))
  if (want %in% docx) docx <- want
  if (status != 0 || !length(docx)) {
    tail <- utils::tail(strsplit(log, "\n")[[1]], 15)
    stop("Quarto \u6c92\u6709\u7522\u751f Word\uff1a\n", paste(tail, collapse = "\n"), call. = FALSE)
  }
  file.copy(file.path(w$stage, docx[1]), outfile, overwrite = TRUE)
  list(format = w$format, floats = w$floats, problems = render_problems(log), log = log)
}

word_cleanup <- function(w) {
  if (is.null(w)) return(invisible())
  if (w$process$is_alive()) w$process$kill_tree()
  unlink(w$stage, recursive = TRUE)
}

#' The Word format a manuscript asks for
#'
#' "bep-zh" when main.qmd sets a Chinese `lang` (zh, zh-TW, ...): the
#' manuscript format of the Bulletin of Educational Psychology (Taiwan).
#' Otherwise "apaquarto" when its format is apaquarto-docx, else "docx".
#' @param main Path to main.qmd.
#' @export
word_format <- function(main) {
  y <- front_matter(main)
  lang <- if (is.null(y$lang)) "" else as.character(y$lang)[1]
  if (grepl("^zh", lang, ignore.case = TRUE)) return("bep-zh")
  fmt <- y$format
  names <- if (is.list(fmt)) names(fmt) else as.character(fmt)
  if ("apaquarto-docx" %in% names) "apaquarto" else "docx"
}

#' Where a manuscript puts its figures and tables
#'
#' "text" when main.qmd sets the apaquarto option `floatsintext: true`,
#' else "pages" (one per page).
#' @param main Path to main.qmd.
#' @export
word_floats <- function(main) {
  v <- front_matter(main)$floatsintext
  if (isTRUE(v) || identical(tolower(as.character(v))[1], "true")) "text" else "pages"
}

word_format_labels <- c(
  "bep-zh" = "\u6559\u80b2\u5fc3\u7406\u5b78\u5831\u4e2d\u6587\u7a3f\uff08lang: zh\uff09",
  apaquarto = "APA \u7b2c 7 \u7248\uff08apaquarto\uff09",
  docx = "\u4e00\u822c Word\uff08main.qmd \u6c92\u6307\u5b9a apaquarto\uff09"
)

# The YAML header of a qmd file as a list; empty when it has none
front_matter <- function(main) {
  x <- paste(read_lines_utf8(main), collapse = "\n")
  if (!grepl("^\\s*---\\s*\n", x)) return(list())
  y <- tryCatch(yaml::yaml.load(sub("(?s)^\\s*---\\s*\n(.*?)\n---.*$", "\\1", x, perl = TRUE)),
                error = function(e) list())
  if (is.list(y)) y else list()
}

# The metadata file passed to quarto render: the files of each format,
# from inst/word.
word_metadata <- function(fmt) {
  f <- function(...) normalizePath(system.file("word", ..., package = "treehouse"), "/", mustWork = TRUE)
  m <- if (fmt == "bep-zh") {
    list(csl = f("zh", "bep-zh.csl"), `reference-doc` = f("zh", "reference.docx"),
         filters = list(list(path = f("zh", "bep-zh.lua"), at = "post-render")))
  } else {
    list(filters = list(list(path = f("en", "float-pages.lua"), at = "post-render")))
  }
  yaml::as.yaml(m)
}

# pandoc's own word list has no Chinese entries; Quarto's numbering
# (\u5716, \u8868) comes from Quarto and is not affected
harmless_warnings <- "Could not load translations for|has no translation defined"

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
  out <- out[nzchar(out) & !grepl(harmless_warnings, out)]
  unique(out)
}
