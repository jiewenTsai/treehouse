# The objects a leaf is shown by: a figure, a table, an equation (a
# derivation), an algorithm or a code listing (mentor 8.7).
#
# Figures keep their own rule (trace_figures). Every other object, and the
# caption, note and leaf of any object, is a card in report/objects/: one
# Markdown file per object, named by its label, with a YAML header
#
#   ---
#   kind: equation            # figure, table, equation, algorithm or code
#   caption: The score is unbiased under C
#   note: Derived for the 2PL; the 3PL case is in the supplement.
#   leaf: 2a
#   source: R/sim.R:40-62     # where it comes from (see below)
#   script: report/check-eq1.R  # the program that makes or checks it
#   ---
#   (the derivation in LaTeX, or the algorithm in steps; empty for code)
#
# What makes each kind traceable (a file-level check only):
#   table      source (the CSV in report/) and script (what writes it)
#   equation   the derivation in the body, and script (a numeric or
#              symbolic check of the result)
#   algorithm  the steps in the body, and source (the program that runs it)
#   code       source, a file in the project, with its lines if given

object_kinds <- c("figure", "table", "equation", "algorithm", "code")
object_labels <- c(figure = "\u5716", table = "\u8868", equation = "\u516c\u5f0f\u63a8\u5c0e",
                   algorithm = "\u6f14\u7b97\u6cd5", code = "\u7a0b\u5f0f\u7247\u6bb5")
object_prefix <- c(fig = "figure", tbl = "table", tab = "table", eq = "equation",
                   alg = "algorithm", code = "code", lst = "code")

#' The object cards of a project
#'
#' Reads report/objects/*.md (in the current report version and at the top
#' of report/).
#' @param path The project folder.
#' @return A list of cards: label, file, kind, caption, note, leaf, source,
#'   script, body, checks (a list of has, title, what) and ok.
#' @keywords internal
object_cards <- function(path) {
  path <- norm_path(path)
  dirs <- unique(norm_path(c(file.path(report_root(path), "objects"),
                             file.path(path, "report", "objects"))))
  files <- unique(norm_path(unlist(lapply(dirs[dir.exists(dirs)], list.files,
                                          pattern = "\\.md$", full.names = TRUE))))
  cards <- lapply(sort(files), function(f) tryCatch(object_card(path, f), error = function(e) NULL))
  Filter(Negate(is.null), cards)
}

object_card <- function(path, f) {
  x <- read_lines_utf8(f)
  fm <- list(); body <- x
  if (length(x) && grepl("^---\\s*$", x[1])) {
    e <- which(grepl("^---\\s*$", x))[2]
    if (!is.na(e)) {
      fm <- if (e > 2) tryCatch(yaml::yaml.load(paste(x[2:(e - 1)], collapse = "\n")),
                                error = function(err) list()) else list()
      if (!is.list(fm)) fm <- list()
      body <- x[-seq_len(e)]
    }
  }
  g <- function(k) {
    v <- fm[[k]]
    if (is.null(v)) "" else trimws(paste(as.character(unlist(v)), collapse = ", "))
  }
  label <- tools::file_path_sans_ext(basename(f))
  kind <- tolower(g("kind"))
  if (!kind %in% object_kinds) {
    pre <- tolower(sub("[-_].*$", "", label))
    kind <- if (pre %in% names(object_prefix)) object_prefix[[pre]] else "equation"
  }
  body <- paste(body, collapse = "\n")
  body <- sub("^\\s+", "", sub("\\s+$", "", body))
  card <- list(label = label, file = rel_path(f, path), kind = kind,
               caption = g("caption"), note = g("note"), leaf = g("leaf"),
               source = g("source"), script = g("script"), body = body)
  card$checks <- object_checks(path, card)
  card$ok <- all(vapply(card$checks, function(k) isTRUE(k$has), TRUE))
  card
}

# "R/sim.R:40-62" -> file and lines; lines are NULL when not given
object_source <- function(path, src) {
  m <- regmatches(src, regexec("^(.*?):(\\d+)(?:-(\\d+))?$", src))[[1]]
  if (length(m)) {
    from <- as.integer(m[3]); to <- if (nzchar(m[4])) as.integer(m[4]) else from
    list(file = m[2], lines = c(from, to))
  } else list(file = src, lines = NULL)
}

object_has_file <- function(path, x) {
  if (!nzchar(x)) return(FALSE)
  all(file.exists(file.path(path, trimws(strsplit(x, ",\\s*")[[1]]))))
}

object_checks <- function(path, card) {
  chk <- function(has, title, what) list(has = isTRUE(has), title = title, what = what)
  src_ok <- object_has_file(path, card$source)
  switch(card$kind,
    figure = list(),
    table = list(
      chk(src_ok, "\u6709\u8cc7\u6599\u6a94", card$source),
      chk(object_has_file(path, card$script), "\u6709\u7522\u8868\u7a0b\u5f0f", card$script)),
    equation = list(
      chk(nzchar(card$body), "\u6709\u63a8\u5c0e\u6b65\u9a5f", ""),
      chk(object_has_file(path, card$script), "\u6709\u9a57\u7b97\u7a0b\u5f0f\uff08\u6578\u503c\u6216\u7b26\u865f\uff09", card$script)),
    algorithm = list(
      chk(nzchar(card$body), "\u6709\u6b65\u9a5f", ""),
      chk(src_ok, "\u6709\u5be6\u4f5c\u7684\u7a0b\u5f0f", card$source)),
    code = {
      s <- object_source(path, card$source)
      f <- file.path(path, s$file)
      n <- if (nzchar(s$file) && file.exists(f)) length(read_lines_utf8(f)) else 0L
      in_range <- n > 0 && (is.null(s$lines) || (s$lines[1] >= 1 && s$lines[2] >= s$lines[1] && s$lines[2] <= n))
      list(chk(n > 0, "\u6709\u7a0b\u5f0f\u6a94", s$file),
           chk(in_range, "\u884c\u865f\u9084\u5c0d\u5f97\u4e0a",
               if (is.null(s$lines)) "\u6574\u500b\u6a94\u6848" else paste(s$lines, collapse = "-")))
    },
    list())
}

# the lines a code card points to, for showing
object_code <- function(path, card) {
  if (nzchar(card$body)) return(card$body)
  s <- object_source(path, card$source)
  f <- file.path(path, s$file)
  if (!nzchar(s$file) || !file.exists(f)) return("")
  x <- read_lines_utf8(f)
  if (!is.null(s$lines)) x <- x[seq(max(1L, s$lines[1]), min(length(x), s$lines[2]))]
  paste(x, collapse = "\n")
}

#' Notes under the manuscript's figures and tables
#'
#' apaquarto writes a note as `apa-note="..."` on the image or the table
#' caption, or as `#| apa-note:` in a code chunk.
#' @param path The project folder.
#' @return A named character vector: label (fig-x, tbl-x) or image stem ->
#'   note.
#' @keywords internal
paper_notes <- function(path) {
  d <- file.path(path, "paper")
  if (!dir.exists(d)) return(character())
  files <- list.files(d, "\\.qmd$", full.names = TRUE)
  files <- files[!grepl("\\.[a-z]{2}(-[A-Za-z]{2,4})?\\.qmd$", basename(files))]
  out <- character()
  attr_of <- function(a, k) {
    m <- regmatches(a, regexec(paste0(k, "\\s*=\\s*\"([^\"]*)\""), a))[[1]]
    if (length(m)) m[2] else NA_character_
  }
  for (f in files) {
    x <- read_lines_utf8(f)
    # attributes in braces: images and table captions
    for (ln in grep("apa-note", x, value = TRUE, fixed = TRUE)) {
      a <- regmatches(ln, regexpr("\\{[^}]*apa-note[^}]*\\}", ln))
      if (!length(a)) next
      note <- attr_of(a, "apa-note")
      if (is.na(note)) next
      id <- regmatches(a, regexpr("#[A-Za-z0-9_-]+", a))
      if (length(id)) out[sub("^#", "", id)] <- note
      img <- regmatches(ln, regexec("!\\[[^]]*\\]\\(([^)]+)\\)", ln))[[1]]
      if (length(img)) out[tools::file_path_sans_ext(basename(img[2]))] <- note
    }
    # chunk options
    lab <- NA_character_
    for (ln in x) {
      if (grepl("^```\\{", ln)) lab <- NA_character_
      m <- regmatches(ln, regexec("^#\\|\\s*label:\\s*\"?([A-Za-z0-9_-]+)", ln))[[1]]
      if (length(m)) lab <- m[2]
      m <- regmatches(ln, regexec("^#\\|\\s*apa-note:\\s*\"?(.*?)\"?\\s*$", ln))[[1]]
      if (length(m) && !is.na(lab)) out[lab] <- m[2]
    }
  }
  out
}
