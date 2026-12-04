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
#   symbols:                  # what each symbol means (equations)
#     a_{il}: slope of step l of item i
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
  fm <- list(); body <- x; head <- character()
  if (length(x) && grepl("^---\\s*$", x[1])) {
    e <- which(grepl("^---\\s*$", x))[2]
    if (!is.na(e)) {
      if (e > 2) head <- x[2:(e - 1)]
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
               source = g("source"), script = g("script"), body = body,
               symbols = object_symbols_lines(head) %|0|% object_symbols(fm$symbols))
  card$checks <- object_checks(path, card)
  card$ok <- all(vapply(card$checks, function(k) isTRUE(k$has) || !isTRUE(k$trace), TRUE))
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
  # trace = FALSE: a missing part that is not a file (the object still traces)
  chk <- function(has, title, what, trace = TRUE) list(has = isTRUE(has), title = title, what = what, trace = trace)
  src_ok <- object_has_file(path, card$source)
  switch(card$kind,
    figure = list(),
    table = list(
      chk(src_ok, "\u6709\u8cc7\u6599\u6a94", card$source),
      chk(object_has_file(path, card$script), "\u6709\u7522\u8868\u7a0b\u5f0f", card$script)),
    equation = list(
      chk(nzchar(card$body), "\u6709\u63a8\u5c0e\u6b65\u9a5f", ""),
      chk(length(card$symbols) > 0, "\u6709\u7b26\u865f\u8aaa\u660e\uff08symbols\uff09",
          paste(names(card$symbols), collapse = ", "), trace = FALSE),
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

#' Captions and notes of the manuscript's figures and tables
#'
#' apaquarto writes a figure as `![Caption](../figures/x.png){#fig-x
#' apa-note="..."}`, a table caption as `: Caption {#tbl-x apa-note="..."}`,
#' or a code chunk with `#| label:`, `#| fig-cap:` / `#| tbl-cap:` and
#' `#| apa-note:`.
#' @param path The project folder.
#' @return A data frame: key (the label, and for an image also its file
#'   stem), caption, note.
#' @noRd
paper_labels <- function(path) {
  out <- data.frame(key = character(), caption = character(), note = character(),
                    stringsAsFactors = FALSE)
  d <- file.path(path, "paper")
  if (!dir.exists(d)) return(out)
  files <- list.files(d, "\\.qmd$", full.names = TRUE)
  files <- files[!grepl("\\.[a-z]{2}(-[A-Za-z]{2,4})?\\.qmd$", basename(files))]
  add <- function(key, cap = NA_character_, note = NA_character_) {
    for (k in key) {
      i <- match(k, out$key)
      if (is.na(i)) { out[nrow(out) + 1, ] <<- list(k, NA_character_, NA_character_); i <- nrow(out) }
      if (!is.na(cap) && nzchar(cap)) out$caption[i] <<- cap
      if (!is.na(note) && nzchar(note)) out$note[i] <<- note
    }
  }
  attr_of <- function(a, k) {
    m <- regmatches(a, regexec(paste0(k, "\\s*=\\s*\"([^\"]*)\""), a))[[1]]
    if (length(m)) m[2] else NA_character_
  }
  unq <- function(x) gsub("^[\"']|[\"']$", "", trimws(x))
  for (f in files) {
    x <- read_lines_utf8(f)
    for (ln in x) {
      # an image: its caption, label and note
      img <- regmatches(ln, regexec("!\\[([^]]*)\\]\\(([^)]+)\\)(\\{[^}]*\\})?", ln))[[1]]
      if (length(img)) {
        a <- img[4]
        id <- regmatches(a, regexpr("#[A-Za-z0-9_-]+", a))
        add(c(tools::file_path_sans_ext(basename(img[3])), if (length(id)) sub("^#", "", id)),
            trimws(img[2]), attr_of(a, "apa-note"))
        next
      }
      # a table caption line
      if (grepl("^:\\s", ln)) {
        a <- regmatches(ln, regexpr("\\{[^}]*\\}", ln))
        id <- if (length(a)) regmatches(a, regexpr("#[A-Za-z0-9_-]+", a)) else character()
        if (length(id)) add(sub("^#", "", id), trimws(gsub("\\{[^}]*\\}", "", sub("^:\\s*", "", ln))),
                            if (length(a)) attr_of(a, "apa-note") else NA)
      }
    }
    # chunk options (#| in R and Python, %%| in Mermaid)
    lab <- NA_character_
    for (ln in x) {
      if (grepl("^```", ln)) lab <- NA_character_
      m <- regmatches(ln, regexec("^(#|%%)\\|\\s*label:\\s*\"?([A-Za-z0-9_-]+)", ln))[[1]]
      if (length(m)) { lab <- m[3]; add(lab) }
      if (is.na(lab)) next
      m <- regmatches(ln, regexec("^(#|%%)\\|\\s*(fig|tbl)-cap:\\s*(.*)$", ln))[[1]]
      if (length(m)) add(lab, unq(m[4]))
      m <- regmatches(ln, regexec("^(#|%%)\\|\\s*apa-note:\\s*(.*)$", ln))[[1]]
      if (length(m)) add(lab, NA, unq(m[3]))
    }
  }
  out
}

#' Notes under the manuscript's figures and tables
#' @param path The project folder.
#' @return A named character vector: label or image stem -> note.
#' @keywords internal
paper_notes <- function(path) {
  l <- paper_labels(path)
  l <- l[!is.na(l$note), , drop = FALSE]
  stats::setNames(l$note, l$key)
}

# The caption and note of a figure from the draft: by its file stem, or by
# its label (fig-design for figures/fig1-design.png)
paper_label_for <- function(labels, stem) {
  if (is.null(labels) || !nrow(labels)) return(NULL)
  i <- match(stem, labels$key)
  if (is.na(i)) {
    core <- sub("^fig[0-9]*[-_]", "", stem)
    i <- which(grepl("^fig-", labels$key) & sub("^fig-", "", labels$key) == core)[1]
  }
  if (is.na(i)) NULL else as.list(labels[i, ])
}

#' The display formulas of the manuscript
#'
#' Each `$$ ... $$`, with its label when written `$$ ... $$ {#eq-x}` and its
#' number when it has `\tag{}`.
#' @param path The project folder.
#' @return A data frame: label, tag, tex, file.
#' @noRd
paper_equations <- function(path) {
  out <- data.frame(label = character(), tag = character(), tex = character(),
                    file = character(), stringsAsFactors = FALSE)
  d <- file.path(path, "paper")
  if (!dir.exists(d)) return(out)
  files <- list.files(d, "\\.qmd$", full.names = TRUE)
  files <- files[!grepl("\\.[a-z]{2}(-[A-Za-z]{2,4})?\\.qmd$", basename(files))]
  re <- "(?s)\\$\\$(.+?)\\$\\$(?:[ \t]*\\{#(eq-[A-Za-z0-9_-]+)[^}]*\\})?"
  for (f in files) {
    txt <- paste(read_lines_utf8(f), collapse = "\n")
    txt <- gsub("(?s)\n```.*?\n```", "\n", txt, perl = TRUE)
    m <- gregexpr(re, txt, perl = TRUE)
    for (h in regmatches(txt, m)[[1]]) {
      p <- regmatches(h, regexec(re, h, perl = TRUE))[[1]]
      tex <- trimws(p[2])
      tag <- regmatches(tex, regexec("\\\\tag\\{([^}]*)\\}", tex))[[1]]
      out[nrow(out) + 1, ] <- list(if (length(p) >= 3) p[3] else "",
                                   if (length(tag)) tag[2] else "", tex, basename(f))
    }
  }
  out
}

# The symbols block of a card, read as written: YAML would turn a symbol
# such as n, y or no into a logical, and a backslash may stop it.
object_symbols_lines <- function(head) {
  i <- grep("^symbols\\s*:\\s*$", head)[1]
  if (is.na(i)) return(character())
  rest <- head[-seq_len(i)]
  end <- which(!grepl("^\\s+\\S|^\\s*-\\s", rest))[1]
  if (!is.na(end)) rest <- rest[seq_len(end - 1)]
  rest <- sub("^\\s*-?\\s*", "", rest)
  rest <- rest[grepl(":\\s", rest)]
  if (!length(rest)) return(character())
  unq <- function(v) gsub("^[\"']|[\"']$", "", trimws(v))
  key <- unq(sub(":\\s.*$", "", rest))
  stats::setNames(unq(sub("^.*?:\\s", "", rest, perl = TRUE)), key)
}

# use b when a is empty
`%|0|%` <- function(a, b) if (length(a)) a else b

# "a_{il}: meaning" lines or a YAML map -> named meanings
object_symbols <- function(x) {
  if (is.null(x) || !length(x)) return(character())
  if (!is.null(names(x)) && all(nzchar(names(x))))
    return(stats::setNames(vapply(x, function(v) paste(as.character(unlist(v)), collapse = " "), ""), names(x)))
  x <- as.character(unlist(x))
  x <- x[grepl(":", x)]
  stats::setNames(trimws(sub("^[^:]*:", "", x)), trimws(sub(":.*$", "", x)))
}

#' Symbols the draft writes as plain text
#'
#' Inline math must be LaTeX (`$c_{ik}$`); a symbol typed as plain text or
#' Unicode (`c_ik`, `lambda_i` with a Greek letter, `s^2`) is not set as
#' math here or in Word. Code, display math, inline math and labels are
#' left out.
#' @param path The project folder.
#' @return A data frame: file, line, hits (the symbols found), text.
#' @noRd
paper_bare_math <- function(path) {
  out <- data.frame(file = character(), line = integer(), hits = character(),
                    text = character(), stringsAsFactors = FALSE)
  d <- file.path(path, "paper")
  if (!dir.exists(d)) return(out)
  files <- list.files(d, "\\.qmd$", full.names = TRUE)
  files <- files[!grepl("\\.[a-z]{2}(-[A-Za-z]{2,4})?\\.qmd$", basename(files))]
  greek <- "\u0391-\u03a9\u03b1-\u03c9"
  re <- paste0("(?<![A-Za-z0-9_/.\\\\-])[A-Za-z", greek, "][\u0302\u0303\u0304]?",
               "(?:[_^](?:\\{[^}\\s]*\\}|[A-Za-z0-9", greek, "*]+))+",
               "|[", greek, "][\u0302\u0303\u0304]?")
  for (f in files) {
    x <- read_lines_utf8(f)
    fence <- grepl("^\\s*(```|~~~)", x)
    inside <- (cumsum(fence) %% 2 == 1) | fence
    if (length(x) && grepl("^---\\s*$", x[1])) {
      e <- which(grepl("^---\\s*$", x))[2]
      if (!is.na(e)) inside[seq_len(e)] <- TRUE
    }
    txt <- paste(ifelse(inside, "", x), collapse = "\n")
    # take out what is math or markup already, keeping line breaks
    blank <- function(t, pat) {
      m <- gregexpr(pat, t, perl = TRUE)
      regmatches(t, m) <- lapply(regmatches(t, m), function(h) gsub("[^\n]", " ", h))
      t
    }
    for (pat in c("(?s)\\$\\$.+?\\$\\$", "(?s)\\\\\\[.+?\\\\\\]", "\\\\\\(.+?\\\\\\)",
                  "\\$[^$\n]+\\$", "`+[^`]*`+", "\\{[^}\n]*\\}(?=\\s*$)", "\\{#[^}]*\\}",
                  "\\[@[^]]*\\]", "@[A-Za-z0-9_:-]+", "\\]\\([^)]*\\)", "https?://\\S+",
                  "<!--.*?-->", "\\{\\{<.*?>\\}\\}"))
      txt <- blank(txt, pat)
    y <- strsplit(txt, "\n", fixed = TRUE)[[1]]
    for (i in seq_along(y)) {
      h <- regmatches(y[i], gregexpr(re, y[i], perl = TRUE))[[1]]
      if (length(h)) out[nrow(out) + 1, ] <- list(basename(f), i,
        paste(unique(h), collapse = " "), trimws(x[i]))
    }
  }
  out
}
