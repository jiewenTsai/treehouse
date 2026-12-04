# The manuscript as treehouse shows and assembles it.
#
# Languages: plan.md's "Writing language" is the language the draft is
# written in (phase 2). The output language is chosen when the Word file is
# made: the writing language is paper/main.qmd; another language is a
# translation Claude makes beside it, paper/main.<code>.qmd with its own
# parts (<part>.<code>.qmd), so the same figures, bib and extensions serve
# both.

lang_code <- function(x) {
  if (is.na(x) || !nzchar(x)) return(NA_character_)
  if (grepl("^zh", x, ignore.case = TRUE)) return("zh")
  if (grepl("^en", x, ignore.case = TRUE)) return("en")
  tolower(sub("[-_].*$", "", x))
}

lang_names <- c(zh = "\u4e2d\u6587", en = "\u82f1\u6587")

lang_name <- function(code) {
  if (is.na(code)) return("\u9084\u6c92\u5b9a")
  if (code %in% names(lang_names)) lang_names[[code]] else code
}

#' The manuscript versions in a project
#'
#' paper/main.qmd in the writing language, and each translation
#' paper/main.<code>.qmd.
#' @param path Project folder.
#' @return Data frame: file (relative to paper/), code, original (TRUE for
#'   main.qmd).
#' @keywords internal
manuscript_versions <- function(path) {
  d <- file.path(path, "paper")
  out <- data.frame(file = character(), code = character(), original = logical(),
                    stringsAsFactors = FALSE)
  if (!dir.exists(d)) return(out)
  if (file.exists(file.path(d, "main.qmd"))) {
    l <- front_matter(file.path(d, "main.qmd"))$lang
    code <- lang_code(if (is.null(l)) "en" else as.character(l)[1])
    out[nrow(out) + 1, ] <- list("main.qmd", code, TRUE)
  }
  tr <- list.files(d, "^main\\.[a-z]{2}\\.qmd$")
  for (f in tr) out[nrow(out) + 1, ] <- list(f, sub("^main\\.([a-z]{2})\\.qmd$", "\\1", f), FALSE)
  out[!duplicated(out$code), , drop = FALSE]
}

# The request that asks Claude for a translation in `code`
translate_prompt <- function(code) {
  to <- if (code == "zh") "zh-TW" else code
  paste0("\u7528 mentor-writing \u628a\u7a3f\u5b50\u7ffb\u6210", lang_name(code), "\u5c0d\u7167\u7a3f\uff1a",
         "paper/main.qmd include \u7684\u6bcf\u500b\u90e8\u5206\u5404\u5b58\u4e00\u4efd <\u90e8\u5206>.", code, ".qmd\uff0c",
         "\u518d\u5efa paper/main.", code, ".qmd\uff08lang: ", to, "\uff0cinclude \u6307\u5411 .", code, ".qmd \u7684\u6a94\u6848\uff09\u3002",
         "\u6578\u5b57\u3001\u5f15\u7528\u3001\u5716\u8868\u6a19\u7c64\u548c\u4ea4\u53c9\u53c3\u7167\u90fd\u4e0d\u8b8a\uff0c\u539f\u7a3f\u4e0d\u52d5\u3002\u7ffb\u597d\u5f8c\u544a\u8a34\u6211\u54ea\u4e9b\u8a5e\u8981\u6211\u78ba\u8a8d\u3002")
}

# ---- reading view -----------------------------------------------------------

# The label of the fenced div each line sits in, as ::: {#tbl-x}; "" when
# none. Lines inside a code block are not read as fences.
div_labels <- function(x) {
  div <- character(length(x)); open <- character(); code <- FALSE
  for (n in seq_along(x)) {
    if (grepl("^\\s*```", x[n])) code <- !code
    else if (!code && grepl("^:::+\\s*\\{", x[n])) {
      m <- regmatches(x[n], regexpr("(?<=\\{#)[A-Za-z0-9_-]+", x[n], perl = TRUE))
      open <- c(open, if (length(m)) m else "")
    } else if (!code && grepl("^:::+\\s*$", x[n]) && length(open)) open <- utils::head(open, -1)
    lab <- open[nzchar(open)]
    div[n] <- if (length(lab)) lab[length(lab)] else ""
  }
  div
}

#' The draft's qmd files
#'
#' main.qmd and the files it includes, in order, when main.qmd exists: a
#' part left in paper/ but not included is not part of the paper. Without
#' main.qmd, every qmd file but the translations.
#' @param path Project folder.
#' @return Full paths.
#' @keywords internal
paper_qmds <- function(path) {
  d <- file.path(path, "paper")
  if (!dir.exists(d)) return(character())
  main <- file.path(d, "main.qmd")
  if (!file.exists(main)) {
    f <- list.files(d, "\\.qmd$", full.names = TRUE)
    return(f[!grepl("\\.[a-z]{2}(-[A-Za-z]{2,4})?\\.qmd$", basename(f))])
  }
  seen <- character()
  walk <- function(f, depth = 0) {
    f <- norm_path(f)
    if (!file.exists(f) || f %in% seen || depth > 5) return()
    seen <<- c(seen, f)
    inc <- regmatches(read_lines_utf8(f),
                      regexpr("(?<=\\{\\{<)\\s*include\\s+[^ >]+", read_lines_utf8(f), perl = TRUE))
    for (i in sub("^\\s*include\\s+", "", inc)) walk(file.path(dirname(f), i), depth + 1)
  }
  walk(main)
  seen
}

#' The manuscript as one markdown text, for reading in the app
#'
#' Follows main's includes in order; drops the YAML header (title and
#' abstract are kept), comments, code chunks and Quarto shortcodes. An image
#' becomes a line with its caption.
#' @param path Project folder.
#' @param main The main file in paper/.
#' @keywords internal
manuscript_markdown <- function(path, main = "main.qmd") {
  d <- file.path(path, "paper")
  f <- file.path(d, main)
  if (!file.exists(f)) return(NA_character_)
  fm <- front_matter(f)
  expand <- function(file, depth = 0) {
    if (!file.exists(file) || depth > 5) return(character())
    x <- read_lines_utf8(file)
    if (length(x) && grepl("^---\\s*$", x[1])) {
      e <- which(grepl("^---\\s*$", x))[2]
      if (!is.na(e)) x <- x[-seq_len(e)]
    }
    out <- character()
    for (ln in x) {
      m <- regmatches(ln, regexec("\\{\\{<\\s*include\\s+([^ >]+)\\s*>\\}\\}", ln))[[1]]
      if (length(m) == 2) out <- c(out, expand(file.path(dirname(file), m[2]), depth + 1), "")
      else out <- c(out, ln)
    }
    out
  }
  x <- expand(f)
  txt <- paste(x, collapse = "\n")
  txt <- gsub("(?s)<!--.*?-->", "", txt, perl = TRUE)
  txt <- gsub("(?s)\n```\\{[^}]*\\}.*?\n```", "\n", txt, perl = TRUE)
  txt <- gsub("\\{\\{<[^>]*>\\}\\}", "", txt)
  txt <- gsub("(?m)^:::.*$", "", txt, perl = TRUE)
  # images: keep the caption only
  txt <- gsub("!\\[([^]]*)\\]\\([^)]*\\)(\\{[^}]*\\})?", "*[\u5716\uff1a\\1]*", txt)
  head <- c(if (!is.null(fm$title)) paste0("# ", fm$title),
            if (!is.null(fm$abstract)) c("", paste0(
              if (identical(lang_code(as.character(fm$lang %||% "en")[1]), "zh")) "**\u6458\u8981**\u3000" else "**Abstract.** ",
              fm$abstract)), "")
  gsub("\n{3,}", "\n\n", paste(c(head, txt), collapse = "\n"))
}

# ---- tables -------------------------------------------------------------------

#' Tables in the manuscript (markdown pipe tables with their caption line)
#' @keywords internal
paper_tables <- function(path) {
  d <- file.path(path, "paper")
  if (!dir.exists(d)) return(list())
  files <- paper_qmds(path)
  out <- list()
  for (f in files) {
    x <- read_lines_utf8(f)
    div <- div_labels(x)
    i <- 1
    while (i <= length(x)) {
      if (grepl("^\\s*\\|", x[i])) {
        j <- i
        while (j < length(x) && grepl("^\\s*\\|", x[j + 1])) j <- j + 1
        cap <- ""; note <- ""; label <- ""
        k <- j + 1
        while (k <= length(x) && !nzchar(trimws(x[k]))) k <- k + 1
        if (k <= length(x) && grepl("^:\\s", x[k])) {
          a <- regmatches(x[k], regexpr("\\{[^}]*\\}", x[k]))
          if (length(a)) {
            m <- regmatches(a, regexec("apa-note\\s*=\\s*\"([^\"]*)\"", a))[[1]]
            if (length(m)) note <- m[2]
            m <- regmatches(a, regexpr("#[A-Za-z0-9_-]+", a))
            if (length(m)) label <- sub("^#", "", m)
          }
          cap <- trimws(gsub("\\{[^}]*\\}", "", sub("^:\\s*", "", x[k])))
        }
        if (!nzchar(label)) label <- div[i]
        # or an anchor line just before it, []{#label}: unlike a div, it
        # keeps the paragraph that parts two tables in Word
        if (!nzchar(label)) {
          k0 <- i - 1L
          while (k0 >= 1 && !nzchar(trimws(x[k0]))) k0 <- k0 - 1L
          if (k0 >= 1 && grepl("^\\[\\]\\{#[A-Za-z0-9_-]+\\}\\s*$", x[k0]))
            label <- sub("^\\[\\]\\{#([A-Za-z0-9_-]+)\\}\\s*$", "\\1", x[k0])
        }
        if (j - i >= 1) out[[length(out) + 1]] <- list(file = basename(f), caption = cap,
          note = note, label = label, md = paste(x[i:j], collapse = "\n"))
        i <- j + 1
      } else i <- i + 1
    }
  }
  out
}

#' The folder that holds the current report version
#'
#' mentor keeps the current version at the top of report/ and moves older
#' ones into report/old/. A project may instead keep each version in its own
#' folder (report/v0.3/ with its VERSION): then the newest such folder wins,
#' unless report/VERSION itself names a newer one.
#' @param path Project folder.
#' @return The folder, as a path.
#' @keywords internal
report_root <- function(path) {
  d <- file.path(path, "report")
  if (!dir.exists(d)) return(d)
  subs <- list.dirs(d, recursive = FALSE, full.names = FALSE)
  vs <- subs[grepl("^v?[0-9]+(\\.[0-9]+)*$", subs) & file.exists(file.path(d, subs, "VERSION"))]
  if (!length(vs)) return(d)
  num <- function(x) numeric_version(sub("^v", "", x))
  best <- vs[order(num(vs), decreasing = TRUE)][1]
  top <- if (file.exists(file.path(d, "VERSION"))) read_lines_utf8(file.path(d, "VERSION")) else character()
  top <- sub("^\\s*v?([0-9]+(\\.[0-9]+)*).*$", "\\1", top[nzchar(trimws(top))][1] %||% "")
  if (grepl("^[0-9]+(\\.[0-9]+)*$", top) && numeric_version(top) >= num(best)) return(d)
  file.path(d, best)
}

# files of the current report version, relative to report/; other versions
# (version folders, old/) are left out
report_files <- function(path, pattern = NULL) {
  d <- file.path(path, "report")
  root <- report_root(path)
  if (!dir.exists(root)) return(character())
  f <- list.files(root, pattern, recursive = TRUE)
  if (identical(root, d)) f <- f[!grepl("^(v?[0-9]+(\\.[0-9]+)*|old|archive)/", f)]
  else f <- file.path(basename(root), f)
  f
}

#' Result tables of the report: small CSV files of the current version
#' @return Paths relative to report/.
#' @keywords internal
report_tables <- function(path, max_rows = 200) {
  d <- file.path(path, "report")
  f <- report_files(path, "\\.csv$")
  if (!length(f)) return(character())
  f <- f[!grepl("(^|/)(estimates|data)/|raw|_reps\\.csv$", f)]
  keep <- vapply(f, function(x) {
    n <- tryCatch(length(read_lines_utf8(file.path(d, x))), error = function(e) Inf)
    n - 1 <= max_rows
  }, logical(1))
  f[keep]
}

# ---- the author's edited Word file -------------------------------------------

#' Bring back the Word file the author edited
#'
#' Copies it to paper/returned/ with a time stamp and converts it to
#' markdown beside it (tracked changes kept as marks), the same way as any
#' file brought in from outside, so Claude can read the text copy and merge
#' the edits into the qmd files.
#' @param path Project folder.
#' @param file The uploaded .docx.
#' @param name Its original name.
#' @param bin Path to quarto (its pandoc does the conversion).
#' @return The two paths, relative to the project.
#' @keywords internal
return_docx <- function(path, file, name = basename(file), bin = quarto_bin()) {
  if (!grepl("\\.docx$", name, ignore.case = TRUE)) stop("\u53ea\u6536 Word \u6a94\uff08.docx\uff09\u3002", call. = FALSE)
  r <- intake_one(path, file.path(path, "paper", "returned"), file, name, bin)
  list(docx = r$file, md = r$text)
}

merge_prompt <- function(ret) {
  paste0("\u6211\u6539\u597d\u7684 Word \u4ea4\u56de\u4f86\u4e86\uff1a", ret$docx,
         if (!is.na(ret$md)) paste0("\uff08\u6587\u5b57\u7248 ", ret$md, "\uff0c\u8ffd\u8e64\u4fee\u8a02\u6709\u6a19\u8a18\uff09"), "\u3002",
         "\u5c0d\u7167 paper/ \u7684 qmd\uff0c\u628a\u6211\u7684\u4fee\u6539\u4f75\u56de\u53bb\uff1b\u52d5\u5230\u4e3b\u5f35\u3001\u6578\u5b57\u6216\u6a39\u7684\u5730\u65b9\u5148\u505c\u4e0b\u4f86\uff0c\u5217\u7d66\u6211\u770b\uff0c",
         "\u8981\u4e0d\u8981 REOPEN \u7531\u6211\u6c7a\u5b9a\u3002\u5176\u9918\u7167 mentor-writing \u6f64\u7a3f\uff0c\u6700\u5f8c\u5217\u51fa\u6539\u4e86\u54ea\u4e9b\u5730\u65b9\u3002")
}

# A small CSV as an HTML table; numbers rounded to three decimals
csv_table <- function(f, max_rows = 200) {
  d <- tryCatch(utils::read.csv(f, check.names = FALSE, stringsAsFactors = FALSE,
                                fileEncoding = "UTF-8"), error = function(e) NULL)
  if (is.null(d)) return(htmltools::p(class = "kit-hint", "(could not be read)"))
  d <- utils::head(d, max_rows)
  fmt <- function(x) if (is.numeric(x)) ifelse(is.na(x), "", format(round(x, 3), trim = TRUE)) else ifelse(is.na(x), "", as.character(x))
  htmltools::tags$table(class = "table table-sm",
    htmltools::tags$thead(htmltools::tags$tr(lapply(names(d), htmltools::tags$th))),
    htmltools::tags$tbody(lapply(seq_len(nrow(d)), function(i)
      htmltools::tags$tr(lapply(d, function(col) htmltools::tags$td(fmt(col[i])))))))
}

manuscript_css <- "
.th-manuscript { max-width: 46em; padding: 12px 18px; border: 1.5px solid var(--th-edge, #44475a); border-radius: 10px; line-height: 1.75; }
.th-manuscript h1 { font-size: 1.3rem; } .th-manuscript h2 { font-size: 1.1rem; } .th-manuscript h3 { font-size: 1rem; }
.th-manuscript table, .th-ptable table, .th-csv table { font-size: .85rem; border-collapse: collapse; margin: 6px 0 12px 0; }
.th-manuscript th, .th-manuscript td, .th-ptable th, .th-ptable td, .th-csv th, .th-csv td { border-bottom: 1px solid rgba(255,255,255,.15); padding: 3px 10px; text-align: left; }
.th-csv { overflow-x: auto; }
.th-md { line-height: 1.7; max-width: 60em; }
.th-md h1 { font-size: 1.15rem; } .th-md h2 { font-size: 1.05rem; margin-top: 1.2em; } .th-md h3, .th-md h4 { font-size: .95rem; margin-top: 1.1em; }
.th-start > ul:has(> li > strong:first-child) { list-style: none; padding-left: 0; }
.th-tscroll { overflow-x: auto; margin: 8px 0 14px 0; }
.th-md table { width: 100%; border-collapse: collapse; font-size: .85rem; }
.th-md th, .th-md td { border: 1px solid var(--th-edge, #44475a); padding: 4px 10px; text-align: left; vertical-align: top; }
.th-md th, .th-md td { min-width: 6.5em; }
.th-md td { overflow-wrap: anywhere; }
.th-md th { background: var(--th-raise, #343746); }
.th-md blockquote { margin: 8px 0; padding: 6px 12px; border-left: 3px solid #8be9fd; color: var(--th-muted, #a9adc1); }
.th-md blockquote p { margin: 0; }
.th-md hr { border: 0; border-top: 1px solid var(--th-edge, #44475a); margin: 16px 0; opacity: 1; }
.th-md code { color: #f1fa8c; background: transparent; }
.th-return { margin: 10px 0 16px 0; padding: 10px 14px; border: 1.5px dashed #8be9fd; border-radius: 10px; }
.th-intake-btns { display: flex; flex-wrap: wrap; gap: 8px; margin: 4px 0 10px 0; }
.th-lang-missing { display: flex; align-items: center; gap: 10px; margin: 2px 0 8px 0; }
"
