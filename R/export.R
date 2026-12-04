#' Pack a project into a zip file
#'
#' Two kinds of package. `"review"` holds every project file plus a
#' check sheet (see [check_sheet()]), a README and a
#' manifest, for the author and for an adviser or co-author.
#' `"supplement"` holds `report/` and `figures/` only, with an English
#' README and a manifest, for a journal's supplementary material or OSF.
#' The project folder is only read; nothing is written into it. Hidden
#' files and folders (such as `.git`) are left out.
#'
#' @param path Project folder.
#' @param zipfile Path of the zip file to write.
#' @param kind `"review"` or `"supplement"`.
#' @param today Date stamped on the package.
#' @return `zipfile`, invisibly.
#' @export
export_project <- function(path, zipfile, kind = c("review", "supplement"),
                           today = Sys.Date()) {
  kind <- match.arg(kind)
  path <- norm_path(path)
  files <- export_files(path, kind)
  top <- paste0(basename(path), "-", kind, "-", format(today, "%Y%m%d"))
  stage <- tempfile("th-export-")
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  root <- file.path(stage, top)
  dir.create(root, recursive = TRUE)
  for (f in files) {
    dir.create(dirname(file.path(root, f)), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(path, f), file.path(root, f), copy.date = TRUE)
  }
  if (kind == "review") {
    writeLines(enc2utf8(check_sheet(path, today)), file.path(root, "CHECKLIST.md"), useBytes = TRUE)
    writeLines(enc2utf8(fill_template("README-review.md", list(
      project = basename(path), date = format(today), version = report_version_line(path)))),
      file.path(root, "README.md"), useBytes = TRUE)
  } else {
    writeLines(enc2utf8(fill_template("README-supplement.md", list(
      project = basename(path), date = format(today),
      version = report_version_line(path), reproduce = reproduce_line(path)))),
      file.path(root, "README.md"), useBytes = TRUE)
  }
  # the manifest lists every file in the package but itself
  packed <- list.files(root, recursive = TRUE)
  md5 <- unname(tools::md5sum(file.path(root, packed)))
  man <- c("path\tbytes\tmd5",
           paste(packed, file.size(file.path(root, packed)), md5, sep = "\t"))
  writeLines(enc2utf8(man), file.path(root, "MANIFEST.tsv"), useBytes = TRUE)
  if (file.exists(zipfile)) unlink(zipfile)
  zip::zip(zipfile, top, root = stage, mode = "mirror")
  invisible(zipfile)
}

#' Files that go into a package
#'
#' @inheritParams export_project
#' @return Paths relative to `path`.
#' @export
export_files <- function(path, kind = c("review", "supplement")) {
  kind <- match.arg(kind)
  # all.files = FALSE leaves out hidden files and does not enter hidden folders
  f <- list.files(path, recursive = TRUE, all.files = FALSE)
  f <- f[!grepl("(^|/)(\\.Rhistory|Thumbs\\.db|desktop\\.ini|~\\$[^/]*)$", f)]
  if (kind == "supplement") f <- f[grepl("^(report|figures)/", f)]
  sort(f)
}

#' Warnings to show before packing
#'
#' @inheritParams export_project
#' @return A character vector, possibly empty.
#' @keywords internal
export_warnings <- function(path, kind = c("review", "supplement")) {
  kind <- match.arg(kind)
  files <- export_files(path, kind)
  out <- character()
  data <- files[grepl("^report/(data|raw)/", files)]
  if (length(data))
    out <- c(out, sprintf("report/ \u88e1\u6709 %d \u500b\u8cc7\u6599\u6a94\uff08%s\uff09\u3002\u5982\u679c\u662f\u4e0d\u80fd\u516c\u958b\u7684\u771f\u5be6\u8cc7\u6599\uff0c\u5148\u62ff\u6389\u518d\u6253\u5305\u3002",
                          length(data), paste(utils::head(unique(dirname(data)), 3), collapse = ", ")))
  if (!report_frozen(path))
    out <- c(out, "report/VERSION \u6c92\u6709\u5beb frozen\uff1a\u5831\u544a\u9084\u6c92\u51cd\u7d50\uff0c\u6578\u5b57\u4e4b\u5f8c\u53ef\u80fd\u6703\u8b8a\u3002")
  size <- sum(file.size(file.path(path, files)), na.rm = TRUE)
  if (size > 100 * 1024^2)
    out <- c(out, sprintf("\u6a94\u6848\u5408\u8a08 %.0f MB\uff0c\u6253\u5305\u6703\u6bd4\u8f03\u4e45\u3002", size / 1024^2))
  if (kind == "supplement" && !length(files))
    out <- c(out, "\u6c92\u6709 report/ \u6216 figures/\uff0c\u6c92\u6709\u6771\u897f\u53ef\u4ee5\u6253\u5305\u3002")
  out
}

# ---- check sheet -------------------------------------------------------

#' Check sheet for the author
#'
#' A Markdown sheet, in Traditional Chinese, of what a person should check
#' before trusting a draft. Parts of it are filled in from the files: every
#' number in the manuscript and where it was found in `report/` (or
#' `plan.md`), every citation with the sentence that uses it and its
#' reference entry, the order of thresholds, freezes and first results in
#' `log.md`, the md5 sums recorded in `report/VERSION`, sentences with
#' strong verbs, and the manuscript's headings.
#'
#' @param path Project folder.
#' @param today Date written on the sheet.
#' @return One string of Markdown.
#' @export
check_sheet <- function(path, today = Sys.Date()) {
  path <- norm_path(path)
  ms <- manuscript_text(path)
  fill_template("checklist.md", list(
    project = basename(path),
    date = format(today),
    version = report_version_line(path),
    manuscript = if (length(ms$files)) paste0("`", ms$files, "`", collapse = "\u3001") else "\uff08paper/ \u88e1\u6c92\u6709\u7a3f\u5b50\u6a94\uff09",
    numbers = numbers_section(path, ms),
    md5 = md5_section(path),
    reproduce = reproduce_line(path),
    checks = if (file.exists(file.path(report_root(path), "CHECKS.md")))
      paste0("`", sub(".*/(report/.*)$", "\\1", file.path(report_root(path), "CHECKS.md")), "`") else "\uff08\u6c92\u6709 report/CHECKS.md\uff09",
    citations = citations_section(path, ms),
    timeline = timeline_section(path),
    verbs = verbs_section(ms),
    sections = sections_section(ms)
  ))
}

fill_template <- function(name, values) {
  f <- system.file("export", name, package = "treehouse")
  txt <- paste(read_lines_utf8(f), collapse = "\n")
  for (k in names(values))
    txt <- gsub(paste0("{{", k, "}}"), values[[k]], txt, fixed = TRUE)
  txt
}

report_version_line <- function(path) {
  f <- file.path(report_root(path), "VERSION")
  if (!file.exists(f)) return("\uff08\u6c92\u6709 report/VERSION\uff09")
  l <- read_lines_utf8(f)
  l <- l[nzchar(trimws(l))]
  if (length(l)) trimws(l[1]) else ""
}

# Frozen when VERSION says so, or when the last FREEZE or REOPEN line about
# the report in log.md is a FREEZE (mentor records the freeze in the log).
report_frozen <- function(path) {
  v <- report_version_line(path)
  if (grepl("frozen", v, ignore.case = TRUE) && !grepl("not frozen", v, ignore.case = TRUE))
    return(TRUE)
  f <- file.path(path, "log.md")
  if (!file.exists(f)) return(FALSE)
  l <- grep("\\|\\s*(FREEZE|REOPEN)\\s*\\|\\s*report\\b", read_lines_utf8(f), value = TRUE)
  length(l) > 0 && grepl("\\|\\s*FREEZE\\s*\\|", l[length(l)])
}

reproduce_line <- function(path) {
  f <- file.path(report_root(path), "VERSION")
  l <- if (file.exists(f)) read_lines_utf8(f) else character()
  r <- grep("^\\s*(Reproduce|R)\\s*:", l, value = TRUE)
  if (length(r)) return(paste(trimws(r), collapse = "; "))
  s <- report_files(path, "\\.R$")
  if (length(s)) paste("R scripts in report/:", paste(s, collapse = ", "))
  else "No run instructions found in report/VERSION."
}

# The manuscript: paper/*.qmd, *.Rmd and *.md, minus the reports and dots
# that mentor writes next to it. Comments, code chunks and shortcodes are
# dropped; the YAML abstract is kept.
manuscript_text <- function(path) {
  d <- file.path(path, "paper")
  f <- if (dir.exists(d)) list.files(d, pattern = "\\.(qmd|Rmd|md)$", recursive = TRUE) else character()
  f <- f[!grepl("(^|/)(adversarial-report|coldread-report|gates-report|dots|README)\\.md$", f)]
  f <- f[!grepl("(^|/)_extensions/", f)]
  # the text of a Word file sent back and the translations (main.en.qmd,
  # intro.zh-TW.qmd) repeat the manuscript; the checks count it once
  f <- f[!grepl("(^|/)returned/", f) & !grepl("\\.[a-z]{2}(-[A-Za-z]{2,4})?\\.qmd$", f)]
  # read in the order main.qmd includes them
  main <- f[basename(f) %in% c("main.qmd", "index.qmd")][1]
  if (!is.na(main)) {
    inc <- regmatches(read_lines_utf8(file.path(d, main)),
                      regexpr("(?<=include )\\S+(?=\\s*>\\}\\})", read_lines_utf8(file.path(d, main)), perl = TRUE))
    inc <- file.path(dirname(main), inc)
    inc <- sub("^\\./", "", inc)
    f <- unique(c(main, intersect(inc, f), f))
  }
  sents <- list(); heads <- list()
  for (x in f) {
    txt <- paste(read_lines_utf8(file.path(d, x)), collapse = "\n")
    abs <- ""
    if (grepl("^\\s*---\\s*\n", txt)) {
      m <- regexpr("(?s)^\\s*---\\s*\n(.*?)\n---\\s*(\n|$)", txt, perl = TRUE)
      if (m > 0) {
        y <- tryCatch(yaml::yaml.load(sub("(?s)^\\s*---\\s*\n(.*?)\n---.*$", "\\1",
                                          regmatches(txt, m), perl = TRUE)),
                      error = function(e) NULL)
        if (is.character(y$abstract)) abs <- paste(y$abstract, collapse = " ")
        txt <- substring(txt, m + attr(m, "match.length"))
      }
    }
    txt <- gsub("<!--.*?-->", " ", txt, perl = TRUE)
    txt <- gsub("(?s)\n(```|~~~).*?\n\\1", "\n", paste0("\n", txt), perl = TRUE)
    txt <- gsub("\\{\\{<.*?>\\}\\}", " ", txt, perl = TRUE)
    # image and link targets and attribute blocks: ](file){#fig-x width=3in}
    txt <- gsub("\\]\\([^)]*\\)", "]", txt, perl = TRUE)
    txt <- gsub("\\{[#.][^}]*\\}", " ", txt, perl = TRUE)
    txt <- gsub("!\\[", "", txt, fixed = TRUE)
    lines <- strsplit(txt, "\n", fixed = TRUE)[[1]]
    h <- grepl("^#{1,3}\\s+\\S", lines)
    heads[[x]] <- sub("\\s*\\{.*\\}\\s*$", "", trimws(lines[h]))
    body <- paste(c(abs, lines[!h & !grepl("^\\s*(:::|\\|)", lines)]), collapse = "\n")
    paras <- unlist(strsplit(body, "\n\\s*\n"))
    paras <- trimws(gsub("\\s+", " ", paras))
    s <- unlist(lapply(paras, split_sentences))
    s <- s[nzchar(s)]
    if (length(s)) sents[[x]] <- data.frame(file = file.path("paper", x), sentence = s,
                                            stringsAsFactors = FALSE)
  }
  list(files = file.path("paper", f),
       sentences = if (length(sents)) do.call(rbind, sents) else
         data.frame(file = character(), sentence = character()),
       headings = heads)
}

split_sentences <- function(p) {
  if (!nzchar(p)) return(character())
  s <- strsplit(p, "(?<=[.!?])\\s+(?=[A-Z(\"@])|(?<=[\u3002\uff01\uff1f])", perl = TRUE)[[1]]
  trimws(s)
}

shorten <- function(x, n = 90) {
  ifelse(nchar(x) > n, paste0(substr(x, 1, n - 1), "\u2026"), x)
}

# The part of a sentence around a number, so the number shows in the cell
around <- function(sentence, text, n = 45) {
  vapply(seq_along(sentence), function(i) {
    s <- sentence[i]
    pos <- regexpr(text[i], s, fixed = TRUE)
    if (pos < 0 || nchar(s) <= 2 * n + nchar(text[i])) return(s)
    a <- max(1, pos - n); b <- min(nchar(s), pos + nchar(text[i]) + n)
    paste0(if (a > 1) "\u2026", substr(s, a, b), if (b < nchar(s)) "\u2026")
  }, "")
}

md_cell <- function(x) gsub("|", "\\|", gsub("\n", " ", x), fixed = TRUE)

# ---- numbers -----------------------------------------------------------

# Numbers worth tracing: decimals and percentages. Plain integers (sample
# sizes, years, counts) would match almost anything.
paper_numbers <- function(ms) {
  out <- list()
  for (i in seq_len(nrow(ms$sentences))) {
    s <- ms$sentences$sentence[i]
    # drop citation keys and cross references first
    s2 <- gsub("@[A-Za-z][[:alnum:]_:.-]*", " ", s)
    m <- gregexpr("(?<![[:alnum:]_.])-?(\\d+\\.\\d+|\\.\\d+|\\d+(?=\\s?%))(\\s?%)?", s2, perl = TRUE)
    hits <- regmatches(s2, m)[[1]]
    for (h in hits) out[[length(out) + 1]] <- data.frame(
      text = trimws(h), value = as.numeric(sub("\\s?%$", "", trimws(h))),
      digits = nchar(sub("^[^.]*\\.?", "", sub("\\s?%$", "", trimws(h)))),
      file = ms$sentences$file[i], sentence = s, stringsAsFactors = FALSE)
  }
  if (!length(out)) return(data.frame(text = character(), value = numeric(), digits = integer(),
                                      file = character(), sentence = character()))
  d <- do.call(rbind, out)
  d <- d[!duplicated(d[c("text", "sentence")]), , drop = FALSE]
  # interval levels (95% CI, 90% interval) are conventions, not results
  lvl <- mapply(function(t, s) grepl(paste0("(?i)", gsub("([.%])", "\\\\\\1", t),
                                           "\\s*(CI|HDI|confidence|credible|Monte Carlo interval|interval|prediction interval|\u4fe1\u8cf4|\u53ef\u4fe1)"), s, perl = TRUE),
                d$text, d$sentence)
  d[!(lvl & d$value %in% c(80, 90, 95, 99)), , drop = FALSE]
}

# Numeric values in report/ (csv cells; numbers in md and txt files) and in
# plan.md, with where each came from. Summary tables come before raw runs.
report_values <- function(path) {
  rd <- file.path(path, "report")
  f <- report_files(path)
  raw <- grepl("raw|reps|estimates", f, ignore.case = TRUE)
  f <- c(f[!raw], f[raw])
  out <- list()
  for (x in f[grepl("\\.csv$", f)]) {
    p <- file.path(rd, x)
    if (file.size(p) > 20 * 1024^2) next
    t <- tryCatch(utils::read.csv(p, check.names = FALSE, stringsAsFactors = FALSE),
                  error = function(e) NULL)
    if (is.null(t)) next
    for (j in seq_along(t)) {
      v <- suppressWarnings(as.numeric(t[[j]]))
      ok <- which(!is.na(v))
      if (length(ok)) out[[length(out) + 1]] <- data.frame(
        value = v[ok], where = sprintf("report/%s\uff08%s\uff0c\u7b2c %d \u5217\uff09", x, names(t)[j], ok),
        stringsAsFactors = FALSE)
    }
  }
  txt <- c(file.path("report", f[grepl("\\.(md|txt)$|^VERSION$", f)]),
           if (file.exists(file.path(path, "plan.md"))) "plan.md")
  for (x in txt) {
    l <- read_lines_utf8(file.path(path, x))
    for (k in seq_along(l)) {
      h <- regmatches(l[k], gregexpr("(?<![[:alnum:]_.])-?(\\d+\\.\\d+|\\.\\d+|\\d+)", l[k], perl = TRUE))[[1]]
      if (length(h)) out[[length(out) + 1]] <- data.frame(
        value = as.numeric(h), where = sprintf("%s\uff08\u7b2c %d \u884c\uff09", x, k),
        stringsAsFactors = FALSE)
    }
  }
  if (!length(out)) return(data.frame(value = numeric(), where = character()))
  do.call(rbind, out)
}

# Where a paper number is found: the value rounded to the paper's digits,
# or the value times 100 (a proportion written as a percent or as points).
find_number <- function(x, digits, vals) {
  if (!nrow(vals) || is.na(x)) return(NA_character_)
  # an exact value beats a rounded one; then the order of the sources
  ex <- function(v) abs(v - x) < 1e-9
  eq <- function(v) abs(round(v, digits) - x) < 1e-9
  a <- abs(vals$value)
  hit <- which(ex(vals$value) | ex(a) | ex(100 * vals$value) | ex(100 * a))
  if (!length(hit)) hit <- which(eq(vals$value) | eq(a) | eq(100 * vals$value) | eq(100 * a))
  if (!length(hit)) return(NA_character_)
  vals$where[hit[1]]
}

numbers_section <- function(path, ms) {
  nums <- paper_numbers(ms)
  if (!nrow(nums)) return("\u7a3f\u5b50\u88e1\u6c92\u6709\u5c0f\u6578\u6216\u767e\u5206\u6bd4\u3002")
  vals <- report_values(path)
  nums$where <- vapply(seq_len(nrow(nums)), function(i)
    find_number(nums$value[i], nums$digits[i], vals), "")
  miss <- is.na(nums$where)
  nums <- nums[order(!miss), , drop = FALSE]
  head <- sprintf("\u5171 %d \u500b\u6578\u5b57\uff1a%d \u500b\u5728 report/ \u6216 plan.md \u627e\u5f97\u5230\uff0c%d \u500b\u627e\u4e0d\u5230\u3002",
                  nrow(nums), sum(!miss), sum(miss))
  rows <- sprintf("| %s | %s | %s | %s |",
                  ifelse(is.na(nums$where), "\u26a0\ufe0f", "\u2610"),
                  md_cell(nums$text),
                  ifelse(is.na(nums$where), "**\u627e\u4e0d\u5230**", md_cell(nums$where)),
                  md_cell(paste0(around(nums$sentence, nums$text), "\uff08", nums$file, "\uff09")))
  paste(c(head, "",
          "| | \u6578\u5b57 | \u5728\u54ea\u88e1\u627e\u5230 | \u53e5\u5b50 |",
          "|---|---|---|---|", rows), collapse = "\n")
}

md5_section <- function(path) {
  f <- file.path(report_root(path), "VERSION")
  l <- if (file.exists(f)) read_lines_utf8(f) else character()
  m <- regmatches(l, regexec("^\\s*md5\\s+(\\S+)\\s+([0-9a-fA-F]{32})\\s*$", l))
  m <- m[lengths(m) == 3]
  if (!length(m)) return("report/VERSION \u6c92\u6709\u8a18 md5\uff0c\u7121\u6cd5\u78ba\u8a8d\u51cd\u7d50\u5f8c\u6a94\u6848\u6c92\u88ab\u6539\u904e\u3002")
  rows <- vapply(m, function(x) {
    p <- file.path(report_root(path), x[2])
    now <- if (file.exists(p)) unname(tools::md5sum(p)) else NA
    ok <- !is.na(now) && tolower(now) == tolower(x[3])
    sprintf("- %s `report/%s` %s", if (ok) "\u2705" else "\u274c", x[2],
            if (ok) "\u548c\u51cd\u7d50\u6642\u4e00\u6a23" else if (is.na(now)) "\u6a94\u6848\u4e0d\u898b\u4e86" else "**\u51cd\u7d50\u5f8c\u88ab\u6539\u904e**")
  }, "")
  paste(rows, collapse = "\n")
}

# ---- citations ---------------------------------------------------------

read_bib <- function(path) {
  b <- list.files(file.path(path, "paper"), pattern = "\\.bib$", recursive = TRUE, full.names = TRUE)
  out <- list()
  for (f in b) {
    txt <- paste(read_lines_utf8(f), collapse = "\n")
    ent <- strsplit(txt, "\n\\s*(?=@)", perl = TRUE)[[1]]
    for (e in ent) {
      key <- regmatches(e, regexec("^\\s*@\\w+\\s*\\{\\s*([^,\\s]+)\\s*,", e, perl = TRUE))[[1]]
      if (length(key) < 2) next
      field <- function(n) {
        m <- regmatches(e, regexec(paste0("(?i)\\b", n, "\\s*=\\s*[{\"](.*?)[}\"]\\s*(,|\\n|$)"), e, perl = TRUE))[[1]]
        if (length(m) >= 2) gsub("[{}]", "", m[2]) else ""
      }
      out[[key[2]]] <- list(author = field("author"), year = field("year"), title = field("title"),
                            pages = field("pages"))
    }
  }
  out
}

citations_section <- function(path, ms) {
  s <- ms$sentences
  keys <- regmatches(s$sentence, gregexpr("(?<![[:alnum:]_.])@([A-Za-z][[:alnum:]_:.-]*[[:alnum:]_])", s$sentence, perl = TRUE))
  keys <- lapply(keys, function(k) {
    k <- sub("^@", "", k)
    k[!grepl("^(tbl|fig|sec|eq|lst|thm|lem|cor)-", k)]
  })
  all <- unique(unlist(keys))
  bib <- read_bib(path)
  if (!length(all)) return(paste0("\u7a3f\u5b50\u88e1\u6c92\u6709 `@\u5f15\u7528\u9375`\u3002",
                                  if (length(bib)) sprintf("\uff08.bib \u88e1\u6709 %d \u7b46\uff0c\u90fd\u6c92\u88ab\u5f15\u7528\u3002\uff09", length(bib)) else ""))
  blocks <- vapply(all, function(k) {
    b <- bib[[k]]
    who <- if (is.null(b)) "**\u4e0d\u5728 .bib \u88e1**" else
      sprintf("%s (%s). %s%s", strsplit(b$author, " and ", fixed = TRUE)[[1]][1],
              b$year, b$title, if (nzchar(b$pages)) paste0(", pp. ", b$pages) else "")
    used <- which(vapply(keys, function(x) k %in% x, TRUE))
    paste0("- ", if (is.null(b)) "\u26a0\ufe0f" else "\u2610", " `", k, "` ", who, "\n",
           paste0("  - \u300c", shorten(s$sentence[used], 160), "\u300d\uff08", s$file[used], "\uff09", collapse = "\n"))
  }, "")
  unused <- setdiff(names(bib), all)
  paste(c(blocks, if (length(unused))
    paste0("\n.bib \u88e1\u6709\u4f46\u7a3f\u5b50\u6c92\u5f15\u7528\uff1a", paste0("`", unused, "`", collapse = "\u3001"))),
    collapse = "\n")
}

# ---- log timeline ------------------------------------------------------

timeline_section <- function(path) {
  lg <- read_log(file.path(path, "log.md"))
  lg <- lg[!lg$withdrawn, , drop = FALSE]
  if (!nrow(lg)) return("\u6c92\u6709 log.md\uff0c\u6216\u88e1\u9762\u6c92\u6709\u7d00\u9304\u3002")
  txt <- paste(lg$part, lg$what)
  thr <- grepl("threshold|kill if|inconclusive if|\u9580\u6abb", txt, ignore.case = TRUE) &
    lg$type %in% c("DECISION", "CHANGE")
  frz <- lg$type == "FREEZE"
  res <- lg$type == "NOTE" & grepl("^(report|leaf)", lg$part, ignore.case = TRUE) &
    grepl("\\b(ran|read|pass|passed|kill|inconclusive|fail)", lg$what, ignore.case = TRUE)
  rr <- lg$type %in% c("REREAD", "REOPEN")
  first_res <- if (any(res)) min(lg$date[res]) else NA
  tree_frz <- frz & grepl("tree|plan", lg$part, ignore.case = TRUE)
  first_frz <- if (any(tree_frz)) min(lg$date[tree_frz]) else NA
  verdict <- if (is.na(first_res)) "\u9084\u6c92\u6709\u7d50\u679c\u7d00\u9304\uff0c\u7121\u6cd5\u6bd4\u5c0d\u3002" else
    if (is.na(first_frz)) "\u26a0\ufe0f \u6c92\u627e\u5230\u5047\u8a2d\u6a39\u51cd\u7d50\uff08FREEZE plan\uff09\u7684\u7d00\u9304\u3002" else
    if (first_frz <= first_res) sprintf("\u2705 \u5047\u8a2d\u6a39 %s \u51cd\u7d50\uff0c\u7b2c\u4e00\u500b\u7d50\u679c %s \u624d\u51fa\u4f86\u3002", first_frz, first_res) else
    sprintf("\u26a0\ufe0f \u7b2c\u4e00\u500b\u7d50\u679c\uff08%s\uff09\u6bd4\u5047\u8a2d\u6a39\u51cd\u7d50\uff08%s\uff09\u65e9\u3002", first_res, first_frz)
  late <- thr & !is.na(first_res) & lg$date > first_res
  pick <- thr | frz | rr | (res & lg$date == first_res)
  d <- lg[pick, , drop = FALSE]
  mark <- ifelse(rr[pick], "\u26a0\ufe0f \u7d50\u679c\u5f8c\u6539\u89e3\u8b80\uff0c\u6587\u4e2d\u8981\u8aaa\u660e",
          ifelse(late[pick], "\u26a0\ufe0f \u7d50\u679c\u5f8c\u6539\u9580\u6abb",
          ifelse(res[pick], "\u7b2c\u4e00\u500b\u7d50\u679c",
          ifelse(frz[pick], "\u51cd\u7d50", "\u9580\u6abb"))))
  rows <- sprintf("| %s | %s | %s | %s |", d$date, d$type, mark,
                  md_cell(shorten(paste0(d$part, "\uff1a", d$what), 120)))
  paste(c(verdict, "", "| \u65e5\u671f | \u985e\u578b | \u610f\u601d | \u5167\u5bb9 |", "|---|---|---|---|", rows),
        collapse = "\n")
}

# ---- verbs and sections ------------------------------------------------

strong_words <- c("prove[sd]?", "proven", "demonstrate[sd]?", "confirm(s|ed)?", "establish(es|ed)?",
                  "always", "never", "clearly", "definitely", "guarantee[sd]?", "robust(ly)?",
                  "\u8b49\u660e", "\u8b49\u5be6", "\u4e00\u5b9a", "\u7e3d\u662f", "\u5fc5\u7136", "\u78ba\u5b9a", "\u5b8c\u5168")

verbs_section <- function(ms) {
  s <- ms$sentences
  if (!nrow(s)) return("\uff08\u6c92\u6709\u7a3f\u5b50\uff09")
  re <- paste0("(?i)(\\b(", paste(strong_words[1:12], collapse = "|"), ")\\b|",
               paste(strong_words[-(1:12)], collapse = "|"), ")")
  hit <- grepl(re, s$sentence, perl = TRUE)
  if (!any(hit)) return("\u6c92\u6709\u627e\u5230\u5f37\u52d5\u8a5e\u3002\u9084\u662f\u8981\u770b\u300c\u986f\u793a\u3001\u5efa\u8b70\u300d\u9019\u985e\u5b57\u914d\u4e0d\u914d\u5f97\u4e0a\u8b49\u64da\u3002")
  w <- vapply(s$sentence[hit], function(x) regmatches(x, regexpr(re, x, perl = TRUE)), "")
  paste(sprintf("- \u2610 **%s**\uff1a\u300c%s\u300d\uff08%s\uff09", w, shorten(s$sentence[hit], 160), s$file[hit]),
        collapse = "\n")
}

sections_section <- function(ms) {
  h <- unlist(ms$headings)
  h <- h[!grepl("^#+\\s*(References|\u53c3\u8003\u6587\u737b)\\s*$", h, ignore.case = TRUE)]
  if (!length(h)) return("\uff08\u7a3f\u5b50\u6c92\u6709\u6a19\u984c\uff09")
  paste0("- \u2610 ", sub("^#+\\s*", "", h), collapse = "\n")
}
