# Files kept where treehouse does not look.
#
# mentor's references/files.md fixes where each project file goes. A project
# from an older mentor version, or a session that did not follow it, keeps
# some files elsewhere (a report under 02_inputs/report/, gate reports in a
# drafts folder, dated plan copies), and treehouse shows nothing of them.
# layout_check() finds those places, and also what makes a project hard to
# read: backup copies, and plan.md or tests.md grown long with replaced
# text. The project page lists them with a button that asks Claude to tidy
# (files.md: Current and history): move into place or into archive/,
# never delete.

# What treehouse reads, as mentor's references/files.md names it. The tests
# check this list against that file when it is at hand.
layout_paths <- c("plan.md", "log.md", "tests.md", "reviewer-notes.md", "author-notes.md", "placement.yaml", "status.yaml",
  "framings.md", "report/", "VERSION", "derived.md", "CHECKS.md", "figdata/", "objects/",
  "old/", "figures/", "paper/", "main.qmd", "figures-tables.qmd", "dots.md",
  "adversarial-report.md", "coldread-report.md", "gates-report.md", "returned/",
  "source/", "reviews/", "revision-map.md", "response.md")
layout_plan_keys <- c("Working title", "Target journal", "Writing language", "Rigor",
  "Status", "Answer", "Phase", "Decision point", "Plan version", "Frozen")
layout_gate_rows <- c("1 Framing", "Decision", "2 Report", "3 Pyramid", "4 Draft", "5 Release")

# folders that are never looked into
layout_skip <- "^(\\.git|\\.treehouse|\\.Rproj\\.user|renv|node_modules|packrat|literature|notes)(/|$)"
# where images may live
layout_img_ok <- "^(figures|report|paper|source|reviews|literature|notes)/"

#' Files kept where mentor's layout does not put them
#'
#' @param path The project folder.
#' @param max_files Stop looking after this many files.
#' @return A data frame, one row per place: kind, where, n (files), files
#'   (a few of them), should (where they belong). No rows when all is in
#'   place.
#' @keywords internal
layout_check <- function(path, max_files = 20000L) {
  empty <- data.frame(kind = character(), where = character(), n = integer(),
                      files = character(), should = character(), stringsAsFactors = FALSE)
  if (!dir.exists(path)) return(empty)
  # tidied-away files, old report versions and raw output are not walked
  path <- norm_path(path)
  f <- rel_path(walk_project(path, skip = c(skip_dirs, "archive", ".treehouse", "notes",
                                            "literature", "packrat")), path)
  if (length(f) > max_files) f <- f[seq_len(max_files)]
  f <- f[!grepl(layout_skip, f, ignore.case = TRUE)]
  rows <- list()
  add <- function(kind, hit, group, should) {
    if (!any(hit)) return()
    g <- group(f[hit])
    for (w in unique(g)) {
      fs <- f[hit][g == w]
      rows[[length(rows) + 1]] <<- data.frame(kind = kind, where = w, n = length(fs),
        files = paste(utils::head(basename(fs), 3), collapse = ", "), should = should,
        stringsAsFactors = FALSE)
    }
  }
  # a report folder that is not the top report/
  rep <- grepl("^.+/report/", f) & !grepl("^report/", f)
  add("report", rep, function(x) sub("^(.*?/report)/.*$", "\\1/", x),
      "report/\uff08\u76ee\u524d\u7684\u7248\u672c\u653e\u6700\u4e0a\u5c64\uff0c\u820a\u7248\u653e report/old/\uff09")
  # gate reports kept as their own files
  gate <- grepl("^(GATES?|Gate)[^/]*\\.md$", basename(f)) & !grepl("^paper/gates-report\\.md$", f)
  add("gates", gate, function(x) paste0(ifelse(dirname(x) == ".", "", paste0(dirname(x), "/")), "GATE*.md"),
      "\u95dc\u5361\u7d50\u679c\u5beb\u5728 plan.md \u7684\u95dc\u5361\u8868\u548c log.md \u7684 TEST \u884c\uff1b\u7b2c 2\u30013 \u671f\u53e6\u5b58 paper/gates-report.md")
  # drafts outside paper/
  dr <- grepl("(^|/)[0-9]*_?drafts?/", f, ignore.case = TRUE) & grepl("\\.(md|qmd)$", f) & !grepl("^paper/", f) & !gate
  add("drafts", dr, function(x) sub("^(.*?drafts?)/.*$", "\\1/", x, ignore.case = TRUE),
      "paper/\uff08main.qmd \u548c\u5b83 include \u7684\u6a94\uff09")
  # a manuscript brought in from elsewhere
  ms <- grepl("(^|/)[0-9]*_?manuscripts?/", f, ignore.case = TRUE) & !grepl("^(source|paper)/", f)
  add("source", ms, function(x) sub("^(.*?manuscripts?)/.*$", "\\1/", x, ignore.case = TRUE), "source/")
  # dated copies of plan.md
  pc <- grepl("^plan\\.md\\..+$|^plan[-_][^/]+\\.md$", f) & !grepl("^plan-archive\\.md$", f)
  add("copies", pc, function(x) "plan.md \u7684\u526f\u672c", copies_should)
  # other backup copies: .bak files, backup folders, per-round change
  # notes, dated copies of a file (CHECKS_v20261204b.md)
  # (a dated name counts only when the undated file sits beside it)
  undated <- file.path(dirname(f), sub("_v?20[0-9]{6}[a-z]?(?=(\\.[A-Za-z]+)?$)", "", basename(f), perl = TRUE))
  undated <- sub("^\\./", "", undated)
  bk <- !pc & !rep & !dr & !ms & !gate & !grepl("^(report/old|archive)/", f) & (
    grepl("\\.bak([_.-]|$)", basename(f)) |
    grepl("(^|/)_?backups?[^/]*/", f, ignore.case = TRUE) |
    grepl("^ROUND[0-9]+_CHANGES\\.md$", basename(f), ignore.case = TRUE) |
    (undated != f & undated %in% f & !dated_cited(path, f)))
  add("copies", bk, function(x) {
    b <- sub("^(.*?/?_?backups?[^/]*)/.*$", "\\1/", x, ignore.case = TRUE)
    ifelse(b != x, b, paste0(ifelse(dirname(x) == ".", "", paste0(dirname(x), "/")), "\u526f\u672c"))
  }, copies_should)
  # images outside figures/
  img <- grepl("\\.(png|jpe?g|svg|gif)$", f, ignore.case = TRUE) & !grepl(layout_img_ok, f) & !dr &
    !grepl("(^|/)[0-9]*_?drafts?/", f, ignore.case = TRUE)
  add("images", img, function(x) paste0(dirname(x), "/"), "figures/\uff08\u4ee5\u6a19\u7c64\u547d\u540d\uff0c\u4f8b\u5982 fig-bias.png\uff09")
  # report/ without a version line
  rd <- file.path(path, "report")
  if (dir.exists(rd) && length(list.files(rd)) && !file.exists(file.path(rd, "VERSION")) &&
      identical(norm_path(report_root(path)), norm_path(rd)))
    rows[[length(rows) + 1]] <- data.frame(kind = "version", where = "report/", n = 0L,
      files = "", should = "report/VERSION\uff08\u7b2c\u4e00\u884c\u5beb\u7248\u672c\uff0c\u4f8b\u5982 v1.2\uff09",
      stringsAsFactors = FALSE)
  # working files grown long with replaced text: many lines, or one field
  # (Gate notes, next) that keeps the old values after the new one
  for (w in c("plan.md", "tests.md", "status.yaml")) {
    fw <- file.path(path, w)
    if (!file.exists(fw)) next
    l <- read_lines_utf8(fw)
    # a table row is current content however long the table grows: rows
    # are counted apart, by their cell bars, leading bar or not
    row <- lengths(regmatches(l, gregexpr("|", l, fixed = TRUE))) >= 3L
    prose <- sum(nzchar(trimws(l)) & !row)
    big <- which(nchar(l) > tidy_chars & !row)
    what <- c(if (prose > tidy_lines && w != "status.yaml") sprintf("%d \u884c\uff08\u4e0d\u7b97\u8868\u683c\uff09", prose),
              if (length(big)) sprintf("\u7b2c %s \u884c\u8d85\u904e %d \u5b57",
                                       paste(utils::head(big, 3), collapse = "\u3001"), tidy_chars))
    if (length(what))
      rows[[length(rows) + 1]] <- data.frame(kind = "long", where = w, n = 0L,
        files = paste(what, collapse = "\uff1b"),
        should = if (w == "status.yaml") "next \u53ea\u7559\u73fe\u5728\u7684\u4e00\u4ef6\u4e8b\uff0c\u820a\u7684\u642c\u5230 plan-archive.md"
                 else paste0("\u53ea\u7559\u73fe\u6cc1\uff0c\u88ab\u53d6\u4ee3\u7684\u642c\u5230 ", sub("\\.md$", "-archive.md", w)),
        stringsAsFactors = FALSE)
  }
  if (!length(rows)) return(empty)
  do.call(rbind, rows)
}

# a dated file the manuscript names (a script listed in the appendix) is
# the version the paper rests on, not a copy
dated_cited <- function(path, f) {
  if (!length(f)) return(logical())
  txt <- paste(unlist(lapply(paper_qmds(path), read_lines_utf8)), collapse = "\n")
  vapply(basename(f), function(b) grepl(b, txt, fixed = TRUE), TRUE, USE.NAMES = FALSE)
}

tidy_lines <- 300L
tidy_chars <- 1000L
copies_should <- paste0("archive/<\u65e5\u671f>/\uff08\u4e0d\u7559\u526f\u672c\uff1atreehouse ",
  "\u6bcf\u4e00\u8f2a\u524d\u90fd\u5b58\u4e86\u539f\u6a23\uff0c\u53ef\u4ee5\u5f9e\u5c0d\u8a71\u88e1\u9084\u539f\uff09")

# the request that asks Claude to put the files in place
layout_prompt <- function(lc) {
  lines <- sprintf("- %s\uff08%s\uff09\u2192 %s", lc$where,
                   ifelse(lc$n > 0, paste0(lc$n, " \u500b\u6a94\uff0c\u4f8b\u5982 ", lc$files),
                                         ifelse(nzchar(lc$files), lc$files, "\u7f3a")), lc$should)
  paste0("\u7167 mentor \u7684 references/files.md\uff08Current and history \u7684 Tidy\uff0c\u548c Moving an old project\uff09\u6574\u7406\u9019\u500b\u5c08\u6848\u3002",
         "\u5148\u5217\u4e00\u5f35\u5c0d\u7167\u8868\u7d66\u6211\u78ba\u8a8d\uff08\u5f9e\u54ea\u3001\u642c\u5230\u54ea\u3001\u70ba\u4ec0\u9ebc\uff09\uff1b\u6211\u78ba\u8a8d\u5f8c\u624d\u642c\uff0c\u4ec0\u9ebc\u90fd\u4e0d\u522a\u3002",
         "plan.md \u548c tests.md \u53ea\u7559\u73fe\u6cc1\uff0c\u88ab\u53d6\u4ee3\u7684\u642c\u5230 plan-archive.md \u6216 tests-archive.md\uff1b",
         "Gate notes \u548c status.yaml \u7684 next \u53ea\u7559\u73fe\u5728\u7684\u503c\uff0c\u820a\u7684\u642c\u5230 plan-archive.md\uff1b",
         "\u526f\u672c\u3001\u5099\u4efd\u8cc7\u6599\u593e\u548c\u820a\u7d50\u69cb\u7684\u8cc7\u6599\u593e\u642c\u5230 archive/<\u4eca\u5929\u65e5\u671f>/\uff0c\u4fdd\u7559\u539f\u672c\u7684\u8def\u5f91\u3002",
         "\u5728 log.md \u8a18\u4e00\u884c CHANGE\uff08part \u662f files\uff09\u3002treehouse \u627e\u5230\u7684\uff1a\n",
         paste(lines, collapse = "\n"))
}

# the notice on the project page
layout_ui <- function(lc, busy = FALSE) {
  if (is.null(lc) || !nrow(lc)) return(NULL)
  kitDesign::kit_callout(
    htmltools::strong(sprintf("\u9019\u500b\u5c08\u6848\u8a72\u6574\u7406\u4e86\uff08%d \u8655\uff09", nrow(lc))),
    htmltools::p(class = "kit-hint",
      "\u653e\u932f\u4f4d\u7f6e\u7684\u6a94 treehouse \u770b\u4e0d\u5230\uff1b\u526f\u672c\u548c\u592a\u9577\u7684 plan.md\u3001tests.md \u6703\u8b93 Claude \u548c\u4f60\u90fd\u6293\u4e0d\u5230\u91cd\u9ede\u3002"),
    htmltools::tags$ul(lapply(seq_len(nrow(lc)), function(i) htmltools::tags$li(
      htmltools::code(lc$where[i]),
      if (lc$n[i] > 0) sprintf("\uff08%d \u500b\uff0c\u4f8b\u5982 %s\uff09", lc$n[i], lc$files[i])
      else if (nzchar(lc$files[i])) paste0("\uff08", lc$files[i], "\uff09"),
      " \u2192 ", lc$should[i]))),
    if (!busy) htmltools::tags$button(type = "button", class = "btn btn-sm btn-warning th-step-btn",
      `data-prompt` = layout_prompt(lc), `data-step` = "",
      "\u8acb Claude \u6574\u7406"),
    htmltools::p(class = "kit-hint",
      "Claude \u6703\u5148\u5217\u5c0d\u7167\u8868\u554f\u4f60\uff0c\u4f60\u540c\u610f\u624d\u642c\uff1b\u642c\u5230 archive/\uff0c\u4ec0\u9ebc\u90fd\u4e0d\u522a\u3002"))
}

# the request that asks Claude to write the symbols as LaTeX
bare_math_prompt <- function(bm) {
  files <- unique(bm$file)
  ex <- utils::head(unique(unlist(strsplit(bm$hits, " "))), 8)
  paste0("\u7a3f\u5b50\u88e1\u6709 ", nrow(bm), " \u884c\u7684\u884c\u5167\u7b26\u865f\u5beb\u6210\u7d14\u6587\u5b57\u6216 Unicode\uff08\u4f8b\u5982 ",
         paste(ex, collapse = "\u3001"), "\uff09\uff0c\u5728 paper/ ",
         paste(files, collapse = "\u3001"), "\u3002\u628a\u5b83\u5011\u6539\u6210 LaTeX \u884c\u5167\u516c\u5f0f\uff1a",
         "c_ik \u2192 $c_{ik}$\u3001\u03bb_i \u2192 $\\lambda_i$\u3001s_{l\u22121} \u2192 $s_{l-1}$\u3002",
         "\u53ea\u6539\u7b26\u865f\uff0c\u4e0d\u6539\u6587\u5b57\uff1b\u4e00\u500b\u516c\u5f0f\u7684\u5404\u90e8\u5206\u5beb\u5728\u540c\u4e00\u500b $...$ \u88e1\u3002",
         "\u6bcf\u500b\u6a94\u6539\u5b8c\u5728 log.md \u8a18\u4e00\u884c CHANGE\uff08part \u662f paper.math\uff09\u3002")
}

# the notice on the draft tab
bare_math_ui <- function(bm, busy = FALSE) {
  if (is.null(bm) || !nrow(bm)) return(NULL)
  ex <- utils::head(bm, 4)
  kitDesign::kit_callout(
    htmltools::strong(sprintf("\u6709 %d \u884c\u7684\u884c\u5167\u7b26\u865f\u4e0d\u662f LaTeX", nrow(bm))),
    htmltools::p(class = "kit-hint",
      "\u7b26\u865f\u5beb\u6210\u7d14\u6587\u5b57\u6216 Unicode\uff08\u4f8b\u5982 c_ik\u3001\u03bb_i\uff09\uff0c\u9019\u88e1\u5148\u7167\u516c\u5f0f\u986f\u793a\uff0c\u4f46 Word \u548c PDF \u4e0d\u6703\uff1b\u8981\u5beb\u6210 ",
      htmltools::code("$c_{ik}$"), "\u3001", htmltools::code("$\\lambda_i$"), "\u3002"),
    htmltools::tags$ul(lapply(seq_len(nrow(ex)), function(i) htmltools::tags$li(
      htmltools::code(paste0(ex$file[i], ":", ex$line[i])), " ", ex$hits[i]))),
    if (nrow(bm) > 4) htmltools::p(class = "kit-hint", sprintf("\u2026\u9084\u6709 %d \u884c\u3002", nrow(bm) - 4)),
    if (!busy) htmltools::tags$button(type = "button", class = "btn btn-sm btn-warning th-step-btn",
      `data-prompt` = bare_math_prompt(bm), `data-step` = "",
      "\u8acb Claude \u6539\u6210 LaTeX"))
}
