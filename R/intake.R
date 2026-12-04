# Bringing outside files into a project: a manuscript written elsewhere,
# and the reviews of a submitted paper. treehouse only copies them in (and
# converts Word to text with quarto's pandoc); Claude does the rest, asked
# by the buttons that follow.

intake_types <- c("pdf", "docx", "md", "txt")

# A file name safe on every system, with a time stamp in front. Letters and
# digits of any language stay (a Chinese name is still readable) when this
# system can write them; spaces, brackets, punctuation and the signs a file
# system refuses become "-". Done on code points, so it does not depend on
# the locale the way a regular expression does.
intake_stem <- function(name) {
  base <- enc2utf8(tools::file_path_sans_ext(basename(name)))
  cp <- tryCatch(utf8ToInt(base), error = function(e) NA_integer_)
  if (anyNA(cp)) cp <- integer()
  ascii <- cp < 128L
  # another language only where the system can name a file in it
  native <- isTRUE(l10n_info()[["UTF-8"]]) || !is.na(iconv(base, "UTF-8", ""))
  bad <- (ascii & !cp %in% c(48:57, 65:90, 97:122, 95L, 46L, 45L)) |
    (!ascii & !native) | cp == 0xA0L |
    (cp >= 0x2000L & cp <= 0x206FL) |      # general punctuation, zero width
    (cp >= 0x3000L & cp <= 0x303FL) |      # CJK punctuation, wide space
    (cp >= 0xFE00L & cp <= 0xFE6FL) |      # variation selectors, small forms
    (cp >= 0xFF00L & cp <= 0xFF0FL) | (cp >= 0xFF1AL & cp <= 0xFF20L) |
    (cp >= 0xFF3BL & cp <= 0xFF40L) | (cp >= 0xFF5BL & cp <= 0xFF65L)
  cp[bad] <- 45L
  cp <- cp[!(cp == 45L & c(FALSE, utils::head(cp, -1) == 45L))]   # one "-" in a row
  while (length(cp) && cp[1] == 45L) cp <- cp[-1]
  while (length(cp) && cp[length(cp)] == 45L) cp <- cp[-length(cp)]
  base <- if (length(cp)) intToUtf8(cp) else "file"
  paste0(format(Sys.time(), "%Y%m%d-%H%M%S"), "-", base)
}

# A path in dir that no file has yet: stem.ext, then stem-2.ext, and so on.
# A Word file also needs the name of its text copy to be free.
intake_free <- function(dir, stem, ext) {
  taken <- function(s) file.exists(file.path(dir, paste0(s, ".", ext))) ||
    (ext == "docx" && file.exists(file.path(dir, paste0(s, ".md"))))
  s <- stem; i <- 1L
  while (taken(s)) { i <- i + 1L; s <- paste0(stem, "-", i) }
  file.path(dir, paste0(s, ".", ext))
}

# Copy one file into dir; a Word file also gets a markdown copy beside it,
# tracked changes kept as marks. Returns the paths relative to the project.
intake_one <- function(path, dir, file, name, bin = quarto_bin()) {
  ext <- tolower(tools::file_ext(name))
  if (!ext %in% intake_types)
    stop("\u53ea\u6536 PDF\u3001Word\uff08.docx\uff09\u3001.md \u6216 .txt\uff1a", name, call. = FALSE)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  out <- intake_free(dir, intake_stem(name), ext)
  if (!file.copy(file, out, overwrite = FALSE)) stop("\u5b58\u4e0d\u9032\u53bb\uff1a", name, call. = FALSE)
  md <- NA_character_
  if (ext == "docx" && nzchar(bin)) {
    m <- sub("\\.docx$", ".md", out)
    r <- tryCatch(processx::run(bin, c("pandoc", out, "-t", "gfm", "--track-changes=all",
                                       "--wrap=none", "-o", m),
                                error_on_status = FALSE, timeout = 120),
                  error = function(e) list(status = -1))
    if (r$status == 0 && file.exists(m)) md <- rel_path(m, path)
  }
  data.frame(name = name, file = rel_path(out, path), text = md, stringsAsFactors = FALSE)
}

#' Bring outside files into a project
#'
#' A manuscript goes to `source/`; reviews go to `reviews/round<N>/`, the
#' round still open (no `revision-map.md` yet) or a new one.
#' @param path Project folder.
#' @param files Paths of the uploaded files.
#' @param names Their original names.
#' @param kind "manuscript" or "reviews".
#' @param bin Path to quarto (its pandoc converts Word).
#' @return A data frame: name, file, text (the markdown copy of a Word file,
#'   or NA), with the folder used as attribute "dir".
#' @keywords internal
intake_files <- function(path, files, names = basename(files),
                         kind = c("manuscript", "reviews"), bin = quarto_bin()) {
  kind <- match.arg(kind)
  if (!dir.exists(path)) stop("The project folder does not exist.", call. = FALSE)
  if (!length(files)) stop("No file.", call. = FALSE)
  bad <- names[!tolower(tools::file_ext(names)) %in% intake_types]
  if (length(bad)) stop("\u53ea\u6536 PDF\u3001Word\uff08.docx\uff09\u3001.md \u6216 .txt\uff1a", paste(bad, collapse = "\u3001"), call. = FALSE)
  dir <- if (kind == "manuscript") file.path(path, "source") else review_round_dir(path)
  out <- do.call(rbind, Map(function(f, n) intake_one(path, dir, f, n, bin), files, names))
  rownames(out) <- NULL
  attr(out, "dir") <- rel_path(dir, path)
  out
}

# The rounds of review so far, oldest first
review_rounds <- function(path) {
  d <- list.dirs(file.path(path, "reviews"), recursive = FALSE)
  d <- d[grepl("^round[0-9]+$", basename(d))]
  d[order(as.integer(sub("^round", "", basename(d))))]
}

# The round new reviews go to: the last one while it has no map, else the next
review_round_dir <- function(path) {
  r <- review_rounds(path)
  if (length(r) && !file.exists(file.path(r[length(r)], "revision-map.md"))) return(r[length(r)])
  file.path(path, "reviews", paste0("round", length(r) + 1L))
}

# What is in a project from outside: manuscripts in source/, and the rounds
intake_state <- function(path) {
  src <- list.files(file.path(path, "source"), pattern = "\\.(pdf|docx|md|txt)$",
                    ignore.case = TRUE)
  r <- review_rounds(path)
  last <- if (length(r)) r[length(r)]
  list(source = if (length(src)) file.path("source", src) else character(),
       round = if (!is.null(last)) rel_path(last, path),
       mapped = !is.null(last) && file.exists(file.path(last, "revision-map.md")),
       answered = !is.null(last) && file.exists(file.path(last, "response.md")),
       has_plan = file.exists(file.path(path, "plan.md")))
}

# The files to name in a request. Claude cannot open a Word file in the
# chat (no shell, no pandoc), so a .docx is named with its text copy beside
# it, and the copy is not listed on its own.
intake_list <- function(files) {
  docx <- files[grepl("\\.docx$", files, ignore.case = TRUE)]
  md <- sub("\\.docx$", ".md", docx, ignore.case = TRUE)
  copy <- stats::setNames(ifelse(md %in% files, md, NA_character_), docx)
  shown <- files[!files %in% copy[!is.na(copy)]]
  paste(vapply(shown, function(f) {
    m <- if (f %in% names(copy)) copy[[f]] else NA
    if (is.na(m)) f else paste0(f, "\uff08\u6587\u5b57\u7248 ", m, "\uff09")
  }, ""), collapse = "\u3001")
}

# ---- the requests the buttons send -------------------------------------------

reverse_prompt <- function(files) {
  paste0("\u9019\u7bc7\u7a3f\u5b50\u5e6b\u6211\u8dd1\u4e00\u6b21\uff1a", files, "\u3002",
         "\u7528 mentor \u7684 Draft mode\uff1a\u5f9e\u7a3f\u5b50\u586b\u7b2c 1 \u671f\u8a08\u756b\u7684\u5404\u6b04\uff0c\u6bcf\u6b04\u6a19 inferred\uff1b\u8acb\u6211\u9078\u6bcd\u8ad6\u6587\uff1b",
         "\u756b\u5047\u8a2d\u6a39\uff0c\u628a\u6bcf\u5f35\u5716\u548c\u8868\u639b\u5230\u4e00\u7247\u8449\u5b50\u4e0a\uff0c\u5217\u51fa\u6c92\u6709\u7269\u4ef6\u7684\u8449\u5b50\uff08\u7f3a\u7684\u9a57\u8b49\uff09\u3002",
         "top \u7531\u6211\u5beb\uff0c\u4f60\u53ef\u4ee5\u7d66\u5169\u4e09\u500b\u9078\u9805\u3002\u9019\u7bc7\u5982\u679c\u5df2\u7d93\u6295\u51fa\u53bb\u4e86\uff0c\u4e0d\u6539\u7a3f\uff0c\u53ea\u8a18\u7b46\u8a18\u3002")
}

polish_prompt <- function(files) {
  paste0("\u53ea\u6539\u6587\u5b57\uff0c\u4e0d\u5efa plan.md\uff1a", files, "\u3002",
         "\u7528 mentor-writing \u7167\u6211\u7684\u6587\u98a8\u6f64\u7a3f\uff0c\u4e0d\u6539\u4e3b\u5f35\u3001\u6578\u5b57\u548c\u5f15\u7528\uff0c\u6539\u597d\u7684\u7a3f\u5b50\u5b58\u5728 paper/\u3002",
         "\u7136\u5f8c\u7167 mentor-writing \u7684 references/adversarial.md\uff0c\u7528\u65b0\u7684\u4e0a\u4e0b\u6587\u5404\u8dd1\u4e09\u6b21 Reader \u548c Opponent\uff0c",
         "\u53ea\u7d66\u5b83\u5011\u7a3f\u5b50\uff1b\u5169\u6b21\u4ee5\u4e0a\u90fd\u63d0\u51fa\u7684\u624d\u7b97\uff0c\u6539\u5b8c\u518d\u7528 mentor-coldread \u51b7\u8b80\u3002",
         "\u5831\u544a\u5b58\u5728 paper/\uff0c\u8981\u6211\u6c7a\u5b9a\u7684\u5730\u65b9\u5217\u51fa\u4f86\u3002")
}

revision_prompt <- function(round, files, has_plan) {
  paste0("\u5be9\u7a3f\u56de\u4f86\u4e86\uff0c\u5be9\u67e5\u610f\u898b\u5728 ", round, "\uff08", files, "\uff09\u3002",
         "\u7167 mentor \u7684\u4fee\u7a3f\u6a21\u5f0f\uff08references/revision.md\uff09\uff1a\u5148\u8b80\u7de8\u8f2f\u4fe1\uff0c\u628a\u6bcf\u689d\u610f\u898b\u7de8\u865f\u5beb\u9032 ",
         round, "/letter.md\uff0c\u518d\u628a\u610f\u898b\u639b\u5230\u5047\u8a2d\u6a39\u4e0a\uff0c\u5beb\u6210 ", round, "/revision-map.md\u3002",
         if (!has_plan) "\u9019\u500b\u8cc7\u6599\u593e\u9084\u6c92\u6709 plan.md\uff1a\u5148\u5f9e source/ \u7684\u7a3f\u5b50\u5feb\u901f\u91cd\u5efa\u5047\u8a2d\u6a39\uff0ctop \u6a19 inferred\uff0c\u7b49\u6211\u78ba\u8a8d\u3002",
         "\u505a\u5b8c\u5148\u505c\uff0c\u8b93\u6211\u9010\u689d\u6c7a\u5b9a\u63a5\u53d7\u3001\u90e8\u5206\u63a5\u53d7\u6216\u4e0d\u63a5\u53d7\u3002")
}

response_prompt <- function(round) {
  paste0("\u6211\u5728 ", round, "/revision-map.md \u9010\u689d\u6c7a\u5b9a\u597d\u4e86\u3002\u7167\u4fee\u7a3f\u6a21\u5f0f\u7b2c 4 \u6b65\u505a\uff1a",
         "\u5148\u8dd1\u8981\u88dc\u7684\u5206\u6790\uff0c\u518d\u6539\u6587\u5b57\uff0c\u5728\u65b0\u7684\u4e0a\u4e0b\u6587\u6aa2\u67e5\u6539\u904e\u7684\u5730\u65b9\uff0c\u6700\u5f8c\u5beb\u56de\u8986\u4fe1\uff0c\u5b58\u6210 ",
         round, "/response.md\u3002")
}

# ---- what the pages show -------------------------------------------------------

intake_accept <- c(".pdf", ".docx", ".md", ".txt")

intake_input <- function(id, label) {
  shiny::fileInput(id, NULL, multiple = TRUE, accept = intake_accept, width = "420px",
                   buttonLabel = label, placeholder = "\u9084\u6c92\u9078")
}

ask_btn <- function(prompt, label, primary = TRUE) {
  htmltools::tags$button(type = "button",
    class = paste("btn btn-sm th-step-btn", if (primary) "btn-primary" else "btn-default"),
    `data-prompt` = prompt, title = prompt, label)
}

# the start tab: a manuscript written elsewhere, and its reviews if any
intake_start_ui <- function() {
  htmltools::div(class = "th-return", id = "th-intake",
    htmltools::h4("\u5f9e\u73fe\u6709\u7a3f\u5b50\u958b\u59cb"),
    htmltools::p(class = "kit-hint",
      "\u5df2\u7d93\u6709\u7a3f\u5b50\uff08PDF\u3001Word \u6216\u6587\u5b57\u6a94\uff09\uff1f\u653e\u9032\u4f86\uff0c\u5b58\u5728 source/\u3002\u4e4b\u5f8c\u53ef\u4ee5\u8acb Claude \u53cd\u5411\u5de5\u7a0b\uff08\u5f9e\u7a3f\u5b50\u63a8\u51fa\u8a08\u756b\u548c\u5047\u8a2d\u6a39\uff0c\u770b\u7f3a\u54ea\u4e9b\u9a57\u8b49\uff09\uff0c\u6216\u53ea\u6539\u6587\u5b57\u3002\u5be9\u67e5\u610f\u898b\u4e5f\u53ef\u4ee5\u4e00\u8d77\u653e\u3002"),
    intake_input("src_files", "\u9078\u7a3f\u5b50\u2026"),
    shiny::uiOutput("src_result"),
    htmltools::p(class = "kit-hint", "\u5be9\u67e5\u610f\u898b\uff08\u6709\u7684\u8a71\uff09\uff1a"),
    intake_input("rev_files_start", "\u9078\u5be9\u67e5\u610f\u898b\u2026"),
    shiny::uiOutput("rev_result_start"))
}

# phase 3: the reviews came back
intake_review_ui <- function() {
  htmltools::div(class = "th-return", id = "th-reviews",
    htmltools::h4("\u5be9\u7a3f\u56de\u4f86\u4e86"),
    htmltools::p(class = "kit-hint",
      "\u628a\u7de8\u8f2f\u4fe1\u548c\u5be9\u67e5\u610f\u898b\u653e\u9032\u4f86\uff08\u53ef\u4ee5\u4e00\u6b21\u9078\u597d\u5e7e\u500b\u6a94\uff09\uff0c\u5b58\u5728 reviews/round<N>/\u3002Claude \u6703\u5148\u628a\u6bcf\u689d\u610f\u898b\u639b\u5230\u5047\u8a2d\u6a39\u4e0a\uff0c\u7b49\u4f60\u9010\u689d\u6c7a\u5b9a\uff0c\u624d\u52d5\u7a3f\u5b50\uff1b\u56de\u8986\u4fe1\u6700\u5f8c\u5beb\u3002"),
    intake_input("rev_files", "\u9078\u5be9\u67e5\u610f\u898b\u2026"),
    shiny::uiOutput("rev_result"))
}

intake_source_ui <- function(st) {
  if (!length(st$source)) return(NULL)
  files <- intake_list(st$source)
  htmltools::div(
    htmltools::p(paste0("source/ \u88e1\u7684\u7a3f\u5b50\uff1a", files)),
    htmltools::div(class = "th-intake-btns",
      ask_btn(reverse_prompt(files), "\u53cd\u5411\u5de5\u7a0b"),
      ask_btn(polish_prompt(files), "\u53ea\u6539\u6587\u5b57", primary = FALSE)))
}

intake_rounds_ui <- function(st) {
  if (is.null(st$round)) return(NULL)
  r <- st$round
  htmltools::div(
    htmltools::p(paste0("\u76ee\u524d\u9019\u4e00\u8f2a\uff1a", r,
      if (st$answered) "\uff08\u56de\u8986\u4fe1\u5beb\u597d\u4e86\uff09" else if (st$mapped) "\uff08\u610f\u898b\u5df2\u6574\u7406\uff0c\u7b49\u4f60\u9010\u689d\u6c7a\u5b9a\uff09" else "")),
    htmltools::div(class = "th-intake-btns",
      if (!st$mapped) ask_btn(revision_prompt(r, paste0(r, "/ \u88e1\u7684\u6a94\u6848"), st$has_plan), "\u6574\u7406\u5be9\u67e5\u610f\u898b"),
      if (st$mapped) ask_btn(response_prompt(r), if (st$answered) "\u518d\u505a\u4e00\u6b21\u4fee\u6539\u8207\u56de\u8986\u4fe1" else "\u7167\u6211\u7684\u6c7a\u5b9a\u6539\u7a3f\u3001\u5beb\u56de\u8986\u4fe1",
                             primary = !st$answered)))
}
