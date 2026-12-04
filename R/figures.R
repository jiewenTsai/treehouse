#' Trace each figure to what makes it
#'
#' mentor's rule (D20): every figure has an image in `figures/`; a data
#' figure has its data in `report/figdata/` and a script that draws it; a
#' diagram has an editable source beside its image (.pptx, Mermaid .mmd,
#' Graphviz .dot/.gv). This is a file-level check only.
#' @param path Project folder.
#' @return Data frame: image, data, script, source, ok.
#' @export
trace_figures <- function(path) {
  path <- norm_path(path)
  img_dirs <- file.path(path, c("figures", "report/figures"))
  imgs <- as.character(unlist(lapply(img_dirs[dir.exists(img_dirs)], list.files,
                        pattern = "\\.(png|jpe?g|svg|pdf)$", full.names = TRUE,
                        recursive = TRUE, ignore.case = TRUE)))
  empty <- data.frame(image = character(), stem = character(),
                      data = character(), script = character(),
                      source = character(), ok = logical(),
                      stringsAsFactors = FALSE)
  # tidied-away files and old report versions draw no current figure
  all <- walk_project(path)
  imgs <- norm_path(imgs)
  src_all <- all[grepl("\\.(pptx|mmd|dot|gv)$", all, ignore.case = TRUE)]
  # a diagram source with no image yet still counts as a figure
  stems <- unique(c(tools::file_path_sans_ext(basename(imgs)),
                    tools::file_path_sans_ext(basename(src_all))))
  if (!length(stems)) return(empty)
  rel <- function(x) if (length(x)) paste(rel_path(x, path), collapse = ", ") else ""
  # scripts that draw: the paper's own files only show figures
  scripts <- all[grepl("\\.(R|r|qmd|Rmd|py)$", all) & !grepl("/paper/", all)]
  script_txt <- vapply(scripts, read_text_cached, "")
  # "fig1" must not match "fig10": the stem is a whole word
  has_word <- function(s, txt) {
    pat <- paste0("(^|[^A-Za-z0-9_-])", gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", s),
                  "([^A-Za-z0-9_-]|$)")
    grepl(pat, txt, perl = TRUE)
  }
  # what each figure is matched against, worked out once
  img_stem <- tools::file_path_sans_ext(basename(imgs))
  figdata <- all[grepl("/figdata/", all) & !grepl("\\.(R|r|qmd|Rmd|py)$", all)]
  figdata_stem <- tools::file_path_sans_ext(basename(figdata))
  src_stem <- tools::file_path_sans_ext(basename(src_all))
  rows <- lapply(stems, function(s) {
    image <- imgs[img_stem == s]
    data <- figdata[has_word(s, figdata_stem)]
    script <- scripts[has_word(s, script_txt)]
    source <- src_all[src_stem == s]
    ok <- length(image) > 0 &&
      ((length(data) > 0 && length(script) > 0) || length(source) > 0)
    data.frame(image = rel(image), stem = s, data = rel(data),
               script = rel(script), source = rel(source), ok = ok,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}
