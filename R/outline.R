# The draft's headings against the hypothesis tree. mentor's rule
# (mentor-writing, writing.md, "Headings follow the tree"): under Theory
# and Results one level-2 heading per sub-claim with {#claim-N}, one
# level-3 heading per leaf with {#leaf-Na} when the sub-claim shows two or
# more leaves, in tree order; a label is a short topic, not a verdict; at
# most one body figure or table per lowest heading. outline_check() lists
# what does not match, and the tree page shows each node's heading.

# numbering is the template's, not part of the label
heading_number_re <- paste0(
  "^(\\s|\u3000)*(",
  "[\u58f9\u8cb3\u53c3\u8086\u4f0d\u9678\u67d2\u634c\u7396\u62fe]+\u3001|",
  "[\u4e00\u4e8c\u4e09\u56db\u4e94\u516d\u4e03\u516b\u4e5d\u5341]+\u3001|",
  "[\uff08(][\u4e00\u4e8c\u4e09\u56db\u4e94\u516d\u4e03\u516b\u4e5d\u5341\\d]+[\uff09)]|",
  "\u9644\u9304[\u4e00\u4e8c\u4e09\u56db\u4e94\u516d\u4e03\u516b\u4e5d\u5341A-Z\\d]*|",
  "Appendix\\s+[A-Z\\d]+[.:]?|",
  "\\d+(\\.\\d+)*\\.?(?=\\s)",
  ")(\\s|\u3000)*")

# a label for matching: no numbering, math marks or spaces, lower case
heading_key <- function(x) {
  x <- sub(heading_number_re, "", x, perl = TRUE)
  tolower(gsub("[\\s\u3000$\\\\{}*_`]", "", x, perl = TRUE))
}

# a qmd file's lines with comments blanked, so line numbers still match
qmd_lines_nocomment <- function(f) {
  x <- read_lines_utf8(f)
  if (!any(grepl("<!--", x, fixed = TRUE))) return(x)
  one <- paste(x, collapse = "\n")
  m <- gregexpr("(?s)<!--.*?-->", one, perl = TRUE)
  regmatches(one, m) <- lapply(regmatches(one, m), function(z)
    strrep("\n", lengths(regmatches(z, gregexpr("\n", z)))))
  y <- strsplit(one, "\n", fixed = TRUE)[[1]]
  c(y, rep("", length(x) - length(y)))
}

#' The draft's headings
#'
#' Every heading of the included qmd files, in order, with its level, its
#' printed label, its id, the level-1 section it sits in and whether it is
#' in the appendix. Code blocks and comments are skipped; the file of
#' figures and tables is left out.
#' @param path Project folder.
#' @return A data frame: file, line, level, label, id, section, part, n.
#' @keywords internal
paper_headings <- function(path) {
  files <- paper_qmds(path)
  files <- files[!grepl("figure|table", basename(files), ignore.case = TRUE)]
  out <- data.frame(file = character(), line = integer(), level = integer(),
                    label = character(), id = character(), section = character(),
                    part = character(), stringsAsFactors = FALSE)
  section <- ""; in_app <- FALSE
  for (f in files) {
    x <- qmd_lines_nocomment(f)
    code <- cumsum(grepl("^\\s*```", x)) %% 2 == 1
    app_file <- grepl("append|\u9644\u9304", basename(f), ignore.case = TRUE)
    for (n in which(grepl("^#{1,4}\\s+\\S", x) & !code)) {
      lv <- nchar(sub("^(#+).*", "\\1", x[n]))
      txt <- sub("^#+\\s+", "", x[n])
      attr_txt <- regmatches(txt, regexpr("\\{[^{}]*\\}\\s*$", txt))
      id <- if (length(attr_txt)) regmatches(attr_txt, regexpr("(?<=#)[A-Za-z][A-Za-z0-9_.:-]*", attr_txt, perl = TRUE)) else character()
      lab <- trimws(sub("\\s*\\{[^{}]*\\}\\s*$", "", txt))
      if (lv == 1) {
        section <- lab
        in_app <- app_file || grepl("Appendix|\u9644\u9304", lab, ignore.case = TRUE)
      }
      out[nrow(out) + 1, ] <- list(f, n, lv, lab, if (length(id)) id else "",
                                   section, if (in_app || app_file) "appendix" else "main")
    }
  }
  out$n <- seq_len(nrow(out))
  out
}

# the body's figures and tables first cited under each heading
heading_objects <- function(path, h) {
  files <- paper_qmds(path)
  files <- files[!grepl("figure|table", basename(files), ignore.case = TRUE)]
  seen <- character()
  obj <- vector("list", nrow(h))
  for (f in files) {
    x <- qmd_lines_nocomment(f)
    rows <- which(h$file == f)
    for (n in seq_along(x)) {
      labs <- regmatches(x[n], gregexpr("(?<=@)(fig|tbl)-[A-Za-z0-9_-]+", x[n], perl = TRUE))[[1]]
      labs <- setdiff(unique(labs), seen)
      if (!length(labs)) next
      seen <- c(seen, labs)
      r <- rows[h$line[rows] < n]
      if (!length(r)) next
      k <- r[length(r)]
      obj[[k]] <- c(obj[[k]], labs)
    }
  }
  obj
}

# the pyramid table of plan.md: Level and Label of each row
read_pyramid <- function(lines) {
  start <- grep("^#{2,4}\\s*Pyramid\\b", lines)
  if (!length(start)) return(NULL)
  rest <- lines[(start[1] + 1):length(lines)]
  end <- grep("^#{1,4}\\s", rest)
  if (length(end)) rest <- rest[seq_len(end[1] - 1)]
  rows <- grep("^\\s*\\|", rest, value = TRUE)
  if (length(rows) < 2) return(NULL)
  cells <- function(r) trimws(strsplit(sub("^\\s*\\|", "", sub("\\|\\s*$", "", r)), "|", fixed = TRUE)[[1]])
  head <- tolower(cells(rows[1]))
  li <- grep("^level", head)[1]; ri <- grep("^label", head)[1]
  if (is.na(li) || is.na(ri)) return(NULL)
  body <- rows[-1]
  body <- body[!grepl("^\\s*\\|[\\s:|-]+\\|?\\s*$", body, perl = TRUE)]
  if (!length(body)) return(NULL)
  m <- lapply(body, cells)
  data.frame(level = vapply(m, function(z) z[li] %||% "", ""),
             label = vapply(m, function(z) z[ri] %||% "", ""),
             stringsAsFactors = FALSE)
}

#' The draft's headings against the tree
#'
#' @param p A project from read_project().
#' @return NULL when the draft has no headings; else a list: headings (with
#'   node and objects), node (the heading row of each claim and leaf id,
#'   NA when it has none) and issues (a data frame: where, what).
#' @keywords internal
outline_check <- function(p) {
  h <- tryCatch(paper_headings(p$path), error = function(e) NULL)
  if (is.null(h) || !nrow(h)) return(NULL)
  claims <- p$plan$claims; leaves <- p$leaves
  issues <- data.frame(where = character(), what = character(), stringsAsFactors = FALSE)
  add <- function(where, what) issues[nrow(issues) + 1, ] <<- list(where, what)
  where_of <- function(i) paste0(basename(h$file[i]), ":", h$line[i], " ", strrep("#", h$level[i]), " ", h$label[i])

  h$node <- ifelse(grepl("^claim-", h$id), sub("^claim-", "", h$id),
              ifelse(grepl("^leaf-", h$id), sub("^leaf-", "", h$id), ""))
  h$objects <- heading_objects(p$path, h)

  # ids that name no node of the tree
  for (i in which(nzchar(h$node))) {
    known <- if (grepl("^claim-", h$id[i])) claims$id else leaves$id
    if (!h$node[i] %in% known)
      add(where_of(i), paste0("{#", h$id[i], "} \u4e0d\u5728\u5047\u8a2d\u6a39\u4e0a"))
  }
  node_row <- function(ids, prefix) vapply(ids, function(k) {
    r <- which(h$id == paste0(prefix, k)); if (length(r)) r[1] else NA_integer_ }, 1L)
  claim_at <- node_row(claims$id, "claim-")
  leaf_at <- node_row(leaves$id, "leaf-")
  dropped <- if (nrow(leaves)) leaves$state %in% "dropped" else logical()

  for (j in seq_len(nrow(claims))) {
    cid <- claims$id[j]
    own <- which(leaves$claim == cid)
    shown <- own[!dropped[own]]
    lh <- own[!is.na(leaf_at[own])]
    if (is.na(claim_at[j])) {
      add(paste0("\u5b50\u4e3b\u5f35 ", cid), paste0("\u6c92\u6709\u6a19\u984c\uff08\u4e8c\u968e\u6a19\u984c\u52a0 {#claim-", cid, "}\uff09"))
    } else if (h$level[claim_at[j]] != 2) {
      add(where_of(claim_at[j]), "\u5b50\u4e3b\u5f35\u61c9\u8a72\u662f\u4e8c\u968e\u6a19\u984c\uff08##\uff09")
    }
    if (length(shown) >= 2) {
      for (k in shown[is.na(leaf_at[shown])])
        add(paste0("\u8449\u5b50 ", leaves$id[k]),
            paste0("\u6c92\u6709\u6a19\u984c\uff08\u5b50\u4e3b\u5f35 ", cid, " \u6709\u4e0d\u53ea\u4e00\u7247\u8449\u5b50\uff0c\u6bcf\u7247\u4e00\u500b\u4e09\u968e\u6a19\u984c\u52a0 {#leaf-", leaves$id[k], "}\uff09"))
    } else if (length(lh) == 1 && length(shown) < 2) {
      add(where_of(leaf_at[lh]), paste0("\u5b50\u4e3b\u5f35 ", cid, " \u53ea\u6709\u4e00\u7247\u8449\u5b50\uff0c\u4e0d\u7528\u4e09\u968e\u6a19\u984c"))
    }
    for (k in lh) {
      i <- leaf_at[k]
      if (dropped[k] && h$part[i] == "main" && !grepl("\u9650\u5236|limitation", h$section[i], ignore.case = TRUE))
        add(where_of(i), paste0("\u8449\u5b50 ", leaves$id[k], " \u5df2\u653e\u68c4\uff0c\u653e\u7814\u7a76\u9650\u5236\u6216\u9644\u9304"))
      if (!is.na(claim_at[j])) {
        if (h$level[i] != h$level[claim_at[j]] + 1)
          add(where_of(i), "\u8449\u5b50\u61c9\u8a72\u6bd4\u5b83\u7684\u5b50\u4e3b\u5f35\u4f4e\u4e00\u968e")
        # the closest heading above, one level up, must be the claim
        up <- which(h$n < i & h$level < h$level[i])
        if (length(up) && up[length(up)] != claim_at[j])
          add(where_of(i), paste0("\u4e0d\u5728\u5b50\u4e3b\u5f35 ", cid, " \u7684\u6a19\u984c\u5e95\u4e0b"))
      }
    }
    # leaves in tree order
    ord <- leaf_at[lh]
    if (length(ord) > 1 && is.unsorted(ord))
      add(paste0("\u5b50\u4e3b\u5f35 ", cid), "\u8449\u5b50\u6a19\u984c\u6c92\u6709\u7167\u6a39\u7684\u9806\u5e8f")
  }
  co <- claim_at[!is.na(claim_at)]
  if (length(co) > 1 && is.unsorted(co))
    add("\u5b50\u4e3b\u5f35", "\u4e8c\u968e\u6a19\u984c\u6c92\u6709\u7167\u6a39\u7684\u9806\u5e8f")

  # in Results and any section that uses the ids, every heading has one
  tree_sec <- unique(c(h$section[nzchar(h$node)],
                       h$section[h$level == 1 & grepl("\u7d50\u679c|^results?$|findings", heading_key(h$label), ignore.case = TRUE)]))
  for (i in which(h$level > 1 & h$part == "main" & h$section %in% tree_sec & !nzchar(h$node)))
    add(where_of(i), "\u6c92\u6709\u5c0d\u5230\u6a39\u4e0a\u7684\u7bc0\u9ede\uff08\u52a0 {#claim-N} \u6216 {#leaf-Na}\uff0c\u6216\u79fb\u5230\u9644\u9304\uff09")

  # a label is a topic, not a verdict
  for (i in which(h$level > 1 & h$part == "main")) {
    lab <- sub(heading_number_re, "", h$label[i], perl = TRUE)
    lab <- gsub("\\$[^$]*\\$", "x", lab)
    cjk <- grepl("[\u3400-\u9fff]", lab)
    long <- if (cjk) nchar(gsub("\\s", "", lab)) > 20 else length(strsplit(trimws(lab), "\\s+")[[1]]) > 8
    if (long || grepl("[\uff0c,\uff1b;]", lab))
      add(where_of(i), "\u6a19\u984c\u50cf\u5224\u5b9a\u53e5\uff1a\u6a19\u984c\u5beb\u4e3b\u984c\uff0c\u5224\u5b9a\u653e\u5230\u7b2c\u4e00\u53e5")
  }

  # one body figure or table under each lowest heading
  lowest <- vapply(seq_len(nrow(h)), function(i)
    i == nrow(h) || h$level[i + 1] <= h$level[i], TRUE)
  for (i in which(lowest & h$part == "main")) {
    o <- h$objects[[i]]
    if (length(o) > 1)
      add(where_of(i), paste0("\u4e00\u500b\u6a19\u984c\u5e95\u4e0b\u6709 ", length(o), " \u500b\u5716\u8868\uff08", paste(o, collapse = "\u3001"), "\uff09\uff0c\u6700\u591a\u4e00\u500b"))
  }

  # the pyramid table against the printed headings
  py <- read_pyramid(p$plan$raw %||% character())
  if (!is.null(py)) {
    keys <- heading_key(h$label)
    for (r in which(py$level %in% c("1", "2", "3"))) {
      lab <- py$label[r]
      if (!nzchar(lab) || grepl("^[\uff08(]", lab)) next
      if (!heading_key(lab) %in% keys)
        add("plan.md \u91d1\u5b57\u5854", paste0("\u300c", lab, "\u300d\u5728\u7a3f\u88e1\u627e\u4e0d\u5230\u9019\u500b\u6a19\u984c"))
    }
  }
  # one line per place
  if (nrow(issues)) {
    w <- unique(issues$where)
    issues <- data.frame(where = w, what = vapply(w, function(z)
      paste(issues$what[issues$where == z], collapse = "\uff1b"), ""),
      stringsAsFactors = FALSE, row.names = NULL)
  }
  names(claim_at) <- claims$id; names(leaf_at) <- leaves$id
  list(headings = h, node = c(claim_at, leaf_at), issues = issues)
}

# the request that asks Claude to fix the headings
outline_prompt <- function(oc) {
  lines <- paste0("- ", oc$issues$where, "\uff1a", oc$issues$what)
  paste0("\u7167 mentor-writing \u7684 references/writing.md\uff08Headings follow the tree\uff09\uff0c\u8b93\u7a3f\u5b50\u7684\u6a19\u984c\u548c\u5047\u8a2d\u6a39\u5c0d\u4e0a\u3002",
         "\u5148\u5217\u4e00\u5f35\u5c0d\u7167\u8868\u7d66\u6211\u78ba\u8a8d\uff1a\u6bcf\u500b\u5b50\u4e3b\u5f35\u548c\u8449\u5b50\u5c0d\u5230\u54ea\u500b\u6a19\u984c\u3001\u6a19\u984c\u600e\u9ebc\u6539\u3001\u54ea\u4e9b\u6bb5\u843d\u8981\u642c\u3002",
         "\u6211\u78ba\u8a8d\u5f8c\u624d\u6539\u7a3f\uff1b\u53ea\u6539\u6a19\u984c\u3001id \u548c\u6bb5\u843d\u4f4d\u7f6e\uff0c\u4e0d\u6539\u6578\u5b57\u548c\u5224\u5b9a\u53e5\u3002",
         "\u6539\u5b8c\u66f4\u65b0 plan.md \u7684\u91d1\u5b57\u5854\u8868\uff0c\u5728 log.md \u8a18\u4e00\u884c CHANGE\uff08part \u662f paper.outline\uff09\u3002treehouse \u627e\u5230\u7684\uff1a\n",
         paste(lines, collapse = "\n"))
}

# the notice on the tree page
outline_ui <- function(oc, busy = FALSE, show = 6) {
  if (is.null(oc) || !nrow(oc$issues)) return(NULL)
  is <- oc$issues
  ex <- utils::head(is, show)
  kitDesign::kit_notice(
    sprintf("\u7a3f\u5b50\u7684\u6a19\u984c\u548c\u6a39\u6709 %d \u8655\u5c0d\u4e0d\u4e0a", nrow(is)),
    htmltools::p(class = "kit-hint",
      "\u898f\u5247\uff1a\u7406\u8ad6\u8207\u7d50\u679c\u88e1\uff0c\u6bcf\u500b\u5b50\u4e3b\u5f35\u4e00\u500b\u4e8c\u968e\u6a19\u984c\uff0c\u5b50\u4e3b\u5f35\u6709\u5e7e\u7247\u8449\u5b50\u5c31\u6bcf\u7247\u4e00\u500b\u4e09\u968e\u6a19\u984c\uff0c\u7167\u6a39\u7684\u9806\u5e8f\uff1b",
      "\u6a19\u984c\u5beb\u4e3b\u984c\uff0c\u5224\u5b9a\u653e\u7b2c\u4e00\u53e5\uff1b\u4e00\u500b\u6a19\u984c\u6700\u591a\u4e00\u500b\u5716\u8868\u3002"),
    htmltools::tags$ul(lapply(seq_len(nrow(ex)), function(i) htmltools::tags$li(
      htmltools::code(ex$where[i]), " ", ex$what[i]))),
    if (nrow(is) > show) htmltools::tags$details(
      htmltools::tags$summary(sprintf("\u9084\u6709 %d \u8655", nrow(is) - show)),
      htmltools::tags$ul(lapply(seq(show + 1, nrow(is)), function(i) htmltools::tags$li(
        htmltools::code(is$where[i]), " ", is$what[i])))),
    action = if (!busy) htmltools::tags$button(type = "button", class = "btn btn-sm btn-warning th-step-btn",
      `data-prompt` = outline_prompt(oc), `data-step` = "",
      "\u8acb Claude \u7167\u6a39\u8abf\u6574\u6a19\u984c"),
    note = "Claude \u6703\u5148\u5217\u5c0d\u7167\u8868\u554f\u4f60\uff0c\u4f60\u540c\u610f\u624d\u6539\u7a3f\u3002")
}

# the heading a tree node sits under, as a chip on the tree list
outline_chip <- function(oc, id) {
  if (is.null(oc)) return(NULL)
  i <- unname(oc$node[id])
  under <- FALSE
  # a leaf of a one-leaf claim sits under its claim's heading
  if ((length(i) != 1 || is.na(i)) && grepl("[a-z]$", id)) {
    i <- unname(oc$node[sub("[a-z]$", "", id)]); under <- TRUE
  }
  if (length(i) != 1 || is.na(i))
    return(htmltools::span(class = "th-tl-head th-tl-nohead", "\u7a3f\u88e1\u6c92\u6709\u6a19\u984c"))
  h <- oc$headings
  if (under) return(htmltools::span(class = "th-tl-head th-tl-under", "\u5728\u5b50\u4e3b\u5f35\u7684\u6a19\u984c\u5e95\u4e0b"))
  htmltools::span(class = "th-tl-head", title = paste0(basename(h$file[i]), ":", h$line[i]),
    paste0(strrep("#", h$level[i]), " ", h$label[i]))
}
