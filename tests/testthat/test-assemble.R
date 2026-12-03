copy_fixture <- function(name) {
  d <- tempfile("th-asm-")
  dir.create(d)
  file.copy(system.file("fixtures", name, package = "treehouse"), d, recursive = TRUE)
  file.path(d, name)
}

test_that("QUARTO_PATH wins and the Word format is read from main.qmd", {
  fake <- tempfile(); writeLines("", fake)
  withr_q <- Sys.getenv("QUARTO_PATH"); on.exit(Sys.setenv(QUARTO_PATH = withr_q))
  Sys.setenv(QUARTO_PATH = fake)
  expect_equal(quarto_bin(), fake)

  p <- copy_fixture("p3-form")
  expect_equal(word_format(file.path(p, "paper", "main.qmd")), "apaquarto")
  expect_equal(word_format(file.path(copy_fixture("p4-zh"), "paper", "main.qmd")), "bep-zh")
  f <- tempfile(fileext = ".qmd")
  writeLines(c("---", "title: x", "format:", "  docx: default", "---", "", "Text."), f)
  expect_equal(word_format(f), "docx")
  # floats: one per page unless main.qmd sets floatsintext: true
  expect_equal(word_floats(f), "pages")
  writeLines(c("---", "title: x", "floatsintext: true", "---", "", "Text."), f)
  expect_equal(word_floats(f), "text")
})

test_that("Quarto problems are listed one per line, without paths", {
  log <- paste("Output created: main.docx",
    "\033[31mERROR (/x/_extensions/a.lua:33) At least one author needs a mark.\033[39m",
    "WARNING (/x/y.lua:1) Citeproc: citation nobody2019 not found",
    "[WARNING] Could not convert image",
    "WARNING: Could not load translations for zh-TW", sep = "\n")
  expect_equal(render_problems(strip_ansi(log)),
    c("At least one author needs a mark.", "Citeproc: citation nobody2019 not found"))
})

test_that("assembling stops early with a plain reason", {
  fake <- tempfile(); writeLines("", fake)
  expect_error(assemble_word(copy_fixture("p1-explore"), tempfile(), fake), "main.qmd")
  expect_error(assemble_word(copy_fixture("p3-form"), tempfile(), ""), "Quarto")
  expect_error(assemble_word(copy_fixture("p3-form"), tempfile(), fake), "apaquarto")
})

test_that("a project renders to Word with apaquarto and is left alone", {
  skip_on_cran()
  bin <- quarto_bin()
  skip_if(!nzchar(bin), "no quarto")
  p <- copy_fixture("p3-form")
  a <- add_apaquarto(p, bin)
  skip_if(!a$ok, a$message)
  expect_equal(a$version, apaquarto_version(p))
  before <- tools::md5sum(list.files(p, recursive = TRUE, all.files = TRUE, full.names = TRUE))

  out <- tempfile(fileext = ".docx")
  r <- assemble_word(p, out, bin)
  expect_true(file.size(out) > 10000)
  inside <- zip::zip_list(out)$filename
  expect_gte(sum(grepl("^word/media/", inside)), 2)
  d <- tempfile(); zip::unzip(out, exdir = d)
  xml <- paste(readLines(file.path(d, "word", "document.xml"), warn = FALSE), collapse = "")
  expect_true(grepl("Marsh-Ito", xml, fixed = TRUE))
  expect_equal(r$problems, character())
  # one figure or table per page: a page break before each of the four
  expect_gte(lengths(regmatches(xml, gregexpr('w:type="page"', xml, fixed = TRUE))), 4)

  after <- tools::md5sum(list.files(p, recursive = TRUE, all.files = TRUE, full.names = TRUE))
  expect_equal(after, before)

  # an older main.docx in the project (Claude rendered one) is not in the way
  file.copy(out, file.path(p, "paper", "main.docx"))
  Sys.setFileTime(file.path(p, "paper", "main.docx"), Sys.time() - 3600)
  out2 <- tempfile(fileext = ".docx")
  expect_no_error(assemble_word(p, out2, bin))
  expect_true(file.size(out2) > 10000)
})

test_that("a new project gets apaquarto when asked", {
  skip_on_cran()
  skip_if(!nzchar(quarto_bin()), "no quarto")
  reg <- tempfile(fileext = ".yaml")
  old <- options(treehouse.registry = reg); on.exit(options(old))
  parent <- tempfile(); dir.create(parent)
  p <- create_project(parent, "with-apa")
  a <- attr(p, "apaquarto")
  skip_if(!a$ok, a$message)
  expect_true(nzchar(apaquarto_version(p)))
})

docx_text <- function(f) {
  d <- tempfile(); zip::unzip(f, exdir = d)
  xml <- paste(readLines(file.path(d, "word", "document.xml"), warn = FALSE, encoding = "UTF-8"), collapse = "")
  paras <- regmatches(xml, gregexpr("<w:p[ >].*?</w:p>", xml, perl = TRUE))[[1]]
  txt <- vapply(paras, function(p) {
    t <- regmatches(p, gregexpr("<w:t[^>]*>[^<]*</w:t>", p))[[1]]
    paste(gsub("<[^>]+>", "", t), collapse = "")
  }, "", USE.NAMES = FALSE)
  list(xml = xml, text = txt[nzchar(txt)])
}

test_that("a Chinese manuscript gets the journal's layout", {
  skip_on_cran()
  bin <- quarto_bin()
  skip_if(!nzchar(bin), "no quarto")
  p <- copy_fixture("p4-zh")
  out <- tempfile(fileext = ".docx")
  r <- assemble_word(p, out, bin)
  expect_equal(r$format, "bep-zh")
  expect_equal(r$problems, character())
  d <- docx_text(out)
  tx <- d$text
  at <- function(s) which(grepl(s, tx, fixed = TRUE))[1]
  # first page: title, abstract and keywords; last page: the English ones
  expect_equal(at("\u56db\u9ede\u91cf\u8868\u8207\u5c0f\u6a23\u672c"), 1L)
  expect_true(any(grepl("^\u95dc\u9375\u8a5e\uff1a", tx)))
  expect_true(grepl("^Keywords:", tx[length(tx)]))
  # headings numbered by level
  expect_true(any(tx == "\uff08\u4e00\uff09\u6a21\u64ec\u8a2d\u8a08"))
  expect_true(any(tx == "1. \u8cc7\u6599\u751f\u6210"))
  expect_true(any(grepl("^\uff081\uff09\u5e73\u884c\u5206\u6790\u7684\u8a2d\u5b9a\u3002\u5169", tx)))
  # citations: A \u8207 B\uff08year\uff09, \uff08A\u3001B\uff0cyear\uff0c\u9801n\uff09, Chinese before English
  expect_true(any(grepl("\u6797\u5c0f\u96e8\u8207\u9673\u5927\u5ddd\uff082021\uff09", tx)))
  expect_true(any(grepl("\uff08\u6797\u5c0f\u96e8\u3001\u9673\u5927\u5ddd\uff0c2021\uff0c\u980150\uff09", tx)))
  expect_true(any(grepl("\uff08\u6797\u5c0f\u96e8\u3001\u9673\u5927\u5ddd\uff0c2021\uff1bMarsh-Ito &amp; Delgado, 2020\uff09", tx)))
  # floats: number and title on two lines above, before the references
  label <- function(s) which(tx == s)[1]
  expect_equal(tx[label("\u5716\u00a01") + 1], "\u6a21\u64ec\u8a2d\u8a08")
  expect_lt(label("\u8868\u00a02"), label("\u53c3\u8003\u6587\u737b"))
  expect_lt(at("\u6797\u5c0f\u96e8\u3001\u9673\u5927\u5ddd\uff082021\uff09\uff1a\u3008"), at("Marsh-Ito, R."))
  expect_true(any(grepl("\\[Lin, H.-Y.", tx)))
  expect_gte(lengths(regmatches(d$xml, gregexpr('w:type="page"', d$xml, fixed = TRUE))), 6)
  expect_true(grepl('w:w="11906"', d$xml, fixed = TRUE))
  # page number top right; tables with three lines and no vertical ones
  x <- tempfile(); zip::unzip(out, exdir = x)
  hdr <- paste(readLines(file.path(x, "word", "header1.xml"), warn = FALSE), collapse = "")
  expect_true(grepl('<w:jc w:val="right"/>', hdr, fixed = TRUE) && grepl("PAGE", hdr, fixed = TRUE))
  sty <- paste(readLines(file.path(x, "word", "styles.xml"), warn = FALSE), collapse = "")
  tbl <- regmatches(sty, regexpr('<w:style [^>]*w:styleId="Table".*?</w:style>', sty, perl = TRUE))
  expect_true(grepl("<w:top [^>]*w:val=\"single\"", tbl) && grepl("<w:insideV w:val=\"nil\"", tbl))
})

double_break <- function(xml) grepl('w:type="page"\\s*/>\\s*</w:r>\\s*</w:p>\\s*<w:p>\\s*<w:r>\\s*<w:br w:type="page"', xml, perl = TRUE)

test_that("floats can stay in the text, after their first mention", {
  skip_on_cran()
  bin <- quarto_bin()
  skip_if(!nzchar(bin), "no quarto")
  # Chinese: the figure and table right after the paragraph naming them
  p <- copy_fixture("p4-zh")
  out <- tempfile(fileext = ".docx")
  r <- assemble_word(p, out, bin, floats = "text")
  expect_equal(r$floats, "text")
  tx <- docx_text(out)$text
  first <- which(grepl("\uff08\u5716\u00a01\u3001\u8868\u00a01\uff09", tx))[1]
  expect_equal(tx[first + 1], "\u5716\u00a01")
  expect_lt(which(tx == "\u8868\u00a02")[1], which(tx == "\u53c3\u8003\u6587\u737b")[1])
  # main.qmd's floatsintext is followed, and the app's choice wins over it
  m <- file.path(p, "paper", "main.qmd")
  writeLines(c("---", "floatsintext: true", readLines(m, encoding = "UTF-8")[-1]), m, useBytes = TRUE)
  expect_equal(assemble_word(p, out, bin)$floats, "text")
  assemble_word(p, out, bin, floats = "pages")
  tx <- docx_text(out)$text
  # one per page: after the discussion, before the references
  expect_lt(which(tx == "\u8868\u00a02")[1], which(tx == "\u53c3\u8003\u6587\u737b")[1])
  expect_gt(which(tx == "\u5716\u00a01")[1], which(grepl("^\u56db\u500b\u504f\u614b", tx))[1])

  # apaquarto: the same, and one page per float has no blank pages
  p <- copy_fixture("p3-form")
  a <- add_apaquarto(p, bin)
  skip_if(!a$ok, a$message)
  assemble_word(p, out, bin, floats = "pages")
  d <- docx_text(out)
  expect_false(double_break(d$xml))
  expect_gt(which(d$text == "Figure\u00a01")[1], which(d$text == "References")[1])
  assemble_word(p, out, bin, floats = "text")
  d <- docx_text(out)
  expect_lt(which(d$text == "Figure\u00a01")[1], which(d$text == "References")[1])
  expect_false(double_break(d$xml))
})
