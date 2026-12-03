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
  expect_equal(word_format(file.path(p, "paper", "main.qmd")), "apaquarto-docx")
  f <- tempfile(fileext = ".qmd")
  writeLines(c("---", "title: x", "format:", "  docx: default", "---", "", "Text."), f)
  expect_equal(word_format(f), "docx")
})

test_that("Quarto problems are listed one per line, without paths", {
  log <- paste("Output created: main.docx",
    "\033[31mERROR (/x/_extensions/a.lua:33) At least one author needs a mark.\033[39m",
    "WARNING (/x/y.lua:1) Citeproc: citation nobody2019 not found",
    "[WARNING] Could not convert image", sep = "\n")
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

  after <- tools::md5sum(list.files(p, recursive = TRUE, all.files = TRUE, full.names = TRUE))
  expect_equal(after, before)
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
