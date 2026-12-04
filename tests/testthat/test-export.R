copy_fixture <- function(name) {
  d <- tempfile("th-exp-")
  dir.create(d)
  file.copy(system.file("fixtures", name, package = "treehouse"), d, recursive = TRUE)
  file.path(d, name)
}

test_that("the check sheet traces numbers, citations and the log", {
  p <- copy_fixture("p3-form")
  s <- check_sheet(p, as.Date("2026-12-03"))
  expect_true(grepl("0 \u500b\u627e\u4e0d\u5230", s, fixed = TRUE))
  expect_true(grepl("| 15.0 | report/results/diff.csv", s, fixed = TRUE))
  # the width in a figure's attributes and "95% CI" are not results
  expect_false(grepl("| 3.5 |", s, fixed = TRUE))
  expect_false(grepl("| 95% |", s, fixed = TRUE))
  expect_true(grepl("`marshito2020` Marsh-Ito", s, fixed = TRUE))
  expect_true(grepl("\u2705 `report/results/summary.csv`", s, fixed = TRUE))
  expect_true(grepl("2026-11-12 \u51cd\u7d50", s, fixed = TRUE))
  expect_true(grepl("REREAD", s, fixed = TRUE))
  # headings in the order main.qmd includes them
  expect_lt(regexpr("- \u2610 Method", s), regexpr("- \u2610 Results", s))

  # a wrong number, an unknown citation and a changed result file are caught
  f <- file.path(p, "paper", "report.qmd")
  writeLines(sub("84.5%", "86.5%", readLines(f), fixed = TRUE), f)
  f <- file.path(p, "paper", "setup.qmd")
  writeLines(c(readLines(f), "", "As @nobody2019 said."), f)
  f <- file.path(p, "report", "results", "summary.csv")
  writeLines(sub("0.695", "0.700", readLines(f), fixed = TRUE), f)
  s <- check_sheet(p)
  expect_true(grepl("| \u26a0\ufe0f | 86.5% | **\u627e\u4e0d\u5230**", s, fixed = TRUE))
  expect_true(grepl("`nobody2019` **\u4e0d\u5728 .bib \u88e1**", s, fixed = TRUE))
  expect_true(grepl("\u274c `report/results/summary.csv`", s, fixed = TRUE))
})

test_that("a threshold changed after the first result is flagged", {
  p <- copy_fixture("p3-form")
  f <- file.path(p, "log.md")
  writeLines(c(readLines(f),
    "2026-11-16 | CHANGE | plan.tree.1a | kill threshold changed to >= .85 | after the run | author"), f)
  s <- check_sheet(p)
  expect_true(grepl("\u7d50\u679c\u5f8c\u6539\u9580\u6abb", s, fixed = TRUE))
})

test_that("the sheet copes with a project that has no draft yet", {
  s <- check_sheet(copy_fixture("p1-explore"))
  expect_true(grepl("\u6c92\u6709\u5c0f\u6578\u6216\u767e\u5206\u6bd4", s, fixed = TRUE))
  s2 <- check_sheet(copy_fixture("p2-decided"))
  expect_true(grepl("2026-11-26 \u51cd\u7d50", s2, fixed = TRUE))
  expect_true(any(grepl("\u9084\u6c92\u51cd\u7d50", export_warnings(copy_fixture("p2-decided")))))
  expect_true(any(grepl("report/data", export_warnings(copy_fixture("p2-decided")))))
})

test_that("packages hold the right files and leave the project alone", {
  p <- copy_fixture("p3-form")
  dir.create(file.path(p, ".git"))
  writeLines("secret", file.path(p, ".git", "config"))
  writeLines("x", file.path(p, ".Rhistory"))
  before <- tools::md5sum(list.files(p, recursive = TRUE, all.files = TRUE, full.names = TRUE))

  z <- tempfile(fileext = ".zip")
  export_project(p, z, "review", today = as.Date("2026-12-03"))
  inside <- zip::zip_list(z)$filename
  top <- "p3-form-review-20261203/"
  expect_true(all(paste0(top, c("plan.md", "log.md", "paper/main.qmd", "report/VERSION",
                                "CHECKLIST.md", "README.md", "MANIFEST.tsv")) %in% inside))
  expect_false(any(grepl("\\.git|\\.Rhistory", inside)))

  out <- tempfile()
  zip::unzip(z, exdir = out)
  man <- utils::read.delim(file.path(out, top, "MANIFEST.tsv"), stringsAsFactors = FALSE)
  expect_equal(unname(tools::md5sum(file.path(out, top, man$path))), man$md5)

  z2 <- tempfile(fileext = ".zip")
  export_project(p, z2, "supplement", today = as.Date("2026-12-03"))
  inside2 <- zip::zip_list(z2)$filename
  files2 <- inside2[!grepl("/$", inside2)]
  expect_true(all(grepl("^p3-form-supplement-20261203/(report/|figures/|README.md|MANIFEST.tsv)", files2)))
  expect_false(any(grepl("plan.md|log.md|paper/", files2)))

  after <- tools::md5sum(list.files(p, recursive = TRUE, all.files = TRUE, full.names = TRUE))
  expect_equal(after, before)
})

test_that("a FREEZE line in log.md counts as frozen", {
  d <- tempfile(); dir.create(file.path(d, "report"), recursive = TRUE)
  writeLines("v1 2026-01-01 first run", file.path(d, "report", "VERSION"))
  expect_false(report_frozen(d))
  writeLines(c("2026-01-01 | FREEZE | report | v1 frozen | gate | mentor"), file.path(d, "log.md"))
  expect_true(report_frozen(d))
  cat("2026-01-02 | REOPEN | report | new leaf | author | mentor\n", file = file.path(d, "log.md"), append = TRUE)
  expect_false(report_frozen(d))
})

test_that("the checks read the manuscript once: no returned Word text, no translation", {
  p <- copy_fixture("p3-form")
  before <- manuscript_text(p)
  dir.create(file.path(p, "paper", "returned"))
  writeLines("Old sentence with 0.123 and a heading.", file.path(p, "paper", "returned", "20261204-1530-x.md"))
  writeLines(c("---", "lang: en", "---", "Translated 0.456."), file.path(p, "paper", "main.en.qmd"))
  expect_identical(manuscript_text(p), before)
})

test_that("a main.qmd without a YAML header reads as no settings", {
  f <- tempfile(fileext = ".qmd"); writeLines(c("# Title", "", "Text."), f)
  expect_identical(front_matter(f), list())
  expect_equal(word_format(f), "docx")
  expect_equal(word_floats(f), "pages")
})
