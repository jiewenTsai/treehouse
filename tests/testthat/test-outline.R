# headings against the tree: built in a temp copy of a fixture

outline_fixture <- function(report) {
  d <- file.path(tempfile("oc"), "p")
  dir.create(d, recursive = TRUE)
  file.copy(list.files(system.file("fixtures", "p3-form", package = "treehouse"), full.names = TRUE),
            d, recursive = TRUE)
  writeLines(report, file.path(d, "paper", "report.qmd"))
  d
}

test_that("the fixture's headings follow its tree", {
  p <- read_project(system.file("fixtures", "p3-form", package = "treehouse"))
  oc <- outline_check(p)
  expect_equal(nrow(oc$issues), 0)
  expect_equal(oc$headings$label[oc$node[["2a"]]], "With 100 cases")
  expect_true(is.na(oc$node[["3a"]]))
})

test_that("missing, misplaced and verdict-like headings are listed", {
  d <- outline_fixture(c("# Results", "",
    "## Polychoric against Pearson {#claim-2}", "",
    "### With 300 cases {#leaf-2b}", "", "x", "",
    "### With 100 cases {#leaf-2a}", "", "x (@fig-accuracy, @tbl-outcomes).", "",
    "## Pearson kept too few factors, and every error was too few {#claim-1}", "",
    "### Only one {#leaf-9z}", "",
    "## Something else", "", "y"))
  oc <- outline_check(read_project(d))
  txt <- paste(oc$issues$where, oc$issues$what)
  expect_true(any(grepl("claim-3", txt)))                    # no heading
  expect_true(any(grepl("leaf-1a", txt)))                    # leaf missing
  expect_true(any(grepl("9z", txt)))                         # not in tree
  expect_true(any(grepl("Something else", txt)))             # no node
  expect_true(any(grepl("too few factors", txt) & grepl("判定", txt)))  # verdict-like
  expect_true(any(grepl("fig-accuracy", txt)))               # two objects
  expect_true(any(grepl("順序", txt)))               # order
  expect_true(any(grepl("report.qmd:15 ", oc$issues$where)))  # line numbers
})

test_that("a one-leaf claim needs no leaf heading, and comments keep line numbers", {
  d <- outline_fixture(c("<!-- a", "comment -->", "# Results", "",
    "## Estimation {#claim-3}", "", "### Warnings {#leaf-3a}"))
  oc <- outline_check(read_project(d))
  hit <- oc$issues[grepl("leaf-3a|Warnings", oc$issues$where), ]
  expect_true(any(grepl("report.qmd:7 ", hit$where)))
  expect_true(grepl("一片葉子", hit$what[1]))
})

test_that("numbering is not part of a label", {
  expect_equal(heading_key("伍、研究結果"), heading_key("研究結果"))
  expect_equal(heading_key("一、$a_{il}$ 的意義"), heading_key("a_il的意義"))
  expect_equal(heading_key("2.1 Accuracy"), "accuracy")
})
