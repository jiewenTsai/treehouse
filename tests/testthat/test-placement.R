test_that("placement is written, read and compared with the draft", {
  d <- tempfile(); dir.create(file.path(d, "paper"), recursive = TRUE)
  expect_length(read_placement(d), 0)
  set_placement(d, "fig-steps", "appendix")
  set_placement(d, "tbl-items", "off")
  set_placement(d, "fig-steps", "main")
  v <- read_placement(d)
  expect_equal(v[["fig-steps"]], "main")
  expect_equal(v[["tbl-items"]], "off")
  expect_error(set_placement(d, "x", "nowhere"))
  expect_error(set_placement(d, "a b", "main"))
  writeLines(c("# Results", "![Steps](../figures/fig-steps.png){#fig-steps}",
               "$$ x $$ {#eq-one}", "# Appendix", ": Items {#tbl-items}"),
             file.path(d, "paper", "main.qmd"))
  now <- paper_placement(d, c("fig-steps", "tbl-items", "eq-one", "eq-two"))
  expect_equal(unname(now), c("main", "appendix", "main", "off"))
  ui <- as.character(placement_ui("tbl-items", c(`tbl-items` = "off"), c(`tbl-items` = "appendix")))
  expect_match(ui, "th-place-on")
  expect_match(ui, "th-place-diff")
  expect_null(placement_ui(""))
})

test_that("objects in a file of floats are placed by the order of that file", {
  d <- withr::local_tempdir(); dir.create(file.path(d, "paper"))
  writeLines(c("# Results", "See @tbl-a and [A1](#apptbl-A1).", "{{< include app.qmd >}}",
               "{{< include figures-tables.qmd >}}"), file.path(d, "paper", "main.qmd"))
  writeLines(c("# Appendix", "<!-- @tbl-old is a note -->", "As @tbl-a shows, [A1](#apptbl-A1), [A2](#apptbl-A2)."),
             file.path(d, "paper", "app.qmd"))
  writeLines(c("::: {#tbl-a}", "| x |", "|---|", "| 1 |", ":::",
               "::: {#apptbl-A2}", "| y |", "|---|", "| 2 |", ":::",
               "::: {#apptbl-A1}", "| z |", "|---|", "| 3 |", ":::"),
             file.path(d, "paper", "figures-tables.qmd"))
  writeLines("::: {#tbl-gone}\n| q |\n|---|\n| 0 |\n:::", file.path(d, "paper", "_old_copy.qmd"))
  now <- paper_placement(d, c("tbl-a", "apptbl-A1", "apptbl-A2", "tbl-gone"))
  expect_equal(unname(now), c("main", "appendix", "appendix", "off"))
  # tables take their label from the div; a part main does not include is left out
  labs <- vapply(paper_tables(d), function(t) t$label, "")
  expect_equal(labs, c("tbl-a", "apptbl-A2", "apptbl-A1"))
})

test_that("code shown in the draft is found, with its label when it has one", {
  d <- withr::local_tempdir(); dir.create(file.path(d, "paper"))
  writeLines(c("# Method", "```{r}", "x <- 1", "```", "::: {#lst-fit}", "```r", "fit(x)", "```", ":::",
               "```", "plain()", "```", "::: {#alg-em}", "1. E step", "2. M step", ":::"),
             file.path(d, "paper", "main.qmd"))
  b <- paper_code_blocks(d)
  expect_equal(b$label, c("lst-fit", "", "alg-em"))
  expect_equal(b$kind, c("code", "code", "algorithm"))
  expect_equal(b$text[1], "fit(x)")
})

test_that("an anchor line just before a table labels it", {
  d <- withr::local_tempdir(); dir.create(file.path(d, "paper"))
  writeLines(c("::: {#tbl-a}", "| x |", "|---|", "| 1 |", ":::", "", "[]{#lr-a}", "", "| y |", "|---|", "| 2 |"),
             file.path(d, "paper", "main.qmd"))
  expect_equal(vapply(paper_tables(d), function(t) t$label, ""), c("tbl-a", "lr-a"))
})
