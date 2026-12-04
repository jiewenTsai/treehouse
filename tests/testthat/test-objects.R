test_that("object cards are read and traced by kind", {
  path <- withr::local_tempdir()
  dir.create(file.path(path, "report", "objects"), recursive = TRUE)
  dir.create(file.path(path, "R"))
  writeLines(c("f <- function(x) {", "  x + 1", "}"), file.path(path, "R", "sim.R"))
  writeLines("stopifnot(TRUE)", file.path(path, "report", "check-eq1.R"))
  writeLines(c("a,b", "1,2"), file.path(path, "report", "bias.csv"))
  card <- function(name, ...) writeLines(c(...), file.path(path, "report", "objects", paste0(name, ".md")))
  card("eq-1", "---", "kind: equation", "caption: The score is unbiased", "note: For the 2PL.",
       "leaf: 2a", "script: report/check-eq1.R", "---", "$$E(\\hat\\theta) = \\theta$$")
  card("eq-2", "---", "caption: No check yet", "---", "$$a = b$$")
  card("alg-1", "---", "source: R/sim.R", "---", "1. start", "2. stop")
  card("code-1", "---", "kind: code", "source: R/sim.R:1-2", "---")
  card("code-2", "---", "kind: code", "source: R/sim.R:2-9", "---")
  card("tbl-bias", "---", "kind: table", "source: report/bias.csv", "script: R/sim.R", "note: Bias in logits.", "---")
  cs <- object_cards(path)
  by <- setNames(cs, vapply(cs, function(c) c$label, ""))
  expect_equal(by[["eq-1"]]$kind, "equation")
  expect_true(by[["eq-1"]]$ok)
  expect_equal(by[["eq-1"]]$leaf, "2a")
  expect_equal(by[["eq-2"]]$kind, "equation")       # from the label
  expect_false(by[["eq-2"]]$ok)                      # no check script
  expect_equal(by[["alg-1"]]$kind, "algorithm"); expect_true(by[["alg-1"]]$ok)
  expect_true(by[["code-1"]]$ok)
  expect_equal(object_code(path, by[["code-1"]]), "f <- function(x) {\n  x + 1")
  expect_false(by[["code-2"]]$ok)                    # the lines ran off the file
  expect_true(by[["tbl-bias"]]$ok)
  h <- as.character(object_block(path, by[["tbl-bias"]]))
  expect_match(h, "Bias in logits.", fixed = TRUE)
  expect_match(as.character(object_block(path, by[["code-2"]])), "缺")
})

test_that("apa-note in the manuscript is found for figures and tables", {
  path <- withr::local_tempdir()
  dir.create(file.path(path, "paper"))
  writeLines(c(
    "![Bias by size](../figures/fig-bias.png){#fig-bias apa-note=\"Lines are medians.\"}",
    "",
    "| a | b |", "|---|---|", "| 1 | 2 |", "",
    ": Coverage {#tbl-cov apa-note=\"Nominal is .95.\"}",
    "```{r}", "#| label: tbl-fit", "#| apa-note: \"Fit by model.\"", "```"),
    file.path(path, "paper", "figures-tables.qmd"))
  n <- paper_notes(path)
  expect_equal(n[["fig-bias"]], "Lines are medians.")
  expect_equal(n[["tbl-cov"]], "Nominal is .95.")
  expect_equal(n[["tbl-fit"]], "Fit by model.")
  t <- paper_tables(path)[[1]]
  expect_equal(t$caption, "Coverage"); expect_equal(t$note, "Nominal is .95."); expect_equal(t$label, "tbl-cov")
  expect_null(object_note(NA))
  expect_match(as.character(object_note("NoNote Plain.")), "Plain.", fixed = TRUE)
})

test_that("LaTeX survives the Markdown and is marked for MathJax", {
  x <- paste("Model $$ P(X_i = k \\mid \\theta) = a_{il}(\\theta - b_{il}) \\tag{1} $$",
             "", "$$", "\\log \\frac{P}{Q} = x_{1}", "$$", "",
             "where $a_{il}$ is *x*, `$a_b$` is code, costs $5 and $6.", "",
             "```", "$$ code $$", "```", "\\(b_{il}\\) and \\[x<y\\]", sep = "\n")
  h <- as.character(safe_markdown(x))
  expect_match(h, "\\[P(X_i = k \\mid \\theta) = a_{il}(\\theta - b_{il}) \\tag{1}\\]", fixed = TRUE)
  expect_match(h, "\\[\\log \\frac{P}{Q} = x_{1}\\]", fixed = TRUE)
  expect_match(h, '<span class="th-math">\\(a_{il}\\)</span>', fixed = TRUE)
  expect_match(h, "<code>$a_b$</code>", fixed = TRUE)
  expect_match(h, "costs $5 and $6.", fixed = TRUE)
  expect_match(h, "$$ code $$", fixed = TRUE)
  expect_match(h, "\\[x&lt;y\\]", fixed = TRUE)
  expect_false(grepl("THMATH", h))
})
