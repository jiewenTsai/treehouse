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
  h <- as.character(kitDesign::kit_safe_markdown(x))
  expect_match(h, "\\[P(X_i = k \\mid \\theta) = a_{il}(\\theta - b_{il}) \\tag{1}\\]", fixed = TRUE)
  expect_match(h, "\\[\\log \\frac{P}{Q} = x_{1}\\]", fixed = TRUE)
  expect_match(h, '<span class="kit-math">\\(a_{il}\\)</span>', fixed = TRUE)
  expect_match(h, "<code>$a_b$</code>", fixed = TRUE)
  expect_match(h, "costs $5 and $6.", fixed = TRUE)
  expect_match(h, "$$ code $$", fixed = TRUE)
  expect_match(h, "\\[x&lt;y\\]", fixed = TRUE)
  expect_false(grepl("THMATH", h))
})

test_that("paper_labels reads captions and notes of images, tables and chunks", {
  d <- tempfile(); dir.create(file.path(d, "paper"), recursive = TRUE)
  writeLines(c(
    "![Bias by sample size](../figures/fig1-bias.png){#fig-bias apa-note=\"Lines are medians.\"}",
    "| a | b |", "|---|---|", "| 1 | 2 |",
    ": Coverage by condition {#tbl-cover apa-note=\"Nominal 95%.\"}",
    "```{r}", "#| label: fig-rmse", "#| fig-cap: \"RMSE by method\"",
    "#| apa-note: \"Lower is better.\"", "plot(1)", "```"),
    file.path(d, "paper", "main.qmd"))
  l <- paper_labels(d)
  expect_equal(l$caption[l$key == "fig1-bias"], "Bias by sample size")
  expect_equal(l$note[l$key == "fig-bias"], "Lines are medians.")
  expect_equal(l$caption[l$key == "tbl-cover"], "Coverage by condition")
  expect_equal(l$note[l$key == "tbl-cover"], "Nominal 95%.")
  expect_equal(l$caption[l$key == "fig-rmse"], "RMSE by method")
  expect_equal(l$note[l$key == "fig-rmse"], "Lower is better.")
  expect_equal(paper_label_for(l, "fig2-rmse")$caption, "RMSE by method")
  expect_null(paper_label_for(l, "fig-none"))
  expect_equal(unname(paper_notes(d)["tbl-cover"]), "Nominal 95%.")
})

test_that("paper_equations finds display formulas with labels and tags", {
  d <- tempfile(); dir.create(file.path(d, "paper"), recursive = TRUE)
  writeLines(c("Text $x$ inline.", "", "$$", "P(x) = \\frac{1}{1+e^{-a(\\theta-b)}} \\tag{1}", "$$ {#eq-2pl}",
               "", "```", "$$ not this $$", "```", "", "$$ y = x $$"),
             file.path(d, "paper", "main.qmd"))
  e <- paper_equations(d)
  expect_equal(nrow(e), 2)
  expect_equal(e$label, c("eq-2pl", ""))
  expect_equal(e$tag[1], "1")
})

test_that("an equation card reads its symbols and checks for them", {
  d <- tempfile(); dir.create(file.path(d, "report", "objects"), recursive = TRUE)
  writeLines(c("---", "kind: equation", "caption: Two-parameter model", "symbols:",
               "  \\theta_j: ability of person j", "  a_{i}: slope of item i", "---",
               "$$P = 1$$"), file.path(d, "report", "objects", "eq-2pl.md"))
  c1 <- object_cards(d)[[1]]
  expect_equal(unname(c1$symbols["a_{i}"]), "slope of item i")
  expect_true(any(vapply(c1$checks, function(k) k$has && grepl("symbols", k$title), TRUE)))
  writeLines(c("---", "kind: equation", "---", "$$P = 1$$"), file.path(d, "report", "objects", "eq-2pl.md"))
  c2 <- object_cards(d)[[1]]
  expect_false(any(vapply(c2$checks, function(k) k$has && grepl("symbols", k$title), TRUE)))
  expect_equal(object_symbols(c("x: a value", "no colon")), c(x = "a value"))
})

test_that("symbols keep keys YAML would read as logicals", {
  h <- c("kind: equation", "symbols:", "  n: number of items", "  \\hat\\theta: estimate",
         "  - y: \"a response\"", "leaf: 1a")
  s <- object_symbols_lines(h)
  expect_equal(names(s), c("n", "\\hat\\theta", "y"))
  expect_equal(unname(s[3]), "a response")
  expect_length(object_symbols_lines("kind: table"), 0)
})

test_that("paper_bare_math finds symbols written as plain text", {
  d <- tempfile(); dir.create(file.path(d, "paper"), recursive = TRUE)
  writeLines(c("---", "title: x_y", "---",
    "Let c_ik = s_ik and λ_i be the slope.", "Already $c_{ik}$ and \\(a_i\\).",
    "See `leaf_3a.R`, report/leaf_3a.R and [@cai_2011] {#sec-x_y}.",
    "```{r}", "a_i <- 1", "```", "$$", "a_{il}", "$$", "Plain words only."),
    file.path(d, "paper", "main.qmd"))
  b <- paper_bare_math(d)
  expect_equal(nrow(b), 1)
  expect_equal(b$line, 4L)
  expect_equal(b$hits, "c_ik s_ik λ_i")
  expect_match(bare_math_prompt(b), "$c_{ik}$", fixed = TRUE)
  expect_match(as.character(bare_math_ui(b)), "LaTeX")
  expect_null(bare_math_ui(b[0, ]))
})

test_that("symbols typed as text are shown as math, code and math left alone", {
  x <- paste0("a_il and m_i + 1, θ, λ_i, s_{l−1}, θ̂_j, Σ; ",
              "`a_b` $c_{ik}$ [link](f_a.md)\n```\nx_1 <- 2\n```")
  y <- bare_to_tex(x)
  expect_match(y, "$a_{il}$ and $m_{i}$ + 1, $\\theta$, $\\lambda_{i}$, $s_{l-1}$, $\\hat{\\theta}_{j}$, $\\Sigma$;", fixed = TRUE)
  expect_match(y, "`a_b` $c_{ik}$ [link](f_a.md)\n```\nx_1 <- 2\n```", fixed = TRUE)
  expect_identical(bare_to_tex("no symbols here"), "no symbols here")
  expect_identical(bare_to_tex(NA_character_), NA_character_)
})
