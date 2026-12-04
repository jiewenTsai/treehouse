test_that("files kept where treehouse does not look are found, by place", {
  path <- withr::local_tempdir()
  mk <- function(f) { dir.create(dirname(file.path(path, f)), recursive = TRUE, showWarnings = FALSE)
                      writeLines("x", file.path(path, f)) }
  for (f in c("plan.md", "log.md", "report/VERSION", "report/derived.md",
              "02_inputs/report/v3/CHECKS.md", "02_inputs/report/v3/est.csv",
              "03_drafts/v2/GATES_20261204.md", "03_drafts/v2/01_intro.md",
              "03_drafts/v2/figures/fig1.png", "plan.md.bak_20261201",
              "analysis/plots/fig9.png", "figures/fig-ok.png", "literature/x.png",
              "02_inputs/manuscript/v6.tex")) mk(f)
  lc <- layout_check(path)
  expect_setequal(lc$kind, c("report", "gates", "drafts", "copies", "images", "source"))
  expect_equal(lc$where[lc$kind == "report"], "02_inputs/report/")
  expect_equal(lc$n[lc$kind == "report"], 2)
  expect_equal(lc$where[lc$kind == "images"], "analysis/plots/")   # drafts' images go with the drafts
  p <- layout_prompt(lc)
  expect_match(p, "references/files.md", fixed = TRUE)
  expect_match(p, "02_inputs/report/", fixed = TRUE)
  h <- as.character(layout_ui(lc))
  expect_match(h, "data-prompt", fixed = TRUE)
  expect_false(grepl("data-prompt", as.character(layout_ui(lc, busy = TRUE)), fixed = TRUE))
  expect_null(layout_ui(layout_check(system.file("fixtures", "p3-form", package = "treehouse"))))
})

test_that("a report without VERSION is named", {
  path <- withr::local_tempdir()
  dir.create(file.path(path, "report"))
  writeLines("a,b", file.path(path, "report", "t.csv"))
  expect_equal(layout_check(path)$kind, "version")
})

test_that("treehouse reads what mentor's files.md writes", {
  spec <- Sys.getenv("MENTOR_FILES_MD",
    file.path(testthat::test_path(), "..", "..", "..", "mentor-skill", "skills", "mentor", "references", "files.md"))
  skip_if_not(file.exists(spec), "mentor-skill's files.md is not at hand")
  txt <- paste(readLines(spec, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  for (x in layout_paths) expect_true(grepl(x, txt, fixed = TRUE), info = x)
  for (k in layout_plan_keys) expect_true(grepl(paste0("\n", k, ":"), txt, fixed = TRUE), info = k)
  for (g in layout_gate_rows) expect_true(grepl(paste0("| ", g), txt, fixed = TRUE), info = g)
  # the plan header and gate table of files.md are read as written
  block <- regmatches(txt, regexpr("(?s)```\n# plan:.*?```", txt, perl = TRUE))
  gates <- regmatches(txt, regexpr("(?s)```\n\\| Gate .*?```", txt, perl = TRUE))
  lines <- strsplit(gsub("```", "", paste(block, gates, sep = "\n")), "\n")[[1]]
  f <- tempfile(fileext = ".md"); writeLines(lines, f)
  pl <- read_plan(f)
  expect_equal(pl$gates$state[pl$gates$gate == "1"], "pass")
  expect_equal(pl$gates$state[pl$gates$gate == "decision"], "GO")
  # an object card as files.md shows it
  card <- regmatches(txt, regexpr("(?s)```\n---\nkind:.*?```", txt, perl = TRUE))
  d <- withr::local_tempdir(); dir.create(file.path(d, "report", "objects"), recursive = TRUE)
  writeLines(strsplit(gsub("```", "", card), "\n")[[1]][-1], file.path(d, "report", "objects", "eq-1.md"))
  c1 <- object_cards(d)[[1]]
  expect_equal(c1$kind, "equation"); expect_equal(c1$leaf, "2a")
  expect_equal(c1$source, "report/bias.csv")
})

test_that("backup copies and long working files ask for a tidy", {
  path <- withr::local_tempdir()
  mk <- function(f, n = 1) { dir.create(dirname(file.path(path, f)), recursive = TRUE, showWarnings = FALSE)
                             writeLines(rep("x", n), file.path(path, f)) }
  for (f in c("plan.md", "report/VERSION", "report/CHECKS.md", "report/CHECKS_v20261204b.md",
              "report/check_v7_20261204.R", "paper/main.qmd", "paper/_backup_r15/main.qmd",
              "paper/ROUND16_CHANGES.md", "analysis/run.R.bak")) mk(f)
  mk("tests.md", 400)
  lc <- layout_check(path)
  expect_true(all(c("copies", "long") %in% lc$kind))
  expect_true("paper/_backup_r15/" %in% lc$where)
  cp <- paste(lc$files[lc$kind == "copies"], collapse = " ")
  expect_match(cp, "CHECKS_v20261204b.md", fixed = TRUE)
  expect_match(cp, "ROUND16_CHANGES.md", fixed = TRUE)
  expect_false(grepl("check_v7_20261204.R", cp, fixed = TRUE))  # a dated script, not a copy
  expect_equal(lc$where[lc$kind == "long"], "tests.md")
  p <- layout_prompt(lc)
  expect_match(p, "archive/", fixed = TRUE)
  expect_match(p, "400", fixed = TRUE)
})

test_that("a field that keeps its old values is flagged, a long table row is not", {
  d <- withr::local_tempdir()
  writeLines(c("# plan", paste0("Gate notes: ", strrep("x", 1200)), paste0("| a | ", strrep("y", 1200), " |")),
             file.path(d, "plan.md"))
  writeLines(paste0("next: ", strrep("z", 1100)), file.path(d, "status.yaml"))
  lc <- layout_check(d)
  long <- lc[lc$kind == "long", ]
  expect_setequal(long$where, c("plan.md", "status.yaml"))
  expect_match(long$files[long$where == "plan.md"], "第 2 行")
})

test_that("table rows do not count toward a long plan", {
  d <- withr::local_tempdir()
  writeLines(c("# plan", rep("1 | a | b | c", 400), paste0("x", 1:20)), file.path(d, "plan.md"))
  lc <- layout_check(d)
  expect_false(any(lc$kind == "long"))
  writeLines(c("# plan", paste0("line ", 1:320)), file.path(d, "plan.md"))
  expect_true(any(layout_check(d)$kind == "long"))
})

test_that("a dated file the manuscript names is not a copy", {
  d <- withr::local_tempdir(); dir.create(file.path(d, "paper")); dir.create(file.path(d, "analysis"))
  writeLines("x", file.path(d, "analysis", "run.R"))
  writeLines("x", file.path(d, "analysis", "run_v20261126.R"))
  writeLines("x", file.path(d, "analysis", "run_v20261117.R"))
  writeLines("Scripts: `run_v20261126.R`.", file.path(d, "paper", "main.qmd"))
  lc <- layout_check(d)
  expect_match(lc$files[lc$kind == "copies"], "run_v20261117")
  expect_false(grepl("run_v20261126", lc$files[lc$kind == "copies"]))
})
