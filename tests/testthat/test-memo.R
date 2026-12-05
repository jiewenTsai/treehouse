# project_memo(): a check runs once per change of the project's files,
# whatever else changed (another project, the busy flag, another tab)

test_that("a check runs once per files signature", {
  th_state$memo$clear()
  on.exit(th_state$memo$clear())
  dir <- withr::local_tempdir()
  counted <- kitDesign::kit_count_calls(function(path) length(list.files(path)))
  p <- list(path = dir, sig = "sig-1", busy = FALSE)
  run <- function(p) project_memo(p, "layout", function() counted$fn(p$path))

  run(p)
  run(p)                       # a second browser tab
  p$busy <- TRUE
  run(p)                       # only the busy flag changed
  expect_equal(counted$n(), 1L)

  p$sig <- "sig-2"             # the files changed
  run(p)
  expect_equal(counted$n(), 2L)
})

test_that("the step and the extra part are in the key", {
  th_state$memo$clear()
  on.exit(th_state$memo$clear())
  counted <- kitDesign::kit_count_calls(function(x) x)
  p <- list(path = "/x", sig = "s")
  project_memo(p, "manuscript", function() counted$fn("a"), extra = "main.qmd")
  project_memo(p, "manuscript", function() counted$fn("b"), extra = "main-en.qmd")
  project_memo(p, "bare_math", function() counted$fn("c"))
  expect_equal(counted$n(), 3L)
  expect_equal(project_memo(p, "manuscript", function() counted$fn("z"), extra = "main.qmd"), "a")
  expect_equal(counted$n(), 3L)
})

test_that("without a signature nothing is kept", {
  th_state$memo$clear()
  on.exit(th_state$memo$clear())
  counted <- kitDesign::kit_count_calls(function() 1)
  p <- list(path = "/x", sig = "")
  project_memo(p, "layout", counted$fn)
  project_memo(p, "layout", counted$fn)
  expect_equal(counted$n(), 2L)
  expect_equal(th_state$memo$size(), 0L)
})

test_that("load_all_projects gives each project its files signature", {
  th_state$memo$clear()
  on.exit(th_state$memo$clear())
  withr::local_options(treehouse.registry = tempfile(fileext = ".yaml"))
  proj <- withr::local_tempdir()
  writeLines(c("# Plan", "", "## Phase", "", "explore"), file.path(proj, "plan.md"))
  add_project(proj, "p")
  ps <- load_all_projects()
  expect_identical(ps[["p"]]$sig, files_signature(list_projects()$path))
})
