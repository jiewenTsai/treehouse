fx <- function(name) system.file("fixtures", name, package = "treehouse")
today <- as.Date("2026-12-03")

test_that("p1: explore, day 6, kill leaf running, no decision", {
  p <- read_project(fx("p1-explore"), today = today)
  expect_equal(p$state, "ok")
  expect_equal(p$plan$phase$number, 1L)
  expect_equal(p$plan$phase$day, 6L)
  expect_true(is.na(p$plan$decision$exit))
  expect_equal(p$leaves$id, c("1a", "1b", "2a", "3a", "3b"))
  expect_equal(p$leaves$id[p$leaves$kill], "3a")
  expect_equal(p$leaves$state[p$leaves$id == "3a"], "running")
  expect_equal(p$plan$gates$state[1], "pass")
  expect_length(p$mismatches, 0)
  expect_equal(countdown_status(p)$level, "ok")
  expect_equal(nrow(trace_figures(p$path)), 0)  # no figures yet
  expect_type(project_problems(p), "character")
})

test_that("p2: NARROW decision, day 10", {
  p <- read_project(fx("p2-decided"), today = today)
  expect_equal(p$plan$phase$day, 10L)
  expect_equal(p$plan$decision$exit, "NARROW")
  expect_equal(p$leaves$id[p$leaves$kill], "2a")
  expect_setequal(unique(p$leaves$state),
                  c("todo", "passed", "inconclusive", "running", "dropped"))
  expect_length(p$mismatches, 0)
  expect_true(all(trace_figures(p$path)$ok))
})

test_that("p3: form phase, Gate 4 failed, diagram has no image", {
  p <- read_project(fx("p3-form"), today = today)
  expect_equal(p$plan$phase$number, 2L)
  expect_equal(p$plan$decision$exit, "GO")
  expect_match(p$plan$gates$state[p$plan$gates$gate == "4"], "^fail")
  expect_null(countdown_status(p))
  expect_match(p$next_action, "D18")
  tf <- trace_figures(p$path)
  expect_true(tf$ok[tf$stem == "fig2-accuracy"])
  expect_false(tf$ok[tf$stem == "fig1-design"])
})

test_that("countdown flags a late decision point and a run past day 21", {
  p <- read_project(fx("p1-explore"), today = as.Date("2026-12-08"))
  expect_equal(countdown_status(p)$level, "late")
  p <- read_project(fx("p1-explore"), today = as.Date("2026-12-25"))
  expect_equal(countdown_status(p)$level, "over")
})

test_that("a status.yaml that disagrees with plan.md is reported", {
  d <- tempfile(); dir.create(d)
  file.copy(list.files(fx("p2-decided"), full.names = TRUE), d, recursive = TRUE)
  s <- yaml::read_yaml(file.path(d, "status.yaml"))
  s$decision <- "GO"
  s$leaves[["2a"]]$kill <- FALSE
  s$leaves[["1b"]]$kill <- TRUE
  yaml::write_yaml(s, file.path(d, "status.yaml"))
  p <- read_project(d, today = today)
  expect_true(any(grepl("decision", p$mismatches)))
  expect_true(any(grepl("kill leaf", p$mismatches)))
  expect_equal(p$plan$decision$exit, "NARROW")  # plan.md wins
})

test_that("log lines parse into six fields", {
  lg <- read_log(file.path(fx("p2-decided"), "log.md"))
  expect_gt(nrow(lg), 10)
  expect_true(all(lg$type %in% c("DECISION", "CHANGE", "FREEZE", "REOPEN",
                                 "REREAD", "TEST", "NOTE", "STATUS")))
  expect_true(any(lg$type == "DECISION" & grepl("NARROW", lg$what)))
})
