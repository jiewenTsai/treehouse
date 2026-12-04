copy_fixture <- function(name) {
  d <- withr::local_tempdir(.local_envir = parent.frame())
  file.copy(system.file("fixtures", name, package = "treehouse"), d, recursive = TRUE)
  file.path(d, name)
}

test_that("the rigor level sets which steps are optional", {
  path <- copy_fixture("p1-explore")
  p <- read_project(path)
  expect_equal(paper_rigor(p), "standard")           # plan.md does not say
  s <- flow_steps(p)
  expect_true(all(c("idea", "dots", "adversarial") %in% s$id[s$optional]))
  expect_false(any(c("plan", "gate1", "kill", "write", "word") %in% s$id[s$optional]))

  rigor_set(path, "light")
  expect_match(grep("^Rigor:", read_lines_utf8(file.path(path, "plan.md")), value = TRUE), "^Rigor: light")
  p <- read_project(path)
  expect_equal(paper_rigor(p), "light")
  expect_true("leaves" %in% flow_steps(p)$id[flow_steps(p)$optional])
  expect_true(any(p$log$type == "DECISION" & p$log$part == "plan.rigor"))
  expect_false(rigor_set(path, "light"))              # no change, no new line
  rigor_set(path, "strict")
  expect_equal(sum(grepl("^Rigor:", read_lines_utf8(file.path(path, "plan.md")))), 1)
  s <- flow_steps(read_project(path))
  expect_setequal(s$id[s$optional], c("idea", "polish", "close"))
})

test_that("an optional step can be skipped with a reason and taken back", {
  path <- copy_fixture("p1-explore")
  rigor_set(path, "light")
  expect_error(step_skip(path, "kill", "no time"), "必填")   # required
  expect_error(step_skip(path, "leaves", ""), "為什麼")  # no reason
  step_skip(path, "leaves", "abstract only | short")
  p <- read_project(path)
  s <- flow_steps(p)
  expect_true(s$skipped[s$id == "leaves"])
  expect_equal(step_skips(p), "leaves")
  expect_equal(p$log$why[p$log$type == "SKIP"], "abstract only | short")  # the pipe is kept
  h <- as.character(flow_ui(p, 1))
  expect_match(h, "th-step-skipped", fixed = TRUE)
  expect_match(h, "step_skip", fixed = TRUE)
  step_skip(path, "leaves", undo = TRUE)
  expect_false(flow_steps(read_project(path))$skipped[s$id == "leaves"])
})

test_that("the current step passes over optional steps that were left behind", {
  path <- copy_fixture("p1-explore")
  s <- flow_steps(read_project(path))
  expect_false(s$done[s$id == "idea"])                # no framing chosen
  expect_false(s$current[s$id == "idea"])             # but the plan is made
  expect_equal(s$id[s$current], "kill")
  # a framing chosen is the idea step done
  writeLines("# Framing\n1 Known puzzle", file.path(path, "framing.md"))
  expect_true(flow_steps(read_project(path))$done[2])
})

test_that("a gate marked skipped counts as skipped, and shows so", {
  expect_equal(gate_kind("skipped (light)"), "skip")
  expect_match(gate_text("4", "skipped"), "跳過")
})
