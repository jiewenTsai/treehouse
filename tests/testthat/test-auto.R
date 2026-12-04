test_that("auto-run sends the next step and stops where the author is needed", {
  withr::local_options(treehouse.home = withr::local_tempdir())
  path <- system.file("fixtures", "p3-form", package = "treehouse")
  dir <- chat_dir(path)
  turn <- function(n, step, status = "done", origin = "user", ...)
    write_json_file(list(turn = n, prompt = "x", status = status, step = step,
                         origin = origin, ...), turn_files(dir, n)$meta)
  sent <- list()
  local_mocked_bindings(chat_send = function(path, prompt, ..., step = NULL, origin = "user") {
    n <- sprintf("%04d", length(chat_turns(dir)) + 1)
    sent[[length(sent) + 1]] <<- list(prompt = prompt, step = step, origin = origin)
    turn(n, step, origin = origin); n
  })

  turn("0001", "write")
  auto_check(); expect_length(sent, 0)          # off: nothing happens

  auto_set(path, TRUE)
  auto_check(); expect_length(sent, 0)          # turning it on sends nothing by itself
  turn("0002", "write")                         # the author runs a step
  auto_check()
  expect_length(sent, 0)                        # the next step is optional at this rigor:
  expect_match(auto_get(dir)$note, "\u9078\u586b") # the author decides
  local_mocked_bindings(paper_rigor = function(p) "strict")
  turn("0003", "write")
  auto_check()
  expect_length(sent, 1)                        # write is done, so the next step goes
  expect_equal(sent[[1]]$step, "adversarial")
  expect_equal(sent[[1]]$origin, "auto")
  expect_match(sent[[1]]$prompt, "adversarial-report.md", fixed = TRUE)
  auto_check(); expect_length(sent, 1)          # same turn: not sent twice

  # the auto turn ended but the step is not done: wait for the author
  turn("0005", NA, origin = "user")
  auto_check()
  expect_length(sent, 1)
  a <- auto_get(dir)
  expect_true(a$on); expect_match(a$note, "看對話")

  # a refused call stops it too
  turn("0006", "write", denials = list(list(tool = "Bash")))
  auto_check(); expect_length(sent, 1)
  expect_match(auto_get(dir)$note, "擋")

  # after six in a row it turns itself off
  a <- auto_get(dir); a$count <- 6L; write_json_file(a, auto_file(dir))
  turn("0007", "write", origin = "auto")
  auto_check(); expect_length(sent, 1)
  expect_false(auto_get(dir)$on)

  # the switch shows on the phase tabs
  p <- read_project(path)
  h <- as.character(flow_ui(p, 2, auto = auto_get(dir)))
  expect_match(h, "auto_toggle", fixed = TRUE)
  expect_false(grepl("auto_toggle", as.character(flow_ui(p, 0, auto = auto_get(dir))), fixed = TRUE))
})
