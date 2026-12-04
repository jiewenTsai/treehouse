test_that("Claude's job lines are found, checked and hidden", {
  txt <- "Starting the audit.\n\ntreehouse-job: Rscript analysis/check.R\n"
  expect_equal(job_requests(txt), "Rscript analysis/check.R")
  expect_equal(job_requests("x\n`treehouse-job: quarto render paper/main.qmd`"), "quarto render paper/main.qmd")
  expect_length(job_requests("no job here"), 0)
  expect_false(grepl("treehouse-job", strip_job_lines(txt)))
  expect_match(strip_job_lines(txt), "Starting the audit.")

  expect_true(job_command_ok("Rscript analysis/check.R"))
  expect_false(job_command_ok("Rscript a.R > out.txt"))
  expect_false(job_command_ok("Rscript a.R && rm -rf x"))
  expect_false(job_command_ok("python a.py"))

  expect_true(job_allowed("Rscript a.R", list(run_r = TRUE)))
  expect_true(job_allowed("Rscript a.R", list(run_r = FALSE), list("Bash(Rscript a.R)")))
  expect_true(job_allowed("Rscript a.R", list(run_r = FALSE), list("Bash(Rscript:*)")))
  expect_false(job_allowed("Rscript a.R", list(run_r = FALSE), list("Bash(Rscript b.R)")))
})

test_that("a job runs apart from the turn and Claude hears when it ends", {
  withr::local_options(treehouse.home = withr::local_tempdir())
  p <- withr::local_tempdir()
  writeLines(c("cat('step 1\\n')", "writeLines('ok', 'out.txt')", "cat('all done\\n')"),
             file.path(p, "s.R"))
  sent <- list()
  local_mocked_bindings(chat_send = function(path, prompt, ...) {
    sent[[length(sent) + 1]] <<- list(path = path, prompt = prompt); "0009"
  })
  # a finished turn that asked for it, with R allowed for that call only
  jobs <- jobs_from_turn(p, "0001", "x\ntreehouse-job: Rscript s.R",
                         list("Bash(Rscript s.R)"), cfg = list(run_r = FALSE))
  expect_equal(jobs[[1]]$state, "started")
  dir <- chat_dir(p)
  expect_error(job_start(p, "Rscript s.R"), "already running")
  for (i in 1:100) { jobs_check(); if (length(sent)) break; Sys.sleep(0.1) }
  expect_length(sent, 1)
  expect_true(file.exists(file.path(p, "out.txt")))
  expect_match(sent[[1]]$prompt, "Rscript s.R", fixed = TRUE)
  expect_match(sent[[1]]$prompt, "all done", fixed = TRUE)
  j <- job_list(dir)[[1]]
  expect_equal(j$status, "done"); expect_true(j$notified)
  jobs_check()
  expect_length(sent, 1)   # told once

  # not allowed: the turn shows a button instead
  ask <- jobs_from_turn(p, "0002", "treehouse-job: Rscript s.R", list(), cfg = list(run_r = FALSE))
  expect_equal(ask[[1]]$state, "ask")
  h <- as.character(turn_jobs_ui(ask, "0002", latest = TRUE))
  expect_match(h, "chat_job", fixed = TRUE)
})

test_that("a stopped job is not reported to Claude", {
  withr::local_options(treehouse.home = withr::local_tempdir())
  p <- withr::local_tempdir()
  writeLines("Sys.sleep(30)", file.path(p, "slow.R"))
  sent <- 0
  local_mocked_bindings(chat_send = function(...) { sent <<- sent + 1; "x" })
  id <- job_start(p, "Rscript slow.R")
  expect_match(as.character(jobs_ui(chat_dir(p))), "slow.R", fixed = TRUE)
  expect_true(job_stop(p, id))
  jobs_check()
  expect_equal(sent, 0)
  expect_equal(job_list(chat_dir(p))[[1]]$status, "stopped")
  expect_null(jobs_ui(chat_dir(p)))
})
