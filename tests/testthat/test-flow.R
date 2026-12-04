fx <- function(name) system.file("fixtures", name, package = "treehouse")
today <- as.Date("2026-12-03")

test_that("flow: p1 is at the kill leaf, after Gate 1", {
  s <- flow_steps(read_project(fx("p1-explore"), today = today))
  expect_equal(s$id[s$current], "kill")
  expect_true(all(s$done[s$id %in% c("plan", "gate1")]))
  expect_false(any(s$done[s$phase > 1]))
})

test_that("flow: a blank plan template is not a plan yet", {
  p <- tempfile("th-blank-"); dir.create(p)
  blank <- c("# Plan", "Phase: 1 explore since 2026-12-01", "",
             "### 3. Hypothesis tree", "TOP (question -> Day One Answer):", "Logic check:", "",
             "1 [sub-claim]                                  confidence:",
             "  1a test:",
             "     kill if:                                 source:",
             "     checks:",
             "     object:                                   KILL LEAF")
  writeLines(blank, file.path(p, "plan.md"))
  r <- read_project(p, today = today)
  s <- flow_steps(r)
  expect_false(s$done[s$id == "plan"])
  expect_true(is.na(r$leaves$kill_if[1]))
  # filled in, it counts
  filled <- sub("^TOP \\(question -> Day One Answer\\):$", "TOP (question -> Day One Answer): Does X hold?", blank)
  filled <- sub("^  1a test:$", "  1a test: simulate n = 200", filled)
  writeLines(filled, file.path(p, "plan.md"))
  expect_true(flow_steps(read_project(p, today = today))$done[flow_steps(read_project(p, today = today))$id == "plan"])
})

test_that("flow: p3 has its language and paragraphs, and waits on the adversarial pass", {
  p <- read_project(fx("p3-form"), today = today)
  expect_equal(manuscript_lang(p), "en")
  s <- flow_steps(p)
  expect_true(all(s$done[s$phase == 1]))
  expect_true(all(s$done[s$id %in% c("lang", "dots", "write")]))
  expect_equal(s$id[s$current], "adversarial")
  expect_equal(s$prompt[s$id == "word"], "")
  expect_true(all(nzchar(s$prompt[s$act %in% c("send", "fill")])))
  expect_equal(s$act[s$id %in% c("create", "idea", "word", "close")],
               c("none", "fill", "export", "manage"))
})

test_that("flow: the language falls back to main.qmd, then to NA", {
  p <- read_project(fx("p4-zh"), today = today)
  expect_equal(manuscript_lang(p), "zh-TW")
  # the older key still counts
  p$plan$raw <- sub("^Writing language:", "Manuscript language:", p$plan$raw)
  expect_equal(manuscript_lang(p), "zh-TW")
  p$plan$raw <- sub("^Manuscript language:.*$", "Manuscript language: [zh-TW / en]", p$plan$raw)
  expect_equal(manuscript_lang(p), "zh-TW")      # from paper/main.qmd
  p$path <- tempfile()
  expect_true(is.na(manuscript_lang(p)))
})

test_that("rate limits: weekly use is read from a rate_limit_event", {
  info <- list(status = "allowed", rateLimitType = "seven_day",
               unifiedWindows = list(seven_day = list(utilization = 0.26, resetsAt = 1796364000),
                                     five_hour = list(utilization = 0.4, resetsAt = 1796300000)))
  l <- rate_limits(info)
  expect_equal(l$seven_day$used, 0.26)
  expect_equal(l$five_hour$resets, 1796300000)
  l2 <- rate_limits(list(rateLimitType = "seven_day", utilization = 0.5, resetsAt = 1))
  expect_equal(l2$seven_day$used, 0.5)
})

test_that("stream: a compact boundary and the usage are picked up", {
  f <- tempfile(fileext = ".jsonl")
  writeLines(c(
    '{"type":"system","subtype":"init","session_id":"s1","model":"m"}',
    '{"type":"rate_limit_event","rate_limit_info":{"unifiedWindows":{"seven_day":{"utilization":0.3,"resetsAt":5}}}}',
    '{"type":"system","subtype":"compact_boundary","compact_metadata":{"trigger":"auto","pre_tokens":190000}}'), f)
  ev <- parse_stream(f)
  expect_equal(ev$limits$seven_day$used, 0.3)
  expect_equal(ev$events[[1]]$kind, "compact")
})

test_that("chat: autocompact is passed, since user settings are skipped", {
  a <- chat_args(chat_defaults)
  expect_equal(a[match("--autocompact", a) + 1], "auto")
})

test_that("flow: a new project starts at the idea, with no plan.md", {
  p <- list(path = tempfile(), state = "not started")
  s <- flow_steps(p)
  expect_equal(s$id[s$current], "idea")
  expect_true(s$done[s$id == "create"])
  expect_false(any(s$done[s$phase >= 1]))
  expect_silent(flow_ui(p))
})

test_that("tree list: thresholds are parsed and the list and picture render", {
  p <- read_project(fx("p1-explore"), today = today)
  expect_true("kill_if" %in% names(p$leaves))
  expect_true(any(!is.na(p$leaves$kill_if)))
  expect_equal(claim_state(c("passed", "todo")), "todo")
  expect_equal(claim_state(c("passed", "failed")), "failed")
  expect_equal(claim_state(c("passed", "described")), "passed")
  html <- as.character(tree_list_ui(p))
  expect_match(html, "th-tl-leaf")
  expect_match(as.character(tree_svg(p)), "^<svg")
})

test_that("manuscript: reading view, tables, versions and the returned Word", {
  path <- fx("p3-form")
  md <- manuscript_markdown(path)
  expect_match(md, "^# Parallel Analysis")
  expect_match(md, "Abstract")
  expect_false(grepl("\\{\\{<", md))
  expect_false(grepl("<!--", md, fixed = TRUE))
  expect_length(paper_tables(path), 2)
  expect_true("results/summary.csv" %in% report_tables(path))
  expect_false(any(grepl("^raw|/raw", report_tables(path))))
  v <- manuscript_versions(path)
  expect_equal(v$code, "en")
  expect_match(translate_prompt("zh"), "main.zh.qmd")
  expect_s3_class(csv_table(file.path(path, "report", "results", "summary.csv")), "shiny.tag")

  # a translation beside the draft is a second version
  tmp <- tempfile(); dir.create(file.path(tmp, "paper"), recursive = TRUE)
  file.copy(file.path(path, "paper", "main.qmd"), file.path(tmp, "paper"))
  writeLines(c("---", "title: x", "lang: zh-TW", "---", "", "zh"), file.path(tmp, "paper", "main.zh.qmd"))
  v2 <- manuscript_versions(tmp)
  expect_equal(v2$code, c("en", "zh"))
  expect_equal(v2$original, c(TRUE, FALSE))

  bin <- quarto_bin()
  skip_if(!nzchar(bin), "no quarto")
  src <- tempfile(fileext = ".md"); writeLines("Hello **edited** text.", src)
  docx <- tempfile(fileext = ".docx")
  processx::run(bin, c("pandoc", src, "-o", docx))
  r <- return_docx(tmp, docx, "my edits.docx", bin)
  expect_true(file.exists(file.path(tmp, r$docx)))
  expect_match(r$docx, "^paper/returned/.*my-edits\\.docx$")
  expect_match(paste(readLines(file.path(tmp, r$md)), collapse = " "), "edited")
  expect_match(merge_prompt(r), "paper/returned/")
  expect_error(return_docx(tmp, src, "notes.md", bin), "docx")
})

test_that("chat: a missing login is recognised", {
  expect_true(needs_login("Invalid API key · Please run /login"))
  expect_true(needs_login(c(NA, "Not logged in")))
  expect_false(needs_login("All good"))
})

test_that("the report tab reads the newest report version", {
  d <- tempfile(); dir.create(file.path(d, "report", "v0.3"), recursive = TRUE)
  dir.create(file.path(d, "report", "v0.2"))
  writeLines("v0.1 first run", file.path(d, "report", "VERSION"))
  writeLines("a\n1", file.path(d, "report", "old.csv"))
  writeLines("v0.2 x", file.path(d, "report", "v0.2", "VERSION"))
  writeLines("v0.3 x", file.path(d, "report", "v0.3", "VERSION"))
  writeLines("a\n2", file.path(d, "report", "v0.3", "new.csv"))
  expect_equal(basename(report_root(d)), "v0.3")
  expect_equal(report_tables(d), "v0.3/new.csv")
  expect_equal(report_version_line(d), "v0.3 x")
  # mentor's layout: current at the top, older ones in old/
  e <- tempfile(); dir.create(file.path(e, "report", "old", "v0.1"), recursive = TRUE)
  writeLines("v0.2 now", file.path(e, "report", "VERSION"))
  writeLines("a\n1", file.path(e, "report", "now.csv"))
  writeLines("a\n0", file.path(e, "report", "old", "v0.1", "was.csv"))
  expect_equal(report_root(e), file.path(e, "report"))
  expect_equal(report_tables(e), "now.csv")
})

test_that("a project opens on the tab of its current phase", {
  expect_equal(current_tab(list(state = "not started")), "start")
  p <- read_project(fx("p1-explore"), today = today)
  expect_equal(current_tab(p), "p1")
  p3 <- read_project(fx("p3-form"), today = today)
  expect_equal(current_tab(p3), "p2")
  # one phase per tab
  h <- as.character(flow_ui(p, 1))
  expect_false(grepl("th-flow-end", h))
  expect_match(as.character(flow_ui(p, 3:4)), "th-flow-end")
})

test_that("the start tab shows the top of plan.md and the parent", {
  d <- tempfile(); dir.create(d)
  p <- list(path = d, plan = list(raw = c("# T", "Target journal: J", "", "## Phase 1",
    "### 1. Parent and diff", "Parent: X (2020)", "### 2. Tree", "leaf")))
  md <- start_summary(p)
  expect_match(md, "Target journal")
  expect_match(md, "Parent: X")
  expect_false(grepl("leaf", md))
  # one field per line, not one long paragraph; a table after them stays a table
  p2 <- list(path = d, plan = list(raw = c("# T", "Working title: W", "Status: active", "Guidelines\uff08note\uff09\uff1aG",
    "| Gate | State |", "|---|---|", "| 1 | ok |")))
  h <- as.character(kitDesign::kit_safe_markdown(start_summary(p2)))
  expect_match(h, "<li><strong>Working title</strong>: W</li>", fixed = TRUE)
  expect_match(h, "<li><strong>Status</strong>: active</li>", fixed = TRUE)
  expect_match(h, "<li><strong>Guidelines</strong>\uff08note\uff09\uff1a G</li>", fixed = TRUE)
  expect_match(h, "<table>", fixed = TRUE)
  writeLines("framing A", file.path(d, "framings.md"))
  expect_match(start_summary(p), "framing A")
})

test_that("a step shows how its last run went", {
  withr::local_options(treehouse.home = withr::local_tempdir())
  p <- read_project(fx("p3-form"), today = today)
  s <- flow_steps(p)
  expect_true(all(is.na(step_runs(p, s))))
  dir <- chat_dir(p$path)
  turn <- function(n, prompt, status = "done")
    write_json_file(list(turn = n, prompt = prompt, status = status), turn_files(dir, n)$meta)
  adv <- s$prompt[s$id == "adversarial"]; dots <- s$prompt[s$id == "dots"]
  turn("0001", dots); turn("0002", adv)
  r <- step_runs(p, s)
  expect_equal(r[s$id == "dots"], "done")
  expect_equal(r[s$id == "adversarial"], "open")      # ran, not done yet
  turn("0003", adv, "error")
  expect_equal(step_runs(p, s)[s$id == "adversarial"], "broken")
  # a job from the step still going counts as running, and hides the buttons
  write_json_file(list(id = "0001", status = "running", notified = FALSE),
                  job_files(dir, "0001")$meta)
  r <- step_runs(p, s)
  expect_equal(r[s$id == "adversarial"], "running")
  h <- as.character(flow_ui(p, 2, r))
  expect_match(h, "th-run-running", fixed = TRUE)
  expect_false(grepl("data-prompt", h, fixed = TRUE))
  # a failed gate shows on its step
  p$plan$gates <- data.frame(gate = "4", state = "FAIL")
  unlink(job_files(dir, "0001")$meta)
  s2 <- flow_steps(p)
  turn("0004", s2$prompt[s2$id == "gate4"])
  expect_equal(step_runs(p, s2)[s2$id == "gate4"], "fail")
})
