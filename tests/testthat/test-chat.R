fake_setup <- function(env = parent.frame()) {
  home <- tempfile("th-home-")
  dir.create(home)
  proj <- file.path(tempfile("th-proj-"), "p2")
  dir.create(dirname(proj))
  file.copy(system.file("fixtures", "p2-decided", package = "treehouse"), dirname(proj), recursive = TRUE)
  file.rename(file.path(dirname(proj), "p2-decided"), proj)
  old <- options(treehouse.home = home, treehouse.registry = file.path(home, "projects.yaml"))
  withr::defer({ options(old); th_state$runs <- list() }, envir = env)
  set_chat_config(claude = test_path("fake", "claude"), skills_dir = "", budget_usd = 2)
  list(home = home, proj = norm_path(proj))
}

wait_turn <- function(path, secs = 30) {
  t0 <- Sys.time()
  while (chat_check(path)) {
    if (difftime(Sys.time(), t0, units = "secs") > secs) stop("turn did not finish")
    Sys.sleep(0.2)
  }
}

test_that("the command line keeps Claude inside the folder", {
  cfg <- utils::modifyList(chat_defaults, list(budget_usd = 2))
  a <- chat_args(cfg, session_id = "abc", extra = "Bash(Rscript run.R)")
  expect_true(all(c("--restricted", "--strict-mcp-config") %in% a))
  expect_equal(a[which(a == "--permission-mode") + 1], "dontAsk")
  expect_equal(a[which(a == "--resume") + 1], "abc")
  allowed <- a[(which(a == "--allowedTools") + 1):(which(a == "--append-system-prompt") - 1)]
  expect_true("Bash(Rscript run.R)" %in% allowed)
  expect_false("Bash" %in% allowed)
  expect_false("WebSearch" %in% allowed)
  expect_true("WebSearch" %in% chat_allowed(utils::modifyList(cfg, list(web = TRUE))))
  expect_false("--model" %in% a)
  expect_equal(denial_rule("Bash", list(command = "ls -la")), "Bash(ls -la)")
  # one rule per part: Claude Code checks a chained command part by part
  expect_equal(denial_rule("Bash", list(command = "cd /p && Rscript R/a.R 2>&1 | tail -80")),
               c("Bash(cd /p)", "Bash(Rscript R/a.R)", "Bash(tail -80)"))
  # a script: one rule per line, comment lines skipped
  expect_equal(denial_rule("Bash", list(command = "set -e\nmkdir -p a\n# copy\ncp a/x b/x")),
               c("Bash(set -e)", "Bash(mkdir -p a)", "Bash(cp a/x b/x)"))
  # cp with an option is refused by Claude Code itself
  expect_true(never_allowed(denial_rule("Bash", list(command = "mkdir b\ncp -Rp a/. b/"))))
  expect_false(never_allowed("Bash(cp a/x b/x)"))
  expect_true(is_run_rule(c("Bash(cd /p)", "Bash(Rscript R/a.R)")))
  expect_false(is_run_rule("Bash(rm -rf x)"))
  expect_false("Bash(Rscript:*)" %in% chat_allowed(cfg))
  expect_true("Bash(Rscript:*)" %in% chat_allowed(utils::modifyList(cfg, list(run_r = TRUE))))
  expect_equal(denial_rule("WebFetch", list(url = "https://a.org/x")), "WebFetch(domain:a.org)")
})

test_that("only connections from this computer may chat", {
  expect_true(local_request(list(HTTP_HOST = "127.0.0.1:8790", HTTP_ORIGIN = "http://127.0.0.1:8790")))
  expect_true(local_request(list(HTTP_HOST = "localhost:8790")))
  expect_false(local_request(list(HTTP_HOST = "127.0.0.1:8790", HTTP_ORIGIN = "https://evil.example")))
  expect_false(local_request(list(HTTP_HOST = "evil.example:8790", HTTP_ORIGIN = "http://evil.example:8790")))
  expect_false(local_request(list()))
})

test_that("markdown from Claude cannot carry script", {
  h <- as.character(kitDesign::kit_safe_markdown("hi <img src=x onerror=alert(1)> `a<b` [x](javascript:alert(1)) [y](https://a.org)\n\n```\n<b>\n```"))
  expect_false(grepl("<img", h, fixed = TRUE))
  expect_false(grepl("javascript:", h, fixed = TRUE))
  expect_true(grepl("<code>a&lt;b</code>", h, fixed = TRUE))
  expect_true(grepl('href="https://a.org"', h, fixed = TRUE))
})

test_that("line_diff shows what changed", {
  d <- kitDesign::kit_line_diff(c("a", "b", "c", "d", "e", "f", "g"), c("a", "b", "c", "X", "e", "f", "g", "h"))
  expect_true("-d" %in% d && "+X" %in% d && "+h" %in% d)
  expect_false(" a" %in% d)          # outside the context
  expect_equal(kitDesign::kit_line_diff(letters, letters), character())
  # a changed line shows the old line first, then the new one
  d2 <- kitDesign::kit_line_diff(c("x", "old", "y"), c("x", "new", "y"))
  expect_lt(which(d2 == "-old"), which(d2 == "+new"))
  h <- as.character(file_diff_ui(list(file = "a.md", kind = "modified", add = 1, del = 1, diff = d2)))
  expect_true(grepl("&lt;|-old</span>\n<span", h) || grepl("-old</span>\n", h))
})

skip_on_os("windows")
skip_if_not(nzchar(Sys.which("Rscript")))

test_that("a turn runs, is recorded, and reports what changed", {
  s <- fake_setup()
  t1 <- chat_send(s$proj, "please read the plan")
  expect_equal(t1, "0001")
  expect_error(chat_send(s$proj, "again"), "still working")
  wait_turn(s$proj)
  dir <- chat_dir(s$proj)
  m <- read_json_file(turn_files(dir, t1)$meta)
  expect_equal(m$status, "done")
  expect_equal(m$cost, 0.5)
  expect_equal(m$session_out, "sess-1")
  expect_true(any(vapply(m$files, function(f) f$file == "log.md" && f$add == 1, TRUE)))
  expect_equal(m$progress$new_log, 1)
  expect_false(file.exists(turn_files(dir, t1)$before))
  # log.md's text before the turn is kept, and putting it back undoes the line
  expect_true("log.md" %in% names(readRDS(turn_files(dir, t1)$restore)))
  log_now <- readLines(file.path(s$proj, "log.md"), encoding = "UTF-8")
  restore_file(s$proj, dir, t1, "log.md")
  expect_equal(length(readLines(file.path(s$proj, "log.md"), encoding = "UTF-8")), length(log_now) - 1)
  writeLines(log_now, file.path(s$proj, "log.md"), useBytes = TRUE)
  st <- chat_state(dir)
  expect_equal(st$session_id, "sess-1")
  expect_equal(st$context, 1015)
  # Claude's events, and the claude command it got
  ev <- parse_stream(turn_files(dir, t1)$out)
  expect_equal(ev$events[[1]]$kind, "tool")
  expect_equal(tool_summary("Read", ev$events[[1]]$input, s$proj), "讀 plan.md")
  args <- readLines(file.path(s$proj, "fake-args.txt"))
  expect_true("--restricted" %in% args)
  expect_false("--resume" %in% args)

  # the second turn resumes the session; its cost is the difference
  t2 <- chat_send(s$proj, "now run it with bash")
  wait_turn(s$proj)
  m2 <- read_json_file(turn_files(dir, t2)$meta)
  expect_equal(m2$cost, 0.3, tolerance = 1e-9)
  expect_true("--resume" %in% readLines(file.path(s$proj, "fake-args.txt")))
  expect_equal(m2$denials[[1]]$rule, "Bash(Rscript run.R)")

  # allowed once: the rule goes on the command line for that turn only
  t3 <- chat_send(s$proj, "go on with bash", extra = m2$denials[[1]]$rule)
  wait_turn(s$proj)
  expect_true("Bash(Rscript run.R)" %in% readLines(file.path(s$proj, "fake-args.txt")))
  expect_length(read_json_file(turn_files(dir, t3)$meta)$denials, 0)

  # a new phase starts a new conversation
  st <- chat_state(dir)
  expect_false(is.null(st$phase))
  st$phase <- "start"
  write_json_file(st, file.path(dir, "chat.json"))
  t4 <- chat_send(s$proj, "next phase")
  wait_turn(s$proj)
  m4 <- read_json_file(turn_files(dir, t4)$meta)
  expect_true(m4$new_phase)
  expect_false("--resume" %in% readLines(file.path(s$proj, "fake-args.txt")))
  expect_equal(m4$cost, 0.5)
  expect_true(grepl("\u65b0\u5c0d\u8a71", as.character(turn_ui(s$proj, dir, t4))))
  # going back (a failed gate) keeps the conversation and its furthest phase
  st <- chat_state(dir); expect_equal(st$phase, current_tab(read_project(s$proj)))
  st$phase <- "p3"; write_json_file(st, file.path(dir, "chat.json"))
  t6 <- chat_send(s$proj, "a gate failed")
  wait_turn(s$proj)
  expect_false(isTRUE(read_json_file(turn_files(dir, t6)$meta)$new_phase))
  expect_true("--resume" %in% readLines(file.path(s$proj, "fake-args.txt")))
  expect_equal(chat_state(dir)$phase, "p3")
  # the same phase keeps it; turned off, a new phase keeps it too
  expect_false(isTRUE(read_json_file(turn_files(dir, t3)$meta)$new_phase))
  set_chat_config(phase_chat = FALSE)
  st <- chat_state(dir); st$phase <- "start"; st$session_id <- "sess-1"
  write_json_file(st, file.path(dir, "chat.json"))
  t5 <- chat_send(s$proj, "again")
  wait_turn(s$proj)
  expect_false(isTRUE(read_json_file(turn_files(dir, t5)$meta)$new_phase))
  expect_true("--resume" %in% readLines(file.path(s$proj, "fake-args.txt")))
  set_chat_config(phase_chat = TRUE)
  # a conversation grown long starts afresh, told about the last turn
  st <- chat_state(dir); st$context <- 170000; st$window <- 1e6
  write_json_file(st, file.path(dir, "chat.json"))
  t7 <- chat_send(s$proj, "go on")
  wait_turn(s$proj)
  expect_true(isTRUE(read_json_file(turn_files(dir, t7)$meta)$new_long))
  expect_false("--resume" %in% readLines(file.path(s$proj, "fake-args.txt")))
  stdin <- readLines(sub("\\.prompt\\.txt$", ".stdin.txt", turn_files(dir, t7)$prompt), encoding = "UTF-8")
  expect_true(any(grepl("too long", stdin, fixed = TRUE)))
  expect_true(any(grepl("again", stdin, fixed = TRUE)))

  # a new phase whose claude fails to start keeps the old conversation
  st <- chat_state(dir); st$phase <- "start"; st$session_id <- "sess-keep"
  write_json_file(st, file.path(dir, "chat.json"))
  bad <- file.path(withr::local_tempdir(), "claude"); writeLines("not a program", bad)
  Sys.chmod(bad, "644")
  cfg <- chat_config(); cfg$claude <- bad
  expect_error(chat_send(s$proj, "next phase", cfg = cfg))
  expect_equal(chat_state(dir)$session_id, "sess-keep")

  # a new conversation drops the session
  chat_new_session(s$proj)
  expect_null(chat_state(dir)$session_id)
  ui <- as.character(turn_ui(s$proj, dir, t1))
  expect_false(grepl("<img", ui, fixed = TRUE))
})

test_that("a turn can be stopped, and a turn cut off by a restart is closed", {
  s <- fake_setup()
  t1 <- chat_send(s$proj, "sleep please")
  Sys.sleep(1)
  expect_true(chat_cancel(s$proj))
  dir <- chat_dir(s$proj)
  expect_equal(read_json_file(turn_files(dir, t1)$meta)$status, "cancelled")
  # a stopped turn has no cost of its own; cost_before must not show as one
  expect_null(read_json_file(turn_files(dir, t1)$meta)[["cost"]])
  expect_false(grepl("US$", as.character(turn_footer(read_json_file(turn_files(dir, t1)$meta), t1)), fixed = TRUE))
  expect_false(chat_check(s$proj))

  # pretend the app restarted while a turn ran: no process, meta says running
  t2 <- chat_send(s$proj, "sleep again")
  r <- th_state$runs[[dir]]
  r$px$kill_tree()
  th_state$runs[[dir]] <- NULL
  chat_send(s$proj, "hello")          # closes t2 first
  expect_equal(read_json_file(turn_files(dir, t2)$meta)$status, "interrupted")
  wait_turn(s$proj)
})

test_that("settings are kept and checked", {
  s <- fake_setup()
  expect_error(set_chat_config(colour = "red"), "Unknown setting")
  set_chat_config(web = TRUE, model = "sonnet")
  cfg <- chat_config()
  expect_true(cfg$web)
  expect_equal(cfg$model, "sonnet")
  expect_equal(cfg$budget_usd, 2)
  # personal skills are copied into a plugin, minus those mentor already has
  sk <- file.path(s$home, "skills")
  for (n in c("mentor", "mentor-private")) {
    dir.create(file.path(sk, n), recursive = TRUE)
    writeLines("x", file.path(sk, n, "SKILL.md"))
  }
  mp <- file.path(s$home, "mentor-plugin")
  dir.create(file.path(mp, ".claude-plugin"), recursive = TRUE)
  dir.create(file.path(mp, "skills", "mentor"), recursive = TRUE)
  set_chat_config(skills_dir = sk, mentor_plugin = mp)
  dirs <- chat_plugin_dirs(chat_config())
  expect_length(dirs, 2)
  expect_equal(list.files(file.path(dirs[2], "skills")), "mentor-private")
})

test_that("the panel knows the model, the effort and how full the context is", {
  f <- tempfile(fileext = ".jsonl")
  writeLines(c(
    '{"type":"system","subtype":"init","session_id":"s-1","model":"claude-sonnet-4-5-20250929","skills":["mentor","socrates"]}',
    '{"type":"assistant","message":{"usage":{"input_tokens":10,"cache_read_input_tokens":40000,"cache_creation_input_tokens":0},"content":[{"type":"text","text":"ok"}]}}',
    '{"type":"result","session_id":"s-1","total_cost_usd":0.01,"modelUsage":{"claude-sonnet-4-5-20250929":{"contextWindow":200000}}}'), f)
  ev <- parse_stream(f)
  expect_equal(ev$model, "claude-sonnet-4-5-20250929")
  expect_equal(ev$window, 200000)
  expect_equal(ev$context, 40010)
  expect_equal(ev$skills, c("mentor", "socrates"))
  expect_equal(model_label(ev$model), "Sonnet 4.5")
  expect_equal(model_label("claude-opus-5-5"), "Opus 5.5")
  cfg <- utils::modifyList(chat_defaults, list(effort = "high"))
  a <- chat_args(cfg)
  expect_equal(a[which(a == "--effort") + 1], "high")
  expect_false("--effort" %in% chat_args(chat_defaults))
})

test_that("the terminal line resumes the same conversation in the project folder", {
  expect_equal(terminal_command("/fake/paper one", "abc-123", "/bin/claude", windows = FALSE),
               "cd '/fake/paper one' && '/bin/claude' --resume abc-123")
  expect_equal(terminal_command("/fake/p", NULL, "claude", windows = FALSE), "cd '/fake/p' && 'claude'")
  # an odd session id is never put on the command line
  expect_false(grepl("rm", terminal_command("/fake/p", "x; rm -rf ~", "claude", windows = FALSE)))
  expect_equal(terminal_command("C:/fake/p", "abc", "C:/bin/claude.cmd", windows = TRUE),
               'cd /d "C:\\fake\\p" && "C:\\bin\\claude.cmd" --resume abc')
})

test_that("the panel may start subagents, and the adversarial report is shown and kept out of the text", {
  a <- chat_args(chat_defaults)
  expect_true("Agent" %in% strsplit(a[which(a == "--tools") + 1], ",")[[1]])
  expect_true("Agent" %in% a[seq(which(a == "--allowedTools") + 1, which(a == "--append-system-prompt") - 1)])
  expect_match(tool_summary("Agent", list(description = "read the draft cold")), "read the draft cold", fixed = TRUE)
  d <- tempfile("adv"); dir.create(file.path(d, "paper"), recursive = TRUE)
  writeLines("Body text.", file.path(d, "paper", "main.md"))
  writeLines("| R1 | 1 | Reader | LOST |", file.path(d, "paper", "adversarial-report.md"))
  expect_false(grepl("LOST", paste(manuscript_text(d), collapse = " ")))
})

test_that("allow buttons show under the latest turn only", {
  meta <- list(status = "done", denials = list(list(what = "Rscript a.R", rule = list("Bash(Rscript a.R)"))))
  now <- as.character(turn_footer(meta, "0002", latest = TRUE))
  old <- as.character(turn_footer(meta, "0001", latest = FALSE))
  expect_true(grepl("chat_allow", now, fixed = TRUE))
  expect_false(grepl("chat_allow", old, fixed = TRUE))
  expect_true(grepl("Rscript a.R", old, fixed = TRUE))
})

test_that("the chat process finds a bundled quarto on PATH", {
  d <- tempfile(); dir.create(d)
  q <- file.path(d, if (.Platform$OS.type == "windows") "quarto.exe" else "quarto")
  file.create(q)
  e <- chat_env(quarto = q)
  first <- strsplit(e[["PATH"]], .Platform$path.sep, fixed = TRUE)[[1]][1]
  expect_equal(first, normalizePath(d, mustWork = FALSE))
  expect_false("CLAUDECODE" %in% names(chat_env(quarto = "")))
})

test_that("renders use the pandoc bundled with quarto", {
  d <- tempfile(); arch <- if (grepl("arm|aarch", R.version$arch)) "aarch64" else "x86_64"
  dir.create(file.path(d, "bin", "tools", arch), recursive = TRUE)
  q <- file.path(d, "bin", "quarto"); file.create(q)
  file.create(file.path(d, "bin", "tools", arch, if (.Platform$OS.type == "windows") "pandoc.exe" else "pandoc"))
  withr::local_envvar(RSTUDIO_PANDOC = NA)
  expect_equal(basename(quarto_pandoc_dir(q)), arch)
  pe <- pandoc_env(q, "/a")
  expect_equal(pe[["RSTUDIO_PANDOC"]], quarto_pandoc_dir(q))
  expect_equal(strsplit(pe[["PATH"]], .Platform$path.sep)[[1]], c(quarto_pandoc_dir(q), "/a"))
  ce <- chat_env(q)
  expect_equal(ce[["RSTUDIO_PANDOC"]], quarto_pandoc_dir(q))
  expect_equal(strsplit(ce[["PATH"]], .Platform$path.sep)[[1]][1], quarto_pandoc_dir(q))
  withr::local_envvar(RSTUDIO_PANDOC = "/mine")
  expect_named(pandoc_env(q, "/a"), "PATH")
})

test_that("claude gets exactly one non-empty LANG", {
  withr::local_envvar(LANG = "")
  e <- chat_env(quarto = "")
  expect_equal(sum(names(e) == "LANG"), 1)
  expect_equal(e[["LANG"]], "en_US.UTF-8")
  withr::local_envvar(LANG = "zh_TW.UTF-8")
  e <- chat_env(quarto = "")
  expect_equal(sum(names(e) == "LANG"), 1)
  expect_equal(e[["LANG"]], "zh_TW.UTF-8")
})

test_that("a usage window that has reset no longer shows the old share", {
  u <- list(windows = list(seven_day = list(used = 0.44, resets = as.numeric(Sys.time()) - 3600)),
            seen = "2026-12-04 12:38:11")
  h <- as.character(usage_line(u))
  expect_false(grepl("44%", h, fixed = TRUE))
  expect_match(h, "重置")
  u$windows$seven_day$resets <- as.numeric(Sys.time()) + 3600
  expect_match(as.character(usage_line(u)), "44%", fixed = TRUE)
})

test_that("a literature folder above the project can be read", {
  root <- tempfile(); proj <- file.path(root, "paper_x", "paper")
  dir.create(proj, recursive = TRUE); dir.create(file.path(root, "literature"))
  rd <- chat_read_dirs(proj)
  expect_equal(rd, norm_path(file.path(root, "literature")))
  a <- chat_args(chat_defaults, read_dirs = rd)
  expect_true(rd %in% a[which(a == "--add-dir") + 1])
  expect_true(any(grepl("literature folder outside", a, fixed = TRUE)))
  expect_length(chat_read_dirs(file.path(root, "literature")), 0)
  expect_false(any(grepl("literature folder outside", chat_args(chat_defaults), fixed = TRUE)))
})

test_that("a file is put back as it was before a turn, and what was there is kept", {
  path <- withr::local_tempdir(); dir <- withr::local_tempdir()
  dir.create(file.path(dir, "runs"))
  writeLines(c("old 1", "old 2"), file.path(path, "plan.md"))
  saveRDS(list(files = snapshot_files(path)), turn_files(dir, "0003")$before)
  writeLines("new", file.path(path, "plan.md"))
  restore_file(path, dir, "0003", "plan.md")
  expect_equal(readLines(file.path(path, "plan.md")), c("old 1", "old 2"))
  kept <- list.files(file.path(dir, "restored"), recursive = TRUE, full.names = TRUE)
  expect_equal(readLines(kept), "new")
  expect_error(restore_file(path, dir, "0003", "../x.md"))
  expect_error(restore_file(path, dir, "0003", "missing.md"))
  # after the turn ends only the changed files' text is kept, in restore.rds
  unlink(turn_files(dir, "0003")$before)
  saveRDS(list(plan.md = "kept"), turn_files(dir, "0003")$restore)
  restore_file(path, dir, "0003", "plan.md")
  expect_equal(readLines(file.path(path, "plan.md")), "kept")
  d <- compare_snapshots(list(a.md = list(size = 1, mtime = "t", text = "x")), list())
  expect_true(d[[1]]$restore)
  m <- list(status = "done", files = list(list(file = "plan.md", kind = "modified", add = 1, del = 1,
    diff = c("-a", "+b"))))
  expect_match(as.character(turn_footer(m, "0003", kept = "plan.md")), "chat_restore", fixed = TRUE)
  expect_false(grepl("chat_restore", as.character(turn_footer(m, "0003")), fixed = TRUE))
  expect_match(as.character(file_diff_ui(list(file = "plan.md", kind = "modified", add = 1, del = 1,
    diff = c("-a", "+b")), turn = "0003")), "chat_restore", fixed = TRUE)
  expect_false(grepl("chat_restore", as.character(file_diff_ui(list(file = "plan.md",
    kind = "added", add = 1, del = 0, diff = "+b"), turn = "0003")), fixed = TRUE))
})

test_that("a long conversation starts afresh with a note on the last turn", {
  expect_false(long_chat(list(session_id = NULL, context = 9e5)))
  expect_false(long_chat(list(session_id = "s", context = 100000, window = 1e6)))
  expect_true(long_chat(list(session_id = "s", context = 160000, window = 1e6)))
  expect_true(long_chat(list(session_id = "s", context = 130000, window = 200000)))
  dir <- withr::local_tempdir(); dir.create(file.path(dir, "runs"))
  write_json_file(list(prompt = "run Gate 5", summary = list(result = "Gate 5 fails on two items",
    ask = "Which archive?")), turn_files(dir, "0007")$meta)
  h <- handoff_note(dir, long = TRUE)
  expect_match(h[1], "too long", fixed = TRUE)
  expect_true(any(grepl("run Gate 5", h, fixed = TRUE)))
  expect_true(any(grepl("Which archive?", h, fixed = TRUE)))
  expect_length(handoff_note(withr::local_tempdir()), 0)
})

test_that("a snapshot reuses the text of files that did not change", {
  path <- withr::local_tempdir()
  writeLines("one", file.path(path, "a.md"))
  writeLines("two", file.path(path, "b.md"))
  s1 <- snapshot_files(path)
  # a fake previous text shows that the file was not read again
  s1$a.md$text <- "kept"
  Sys.sleep(1.1)
  writeLines("three", file.path(path, "b.md"))
  s2 <- snapshot_files(path, prev = s1)
  expect_equal(s2$a.md$text, "kept")
  expect_equal(s2$b.md$text, "three")
})

test_that("a finished turn's output is parsed once", {
  f <- withr::local_tempfile(fileext = ".jsonl")
  writeLines('{"type":"system","subtype":"init","session_id":"s1","model":"m"}', f)
  expect_equal(parse_stream_cached(f)$session_id, "s1")
  n <- 0
  testthat::with_mocked_bindings(parse_stream_cached(f),
    parse_stream = function(file) { n <<- n + 1; list(session_id = "x") })
  expect_equal(n, 0)
  Sys.sleep(1.1)
  writeLines('{"type":"system","subtype":"init","session_id":"s2","model":"m"}', f)
  expect_equal(parse_stream_cached(f)$session_id, "s2")
})

test_that("the line diff keeps common lines and marks the rest", {
  d <- kitDesign::kit_line_diff(c("a", "b", "c", "d"), c("a", "x", "c", "d", "e"), context = 5L)
  expect_equal(d, c(" a", "-b", "+x", " c", " d", "+e"))
  expect_equal(kitDesign::kit_line_diff(c("a", "b"), c("a", "b")), character())
  expect_equal(kitDesign::kit_line_diff(character(), c("a")), "+a")
})
