test_that("the remote session uses the chat's settings and locks the chat here", {
  a <- chat_args(chat_defaults, "sid-1", remote = "th-demo")
  expect_equal(a[1:5], c("--bg", "--remote-control", "th-demo", "--name", "th-demo"))
  expect_false("-p" %in% a)
  expect_false("--max-budget-usd" %in% a)
  expect_true(all(c("--restricted", "--resume", "sid-1") %in% a))

  withr::local_options(treehouse.home = withr::local_tempdir())
  p <- withr::local_tempdir()
  dir <- chat_dir(p)
  calls <- list()
  local_mocked_bindings(claude_cli = function(args, ...) {
    calls[[length(calls) + 1]] <<- args
    if (args[1] == "--bg") return("Starting background service…\nbackgrounded · 8410f043 (idle)")
    if (args[1] == "agents") return('[{"id":"8410f043","sessionId":"new-sid","state":"stopped"}]')
    if (args[1] == "logs") return("remote-control is active · https://claude.ai/code/session_01AbC")
    "ok"
  }, chat_plugin_dirs = function(cfg) character())
  r <- remote_start(p, "th-my project")
  expect_equal(r$id, "8410f043"); expect_equal(r$name, "th-my-project")
  expect_true(remote_active(dir))
  expect_error(chat_send(p, "hi"), "\u9060\u7aef")
  expect_equal(remote_url(dir), "https://claude.ai/code/session_01AbC")
  expect_match(as.character(remote_ui(remote_get(dir), "u")), "remote_stop", fixed = TRUE)
  expect_true(remote_stop(p))
  expect_false(remote_active(dir))
  expect_equal(chat_state(dir)$session_id, "new-sid")
  expect_true(any(vapply(calls, function(x) identical(x[1:2], c("rm", "8410f043")), TRUE)))

  # the link is asked for a few times, further apart, then no more
  calls <- list()
  local_mocked_bindings(claude_cli = function(args, ...) {
    calls[[length(calls) + 1]] <<- args
    if (args[1] == "--bg") return("backgrounded \u00b7 1234abcd (idle)")
    if (args[1] == "agents") return("[]")
    "no link yet"
  }, chat_plugin_dirs = function(cfg) character())
  remote_start(p, "th-x")
  expect_null(remote_url(dir)); expect_null(remote_url(dir))
  expect_equal(sum(vapply(calls, function(x) x[1] == "logs", TRUE)), 1)
  r <- remote_get(dir); r$url_next <- 0; r$url_tries <- length(remote_url_waits); write_json_file(r, remote_file(dir))
  expect_null(remote_url(dir))
  expect_equal(sum(vapply(calls, function(x) x[1] == "logs", TRUE)), 1)
  # the session is gone (a reboot): the lock says so, once a minute at most
  expect_false(remote_alive(dir))
  expect_true(remote_get(dir)$lost)
  expect_match(as.character(remote_ui(remote_get(dir))), "\u4e2d\u65b7")
  # taking back a lost one unlocks, and says the remote part is not kept
  expect_false(remote_stop(p))
  expect_false(remote_active(dir))
  expect_true(is.na(remote_stop(p)))

  # claude cannot be asked: neither alive nor lost
  local_mocked_bindings(claude_cli = function(args, ...) {
    if (args[1] == "--bg") return("backgrounded \u00b7 5678abcd (idle)")
    "Error: something"
  }, chat_plugin_dirs = function(cfg) character())
  remote_start(p, "th-y")
  expect_true(is.na(remote_alive(dir)))
  expect_null(remote_get(dir)$lost)
  remote_stop(p)

  # a folder Claude Code does not trust yet gets a way out, not a bare error
  local_mocked_bindings(claude_cli = function(args, ...) "Error: Workspace not trusted",
                        chat_plugin_dirs = function(cfg) character())
  expect_error(remote_start(p, "x"), "\u4fe1\u4efb")
})
