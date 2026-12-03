test_that("the channel is release unless main is kept", {
  withr::local_options(treehouse.home = withr::local_tempdir())
  expect_equal(treehouse_channel(), "release")
  treehouse_channel("main")
  expect_equal(treehouse_channel(), "main")
  expect_equal(readLines(file.path(getOption("treehouse.home"), "channel")), "main")
  treehouse_channel("release")
  expect_equal(treehouse_channel(), "release")
  expect_error(treehouse_channel("nightly"))
})

test_that("macOS shortcuts run this R with the right call", {
  dir <- withr::local_tempdir()
  made <- th_shortcuts_mac(th_shortcut_apps(windows = FALSE), "/x/R's/Rscript", dir)
  expect_length(made, 2)
  expect_true(all(file.exists(made)))
  expect_true(all(basename(made) %in% c("treehouse.command", "treehouse \u66f4\u65b0.command", "treehouse-update.command")))
  run <- readLines(made[1], encoding = "UTF-8")
  expect_equal(run[1], "#!/bin/bash")
  expect_true(any(grepl("'/x/R'\\''s/Rscript' -e 'treehouse::run_app(launch.browser = TRUE)'", run, fixed = TRUE)))
  expect_true(any(grepl("th_shortcut_update()", readLines(made[2], encoding = "UTF-8"), fixed = TRUE)))
})

test_that("Linux launchers quote the command and open a terminal", {
  a <- th_shortcut_apps(windows = FALSE)[[1]]
  x <- th_shortcut_desktop(a, "/opt/R $4/bin/Rscript")
  expect_true("Terminal=true" %in% x)
  expect_true(paste0("Exec=\"/opt/R \\$4/bin/Rscript\" -e \"", a$expr, "\"") %in% x)
})

test_that("the Windows script saves under an ASCII name, then renames", {
  ps <- th_shortcut_ps(th_shortcut_apps(windows = TRUE), "C:/Program Files/R/R-4.5.1/bin/Rscript.exe", "C:/tmp/it's")
  expect_true(any(grepl("$dir = 'C:\\tmp\\it''s'", ps, fixed = TRUE)))
  expect_equal(sum(grepl("treehouse-shortcut.lnk", ps, fixed = TRUE)), 2)
  expect_true(any(grepl("'treehouse \u66f4\u65b0.lnk'", ps, fixed = TRUE)))
  expect_true(any(grepl("-e \"treehouse::run_app(launch.browser = TRUE)\"", ps, fixed = TRUE)))
})

test_that("the check lists five items", {
  withr::local_options(treehouse.home = withr::local_tempdir())
  out <- suppressMessages(treehouse_check())
  expect_equal(nrow(out), 5)
  expect_true(all(out$ok[1:2]))
  expect_match(out$note[2], "\u767c\u5e03\u7684\u7248\u672c")
})
