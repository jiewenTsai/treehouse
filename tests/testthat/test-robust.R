# Edge cases from the 0.1.1 review: other platforms, odd files, Claude
# writing several times a second.

write_bytes <- function(path, text) {
  con <- file(path, "wb"); on.exit(close(con))
  writeBin(charToRaw(text), con)
}

test_that("log.md: BOM, CRLF, a bad date and pipes inside text", {
  f <- tempfile(fileext = ".md")
  write_bytes(f, paste0(
    "\xef\xbb\xbf2026-12-01 | NOTE | a | x \\| y | why | me\r\n",
    "2026-02-30 | NOTE | b | impossible date | w | me\r\n",
    "2026-12-02 | NOTE | 2d | drift is |N(0.35, 0.2)| logits | from the manual | mentor\r\n",
    "2026-12-03|NOTE|c|no spaces|w|me\r\n"))
  l <- read_log(f)
  expect_equal(nrow(l), 3)
  expect_equal(l$what[1], "x | y")
  expect_equal(l$what[2], "drift is |N(0.35, 0.2)| logits")
  expect_equal(l$why[2], "from the manual")
  expect_equal(l$what[3], "no spaces")
})

test_that("status.yaml: leaves as a list, odd phase, broken file", {
  d <- tempfile(); dir.create(d)
  file.copy(list.files(system.file("fixtures", "p2-decided", package = "treehouse"),
                       full.names = TRUE), d, recursive = TRUE)
  writeLines(c("phase: \"1 explore\"", "decision: NARROW",
               "leaves:", "  - {id: 2a, state: passed, kill: true}",
               "  - {id: 2b, state: todo}"), file.path(d, "status.yaml"))
  p <- read_project(d)
  expect_equal(p$state, "ok")
  expect_equal(p$leaves$state[p$leaves$id == "2a"], "passed")
  writeLines("leaves: [unclosed", file.path(d, "status.yaml"))
  p <- read_project(d)
  expect_equal(p$state, "ok")
  expect_true(any(grepl("could not be read", p$mismatches)))
})

test_that("the polling signature sees two writes within one second", {
  d <- tempfile(); dir.create(d)
  f <- file.path(d, "status.yaml")
  writeLines("a: 1", f); s1 <- files_signature(d)
  writeLines("a: 22", f); s2 <- files_signature(d)
  expect_false(identical(s1, s2))
})

test_that("figures: odd folder names, and fig1 is not fig10", {
  d <- file.path(tempfile(), "Dropbox (Personal) [x]")
  dir.create(file.path(d, "figures"), recursive = TRUE)
  dir.create(file.path(d, "report", "figdata"), recursive = TRUE)
  file.create(file.path(d, "figures", c("fig1.png", "fig10.png")),
              file.path(d, "report", "figdata", "fig10.csv"))
  writeLines('ggsave("fig10.png")', file.path(d, "report", "figdata", "fig10.R"))
  tf <- trace_figures(d)
  expect_equal(tf$image[tf$stem == "fig10"], "figures/fig10.png")
  expect_true(tf$ok[tf$stem == "fig10"])
  expect_false(tf$ok[tf$stem == "fig1"])
  expect_equal(tf$script[tf$stem == "fig1"], "")
})

test_that("paths: forward slashes, relative paths without regex", {
  expect_false(grepl("\\\\", norm_path(tempdir())))
  expect_equal(rel_path("/a/b (1)/c.txt", "/a/b (1)"), "c.txt")
  expect_equal(rel_path("/a/b (1)/c.txt", "/a/b (1)/"), "c.txt")
})

test_that("registry: backup, rename, create, case-insensitive duplicate", {
  reg <- tempfile(fileext = ".yaml")
  withr_reg <- options(treehouse.registry = reg); on.exit(options(withr_reg))
  parent <- tempfile(); dir.create(parent)
  p <- create_project(parent, "new-paper", apaquarto = FALSE)
  expect_true(dir.exists(p))
  expect_equal(list_projects()$name, "new-paper")
  expect_error(create_project(parent, "new-paper"), "already exists")
  expect_error(create_project(parent, "bad/name"), "folder name")
  rename_project("new-paper", "Paper A")
  expect_equal(list_projects()$name, "Paper A")
  expect_true(file.exists(paste0(reg, ".bak")))
  if (Sys.info()[["sysname"]] %in% c("Darwin", "Windows"))
    expect_error(add_project(toupper(p)), "already a project")
  # a damaged list falls back to the backup
  writeLines("projects: [unclosed", reg)
  expect_warning(df <- list_projects(), "bak")
  expect_equal(nrow(df), 1)
  # removing never touches the folder; the good backup survives the write
  writeLines("x", file.path(p, "plan.md"))
  suppressWarnings(remove_project(suppressWarnings(list_projects())$name))
  expect_equal(length(yaml::read_yaml(paste0(reg, ".bak"))$projects), 1)
  expect_true(file.exists(file.path(p, "plan.md")))
})

test_that("changes since the last look", {
  reg <- tempfile(fileext = ".yaml")
  old <- options(treehouse.registry = reg); on.exit(options(old))
  p <- read_project(system.file("fixtures", "p2-decided", package = "treehouse"))
  mark_seen("p2", p)
  before <- read_seen()[["p2"]]
  expect_null(changes_since(p, before))
  p2 <- p
  p2$log <- rbind(p$log, p$log[1, ])
  p2$leaves$state[p2$leaves$id == "2d"] <- "passed"
  ch <- changes_since(p2, before)
  expect_equal(ch$new_log, 1)
  expect_match(ch$leaf_moves, "^2d ")
})

test_that("service files for macOS, Linux and Windows", {
  expect_match(service_plist(8790, "macos"), "<key>Label</key>")
  expect_match(service_plist(8790, "linux"), "Restart=on-failure")
  expect_match(service_plist(8790, "windows"), "WScript.Shell")
  expect_match(runner_script(8790, loop = TRUE), "repeat")
})

test_that("WITHDRAW takes back the named lines only", {
  f <- tempfile(fileext = ".md")
  writeLines(c(
    "2026-12-03 | NOTE | leaf 2d | run started: R/leaf2d.R | next | mentor",
    "2026-12-03 | NOTE | leaf 2d | checks: 400 of 400 | file | mentor",
    "2026-12-03 | NOTE | leaf 2d | read: passed | ghost row | mentor",
    "2026-12-03 | NOTE | leaf 2c | read: passed | other leaf | mentor",
    "2026-12-03 | DECISION | leaf 2d | rerun | void | author",
    "2026-12-03 | WITHDRAW | leaf 2d | withdraws 2026-12-03 \"checks:\" \"read:\": old sim_lib.R | void | mentor",
    "2026-12-03 | NOTE | leaf 2d | read: rerun passed | new run | mentor",
    "2026-12-04 | WITHDRAW | leaf 2c | withdraws 2026-12-03: all of it | void | mentor"), f)
  l <- read_log(f)
  expect_equal(l$withdrawn, c(FALSE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE))
})
