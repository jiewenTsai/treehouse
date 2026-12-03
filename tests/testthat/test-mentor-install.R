fake_mentor_repo <- function() {
  root <- withr::local_tempdir(.local_envir = parent.frame())
  top <- file.path(root, "mentor-skill-main")
  for (s in c("mentor", "mentor-testing")) {
    dir.create(file.path(top, "skills", s, "references"), recursive = TRUE)
    writeLines(c("---", paste0("name: ", s), "metadata:", "  version: \"9.9.0\"", "---"),
               file.path(top, "skills", s, "SKILL.md"))
  }
  dir.create(file.path(top, "skills", "not-ours"))
  writeLines("x", file.path(top, "skills", "not-ours", "SKILL.md"))
  tb <- file.path(root, "m.tar.gz")
  withr::with_dir(root, utils::tar(tb, "mentor-skill-main", compression = "gzip"))
  tb
}

test_that("a mentor installed with /plugin install is found", {
  cd <- withr::local_tempdir()
  withr::local_options(treehouse.claude_dir = cd)
  expect_equal(find_mentor_plugin(), "")
  p <- file.path(cd, "plugins", "cache", "mentor-skill", "mentor", "8.6.0")
  dir.create(file.path(p, ".claude-plugin"), recursive = TRUE)
  dir.create(file.path(p, "skills", "mentor"), recursive = TRUE)
  writeLines("x", file.path(p, "skills", "mentor", "SKILL.md"))
  writeLines(jsonlite::toJSON(list(version = 2, plugins = list(
    "egm@egm" = list(list(installPath = "/nowhere")),
    "mentor@mentor-skill" = list(list(installPath = p)))), auto_unbox = TRUE),
    file.path(cd, "plugins", "installed_plugins.json"))
  expect_equal(find_mentor_plugin(), norm_path(p))
  cfg <- chat_defaults; cfg$skills_dir <- file.path(cd, "skills")
  expect_equal(mentor_found(cfg)[["kind"]], "plugin")
  expect_true(norm_path(p) %in% chat_plugin_dirs(cfg))
})

test_that("installing mentor copies its skills and backs up the old ones", {
  withr::local_options(treehouse.home = withr::local_tempdir())
  tb <- fake_mentor_repo()
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "mentor")); writeLines("old", file.path(dir, "mentor", "SKILL.md"))
  dir.create(file.path(dir, "mine")); writeLines("keep", file.path(dir, "mine", "SKILL.md"))
  made <- suppressMessages(treehouse_install_mentor(dir, source = tb))
  expect_setequal(basename(made), c("mentor", "mentor-testing"))
  expect_match(readLines(file.path(dir, "mentor", "SKILL.md"))[4], "9.9.0")
  expect_false(dir.exists(file.path(dir, "not-ours")))
  expect_equal(readLines(file.path(dir, "mine", "SKILL.md")), "keep")
  bk <- list.files(file.path(getOption("treehouse.home"), "backup"), full.names = TRUE)
  expect_equal(readLines(file.path(bk[1], "mentor", "SKILL.md")), "old")
  expect_true(file.exists(th_mentor_mark()))
  cfg <- chat_defaults; cfg$skills_dir <- dir
  expect_equal(mentor_found(cfg)[["kind"]], "skills")
})

test_that("the chat and the check use the same mentor", {
  cd <- withr::local_tempdir()
  withr::local_options(treehouse.claude_dir = cd)
  sk <- file.path(cd, "skills"); dir.create(file.path(sk, "mentor"), recursive = TRUE)
  writeLines("x", file.path(sk, "mentor", "SKILL.md"))
  pl <- file.path(cd, "myplugin"); dir.create(file.path(pl, ".claude-plugin"), recursive = TRUE)
  cfg <- chat_defaults; cfg$skills_dir <- sk
  expect_equal(mentor_found(cfg)[["kind"]], "skills")
  expect_false(any(grepl("myplugin", chat_plugin_dirs(cfg))))
  cfg$mentor_plugin <- pl
  expect_equal(mentor_found(cfg)[["path"]], norm_path(pl))
  expect_equal(chat_plugin_dirs(cfg)[1], norm_path(pl))
})
