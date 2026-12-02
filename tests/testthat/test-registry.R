test_that("a folder binds to exactly one project", {
  withr_reg <- tempfile(fileext = ".yaml")
  old <- options(treehouse.registry = withr_reg)
  on.exit(options(old))
  d1 <- tempfile(); dir.create(d1)
  d2 <- tempfile(); dir.create(d2)

  expect_equal(nrow(list_projects()), 0)
  add_project(d1, "one")
  expect_equal(list_projects()$name, "one")
  expect_error(add_project(d1, "again"), "already a project")
  expect_error(add_project(d2, "one"), "name exists")
  expect_error(add_project(file.path(d1, "nope")), "not found")

  add_project(d2)
  expect_equal(list_projects()$name, c("one", basename(d2)))

  d3 <- tempfile(); dir.create(d3)
  relocate_project("one", d3)
  expect_equal(list_projects()$path[1], normalizePath(d3))
  expect_error(relocate_project("one", d2), "already a project")

  remove_project("one")
  expect_equal(nrow(list_projects()), 1)
  expect_true(dir.exists(d3))  # folder untouched
})

test_that("missing and not-started folders are reported, not errors", {
  d <- tempfile(); dir.create(d)
  expect_equal(read_project(d)$state, "not started")
  unlink(d, recursive = TRUE)
  expect_equal(read_project(d)$state, "missing")
})
