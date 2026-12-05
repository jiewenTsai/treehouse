test_that("the picker lists folders, marks projects and bound ones, hides dot folders", {
  root <- file.path(tempfile("pick"), "papers")
  dir.create(file.path(root, "alpha"), recursive = TRUE)
  dir.create(file.path(root, "Beta"))
  dir.create(file.path(root, ".hidden"))
  writeLines("# plan", file.path(root, "Beta", "plan.md"))
  writeLines("x", file.path(root, "notes.txt"))
  l <- folder_listing(root, bound = file.path(root, "alpha"))
  expect_equal(l$dirs$name, c("alpha", "Beta"))
  expect_equal(l$dirs$project, c(FALSE, TRUE))
  expect_equal(l$dirs$bound, c(TRUE, FALSE))
  expect_equal(l$parent, norm_path(dirname(root)))
  expect_false(l$more)
  expect_equal(folder_listing(root, max = 1)$more, TRUE)
})

test_that("the picker starts at home when the folder is gone, and the root has no parent", {
  expect_equal(folder_listing(file.path(tempdir(), "no-such-folder"))$path, home_dir())
  root <- if (.Platform$OS.type == "windows") "C:/" else "/"
  expect_true(is.na(folder_listing(root, max = 5)$parent))
})

test_that("shortcuts keep their names and include folders that hold projects", {
  up <- tempfile("projects-here")
  dir.create(file.path(up, "p1"), recursive = TRUE)
  sc <- folder_shortcuts(file.path(up, "p1"))
  expect_false(is.null(names(sc)))
  expect_true(norm_path(up) %in% sc)
  expect_false(anyDuplicated(tolower(sc)) > 0)
})

test_that("cards show the whole path with a copy button and a menu", {
  p <- list(state = "missing", path = "/fake/paper one", name = "p")
  h <- as.character(project_card(p, "p"))
  expect_match(h, "/fake/paper one", fixed = TRUE)
  expect_match(h, "data-copy=\"/fake/paper one\"", fixed = TRUE)
  expect_match(h, "thCardAct(&quot;p&quot;, &#39;remove&#39;)", fixed = TRUE)
  expect_match(h, "thCardAct(&quot;p&quot;, &#39;relocate&#39;)", fixed = TRUE)
})

test_that("the chat is a side panel, not a tab", {
  expect_false("chat" %in% names(project_tabs))
  h <- as.character(chat_ui())
  expect_match(h, "id=\"chat_panel\"", fixed = TRUE)
  expect_match(h, "id=\"chat_text\"", fixed = TRUE)
  # other pages open it through this function
  expect_match(h, "window.thChatToggle = function(open)", fixed = TRUE)
})
