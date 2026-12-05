test_that("the summary block is read, hidden from the text and drawn as a card", {
  txt <- paste("Ran Gate 4.", "", "```treehouse", "status: fail",
               "result: Gate 4 not passed: D18", "ask: How should sentence 2 change?",
               "option: Drop the location phrase", "option: Point to Table 2",
               "suggest: The first; it changes the least", "```", sep = "\n")
  s <- turn_summary(txt)
  expect_equal(s$status, "fail")
  expect_equal(s$result, "Gate 4 not passed: D18")
  expect_length(s$options, 2)
  expect_true(summary_needs_author(s))
  expect_false(grepl("treehouse", strip_summary(txt)))
  expect_match(strip_summary(txt), "Ran Gate 4.")
  h <- as.character(summary_ui(s, latest = TRUE))
  expect_match(h, "kit-chat-summary-fail", fixed = TRUE)
  expect_match(h, 'data-text="2. Point to Table 2"', fixed = TRUE)
  # an older summary shows no buttons to answer it
  expect_false(grepl("data-kit-chat-fill", as.character(summary_ui(s, latest = FALSE))))

  # options alone mean the author has to choose; a plain pass does not
  expect_equal(turn_summary("```treehouse\noption: A\noption: B\n```")$status, "wait")
  ok <- turn_summary("```treehouse\nstatus: pass\nresult: all fine\n```")
  expect_false(summary_needs_author(ok))
  expect_null(turn_summary("no block here"))
  expect_null(turn_summary(NULL))
  # a full-width colon and a status in the user's language are read; a
  # failure is never shown as done, and an unknown status waits
  zh <- turn_summary("```treehouse\nstatus\uff1a\u6c92\u904e\nresult\uff1a\u95dc\u5361 4 \u6c92\u904e\n```")
  expect_equal(zh$status, "fail")
  expect_match(zh$result, "4")
  expect_equal(turn_summary("```treehouse\nstatus: \u672a\u901a\u904e\n```")$status, "fail")
  expect_equal(turn_summary("```treehouse\nstatus: \u901a\u904e\n```")$status, "pass")
  expect_equal(turn_summary("```treehouse\nstatus: Fail (D18)\n```")$status, "fail")
  expect_equal(turn_summary("```treehouse\nstatus: \u4e0d\u78ba\u5b9a\n```")$status, "wait")
  expect_null(turn_summary("```treehouse\nresult: only a result\n```")$status)
  # the note goes to Claude with the rest
  expect_true(any(grepl("info string is treehouse", chat_args(chat_defaults), fixed = TRUE)))
})

test_that("auto-run stops on a turn that waits for the author", {
  withr::local_options(treehouse.home = withr::local_tempdir())
  path <- system.file("fixtures", "p3-form", package = "treehouse")
  dir <- chat_dir(path)
  sent <- 0
  local_mocked_bindings(chat_send = function(...) { sent <<- sent + 1; "x" })
  auto_set(path, TRUE)
  write_json_file(list(turn = "0001", prompt = "x", status = "done", step = "write",
                       summary = list(status = "wait", ask = "Which framing?")),
                  turn_files(dir, "0001")$meta)
  auto_check()
  expect_equal(sent, 0)
  expect_match(auto_get(dir)$note, "Which framing?", fixed = TRUE)
  expect_true(latest_needs_author(dir))
})

test_that("choices are read from a reply without the block", {
  s <- turn_summary("改字就好。\n\n你回「照建議」，我就改好。")
  expect_equal(s$status, "wait")
  expect_equal(unlist(s$options), "照建議")
  s <- turn_summary("三種做法：\n\n你想怎麼做？\n1. **整張放正文**：表不大時。\n2. 精簡表加附錄\n3. 全部放附錄\n\n我建議選 2。")
  expect_equal(unlist(s$options), c("整張放正文", "精簡表加附錄", "全部放附錄"))
  expect_true(s$guessed)
  s <- turn_summary("請確認：\n1. 這 12 列照表複製，可以嗎？\n2. 路徑也一起改，可以嗎？")
  expect_equal(unlist(s$options), "都可以")
  expect_match(s$ask, "12")
  expect_null(turn_summary("做完了，結果都存在 report/。"))
})
