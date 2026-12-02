# A stand-in for `claude -p --output-format stream-json`, for tests.
args <- commandArgs(trailingOnly = TRUE)
prompt <- paste(readLines(file("stdin"), warn = FALSE), collapse = "\n")
writeLines(paste(args, collapse = "\n"), "fake-args.txt")
emit <- function(x) { cat(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null"), "\n", sep = ""); flush(stdout()) }
sid <- if ("--resume" %in% args) args[which(args == "--resume") + 1] else "sess-1"
emit(list(type = "system", subtype = "init", session_id = sid))
if (grepl("sleep", prompt)) Sys.sleep(30)
emit(list(type = "assistant", message = list(
  usage = list(input_tokens = 10, cache_read_input_tokens = 1000, cache_creation_input_tokens = 5),
  content = list(list(type = "tool_use", name = "Read", input = list(file_path = file.path(getwd(), "plan.md"))),
                 list(type = "text", text = "Done. <img src=x onerror=alert(1)> `a<b` [x](javascript:alert(1))")))))
cat("2026-12-03 | NOTE | 2a | fake line | test | Claude\n", file = "log.md", append = TRUE)
den <- if (grepl("bash", prompt) && !any(grepl("^Bash\\(", args)))
  list(list(tool_name = "Bash", tool_use_id = "t1", tool_input = list(command = "Rscript run.R"))) else list()
cost <- if (sid == "sess-1" && !"--resume" %in% args) 0.5 else 0.8
emit(list(type = "result", subtype = "success", is_error = FALSE, session_id = sid,
          total_cost_usd = cost, duration_ms = 1200, result = "Done.", permission_denials = den))
