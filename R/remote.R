# Remote Control: the project's chat opens to Remote Control, to use from
# another computer or the phone. treehouse starts the same conversation (same tools, mentor plugin and system prompt) as a
# background Claude Code session with Remote Control on, named after the
# project, and locks its own chat panel until the author takes it back.
# Taking it back stops that session and keeps its conversation id, so the
# chat here carries on from what was said remotely.

remote_file <- function(dir) file.path(dir, "remote.json")
remote_get <- function(dir) {
  f <- remote_file(dir)
  if (file.exists(f)) tryCatch(read_json_file(f), error = function(e) NULL)
}
remote_active <- function(dir) file.exists(remote_file(dir))

remote_busy_msg <- "\u9019\u6bb5\u5c0d\u8a71\u73fe\u5728\u958b\u653e\u9060\u7aef\u64cd\u4f5c\u4e2d\u3002\u5148\u6309\u300c\u6536\u56de\u300d\uff0c\u518d\u5728\u9019\u88e1\u8b1b\u3002"

# run the claude program once and return what it printed
claude_cli <- function(args, cfg = chat_config(), wd = NULL, timeout = 60) {
  claude <- find_claude(cfg)
  if (!nzchar(claude)) stop("\u627e\u4e0d\u5230 claude \u7a0b\u5f0f\u3002", call. = FALSE)
  cmd <- claude; pre <- character()
  if (grepl("\\.cmd$", claude, ignore.case = TRUE)) { cmd <- "cmd.exe"; pre <- c("/c", claude) }
  r <- processx::run(cmd, c(pre, args), wd = wd, env = chat_env(), timeout = timeout,
                     error_on_status = FALSE)
  paste(r$stdout, r$stderr, sep = "\n")
}

# the background sessions Claude Code knows about; NULL when it could not
# be asked (no claude, no answer), which is not the same as none
remote_agents <- function(cfg = chat_config(), all = FALSE, timeout = 20) {
  out <- tryCatch(claude_cli(c("agents", "--json", if (all) "--all"), cfg, timeout = timeout),
                  error = function(e) "")
  js <- sub("^[^\\[]*", "", out)
  if (!grepl("^\\[", js)) return(NULL)
  tryCatch(jsonlite::fromJSON(js, simplifyVector = FALSE), error = function(e) NULL)
}

remote_gone_states <- c("stopped", "exited", "failed", "error", "killed", "dead", "crashed")

# Is the background session still there? A reboot or a crash ends it while
# remote.json stays, and the chat here would stay locked with nothing on
# the other side. Asked at most once a minute (the answer is kept in
# remote.json, shared by every browser tab); NA while it cannot be told.
remote_alive <- function(dir, cfg = chat_config(), every = 60) {
  r <- remote_get(dir)
  if (is.null(r)) return(NA)
  if (isTRUE(r$lost)) return(FALSE)
  now <- as.numeric(Sys.time())
  if (!is.null(r$checked) && now - as.numeric(r$checked) < every) return(NA)
  a <- remote_agents(cfg, all = TRUE, timeout = 10)
  r$checked <- now
  if (!is.null(a)) {
    me <- Filter(function(x) identical(x$id, r$id), a)
    r$lost <- !length(me) || tolower(me[[1]]$state %||% "") %in% remote_gone_states
  }
  write_json_file(r, remote_file(dir))
  if (is.null(a)) NA else !isTRUE(r$lost)
}

#' Open a project's chat to Remote Control
#'
#' Starts the project's conversation in the background with Remote Control
#' on, under the given name, and locks the chat panel here.
#' @param path The project folder.
#' @param name The name it shows under in the Claude app.
#' @param cfg Settings from [chat_config()].
#' @return The record kept in remote.json.
#' @keywords internal
remote_start <- function(path, name, cfg = chat_config()) {
  path <- norm_path(path)
  dir <- chat_dir(path)
  if (remote_active(dir)) return(remote_get(dir))
  if (chat_running(dir)) stop("Claude \u9084\u5728\u505a\u4e0a\u4e00\u53e5\uff0c\u7b49\u5b83\u505a\u5b8c\u518d\u958b\u653e\u9060\u7aef\u3002", call. = FALSE)
  name <- gsub("[^A-Za-z0-9_.-]+", "-", name)
  st <- chat_state(dir)
  args <- chat_args(cfg, st$session_id, plugin_dirs = chat_plugin_dirs(cfg), remote = name,
                    read_dirs = chat_read_dirs(path))
  out <- claude_cli(args, cfg, wd = path, timeout = 90)
  id <- regmatches(out, regexpr("backgrounded[^0-9a-f]*[0-9a-f]{8}", out))
  if (!length(id)) {
    if (grepl("trust", out, ignore.case = TRUE))
      stop(paste0("Claude Code \u9084\u6c92\u4fe1\u4efb\u9019\u500b\u8cc7\u6599\u593e\uff0c\u6240\u4ee5\u80cc\u666f\u958b\u4e0d\u8d77\u4f86\u3002\u6309\u300c\u5728\u7d42\u7aef\u6a5f\u63a5\u8457\u505a\u300d\uff0c",
                  "\u5728\u7d42\u7aef\u6a5f\u88e1\u540c\u610f\u4fe1\u4efb\u9019\u500b\u8cc7\u6599\u593e\uff0c\u95dc\u6389\u5f8c\u518d\u6309\u4e00\u6b21\u300c\u958b\u653e\u9060\u7aef\u64cd\u4f5c\u300d\u3002"), call. = FALSE)
    stop(paste0("\u958b\u4e0d\u8d77\u4f86\uff1a", trimws(utils::tail(strsplit(out, "\n")[[1]], 1))), call. = FALSE)
  }
  r <- list(id = sub(".*([0-9a-f]{8})$", "\\1", id), name = name,
            started = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), session_in = st$session_id)
  write_json_file(r, remote_file(dir))
  r
}

# The web link of the session, read from its log. The link shows up a few
# seconds after the start, so it is asked for a few times, further apart
# each time, and then no more: each ask runs claude and holds up the app.
remote_url_waits <- c(0, 10, 20, 40, 80, 160)
remote_url <- function(dir, cfg = chat_config()) {
  r <- remote_get(dir)
  if (is.null(r)) return(NULL)
  if (!is.null(r$url)) return(r$url)
  tries <- as.integer(r$url_tries %||% 0L)
  if (tries >= length(remote_url_waits) || isTRUE(r$lost)) return(NULL)
  now <- as.numeric(Sys.time())
  if (now < as.numeric(r$url_next %||% 0)) return(NULL)
  out <- tryCatch(claude_cli(c("logs", r$id), cfg, timeout = 10), error = function(e) "")
  u <- regmatches(out, regexpr("https://claude\\.ai/code/session_[A-Za-z0-9]+", out))
  r <- remote_get(dir) %||% r
  if (length(u)) r$url <- u else {
    r$url_tries <- tries + 1L
    r$url_next <- now + remote_url_waits[min(tries + 2L, length(remote_url_waits))]
  }
  write_json_file(r, remote_file(dir))
  if (length(u)) u
}

#' Take a project's chat back from Remote Control
#'
#' Stops the background session, keeps its conversation id for the chat
#' here, and removes it from Claude Code's list.
#' @param path The project folder.
#' @param cfg Settings from [chat_config()].
#' @keywords internal
#' @return Invisibly, TRUE when the conversation id came back (the chat
#'   here goes on from what was said remotely), FALSE when it did not, NA
#'   when the chat was not open remotely.
remote_stop <- function(path, cfg = chat_config()) {
  dir <- chat_dir(path)
  r <- remote_get(dir)
  if (is.null(r)) return(invisible(NA))
  tryCatch(claude_cli(c("stop", r$id), cfg, timeout = 30), error = function(e) "")
  a <- Filter(function(x) identical(x$id, r$id), remote_agents(cfg, all = TRUE) %||% list())
  sid <- if (length(a)) a[[1]]$sessionId
  got <- !is.null(sid) && nzchar(sid)
  if (got) {
    st <- chat_state(dir)
    st$session_id <- sid
    write_json_file(st, file.path(dir, "chat.json"))
  }
  tryCatch(claude_cli(c("rm", r$id), cfg, timeout = 30), error = function(e) "")
  unlink(remote_file(dir))
  invisible(got)
}

# the notice that stands in for the chat while it is open remotely
remote_ui <- function(r, url = NULL) {
  if (is.null(r)) return(NULL)
  # the session is gone: say so, and offer the way to unlock
  if (isTRUE(r$lost)) return(htmltools::div(class = "th-remote th-remote-lost",
    htmltools::strong("\u26a0\ufe0f \u9060\u7aef\u5df2\u7d93\u4e2d\u65b7"),
    htmltools::p("\u80cc\u666f\u90a3\u6bb5 Claude\uff08", htmltools::code(r$name),
      "\uff09\u5df2\u7d93\u4e0d\u5728\u4e86\uff0c\u4f8b\u5982\u96fb\u8166\u91cd\u958b\u904e\u3002\u6309\u300c\u6536\u56de\u5230 treehouse\u300d\u89e3\u958b\u9019\u88e1\uff0c\u518d\u63a5\u8457\u8b1b\u3002"),
    htmltools::div(class = "th-remote-btns", remote_stop_btn())))
  htmltools::div(class = "th-remote",
    htmltools::strong("\U0001f310 \u9019\u6bb5\u5c0d\u8a71\u958b\u653e\u9060\u7aef\u64cd\u4f5c\u4e2d"),
    htmltools::p("\u5728\u5176\u4ed6\u96fb\u8166\u6216\u624b\u6a5f\u4e0a\u7684 Claude \u627e\u300c", htmltools::code(r$name),
      "\u300d\u63a5\u8457\u8b1b\uff1a\u684c\u9762 app \u7684 Code \u5206\u9801\u3001\u624b\u6a5f app\uff0c\u6216\u700f\u89bd\u5668\u958b claude.ai/code \u90fd\u53ef\u4ee5\u3002\u9019\u88e1\u5148\u9396\u4f4f\uff0c\u514d\u5f97\u5169\u908a\u540c\u6642\u5beb\u3002\u9019\u53f0\u96fb\u8166\u8981\u958b\u8457\uff0ctreehouse \u4e5f\u8981\u958b\u8457\u3002"),
    htmltools::p(class = "kit-hint",
      "\u5728\u9060\u7aef\u8b1b\u7684\u8a71\u4e0d\u6703\u51fa\u73fe\u5728\u9019\u88e1\uff0c\u6539\u5230\u7684\u6a94\u6848\u770b\u5f97\u5230\u3002\u80cc\u666f\u5de5\u4f5c\u8dd1\u5b8c\u7684\u901a\u77e5\uff0c\u6536\u56de\u5f8c\u624d\u6703\u9001\u7d66 Claude\uff1b\u81ea\u52d5\u63a5\u7e8c\u4e5f\u6703\u7b49\u6536\u56de\u5f8c\u624d\u7e7c\u7e8c\u3002"),
    htmltools::div(class = "th-remote-btns",
      if (!is.null(url)) htmltools::tags$a(class = "btn btn-sm btn-outline-info", href = url,
        target = "_blank", rel = "noopener", "\u6253\u958b\u9023\u7d50"),
      remote_stop_btn()))
}

remote_stop_btn <- function() htmltools::tags$button(type = "button", class = "btn btn-sm btn-warning",
  onclick = "Shiny.setInputValue('remote_stop', Math.random(), {priority: 'event'})",
  "\u6536\u56de\u5230 treehouse")
