# The chat tab: talk to Claude Code about one project, from inside treehouse.
#
# treehouse itself still never writes into a project. Claude does, in the
# project folder, through `claude -p`. What Claude may use is set by command
# line flags, not by asking it nicely:
#   --restricted          no shell, no code running, file tools confined to
#                         the project folder, user settings ignored
#   --strict-mcp-config   no connectors (Gmail, Calendar, Notion ...)
#   --permission-mode dontAsk + --allowedTools
#                         anything not on the list is refused, and the refusal
#                         is reported, so the user can allow it once
# The server owns the claude process. Its output goes to a file under
# ~/.treehouse/projects/<id>/runs/, so a reload of the page, or a second
# browser tab, shows the same turn.

# ---- settings ----------------------------------------------------------------

chat_defaults <- list(
  claude = "",            # path to the claude program; "" = look on PATH
  model = "",             # "" = Claude Code's default
  effort = "",            # "" = Claude Code's default; low ... max
  web = FALSE,            # allow WebSearch and WebFetch without asking
  run_r = FALSE,          # allow Rscript and quarto without asking
  budget_usd = 3,         # stop a turn that costs more than this
  phase_chat = TRUE,      # a new phase starts a new conversation
  mentor_plugin = "",     # a mentor plugin folder (has .claude-plugin/)
  skills_dir = "~/.claude/skills"  # personal skills to pass along
)

chat_config_path <- function() file.path(th_home(), "config.yaml")

#' Settings for the chat tab
#'
#' Read from `~/.treehouse/config.yaml`. `set_chat_config()` changes some of
#' them and keeps the rest.
#' @param ... Settings to change: `claude`, `model`, `effort`, `web`, `run_r`, `budget_usd`,
#'   `phase_chat`, `mentor_plugin`, `skills_dir`.
#' @return The settings, as a list.
#' @export
chat_config <- function() {
  f <- chat_config_path()
  x <- if (file.exists(f)) tryCatch(
    yaml::yaml.load(paste(read_lines_utf8(f), collapse = "\n")),
    error = function(e) NULL) else NULL
  cfg <- chat_defaults
  for (k in intersect(names(x), names(cfg))) if (!is.null(x[[k]])) cfg[[k]] <- x[[k]]
  cfg$web <- isTRUE(as.logical(cfg$web))
  cfg$run_r <- isTRUE(as.logical(cfg$run_r))
  cfg$phase_chat <- !isFALSE(as.logical(cfg$phase_chat))
  cfg$budget_usd <- suppressWarnings(as.numeric(cfg$budget_usd))
  if (!length(cfg$budget_usd) || is.na(cfg$budget_usd)) cfg$budget_usd <- chat_defaults$budget_usd
  for (k in c("claude", "model", "effort", "mentor_plugin", "skills_dir"))
    cfg[[k]] <- as.character(cfg[[k]] %||% "")[1]
  if (!cfg$effort %in% chat_efforts) cfg$effort <- ""
  cfg
}

#' @rdname chat_config
#' @export
set_chat_config <- function(...) {
  new <- list(...)
  bad <- setdiff(names(new), names(chat_defaults))
  if (length(bad)) stop("Unknown setting: ", paste(bad, collapse = ", "), call. = FALSE)
  cfg <- chat_config()
  for (k in names(new)) cfg[[k]] <- new[[k]]
  dir.create(th_home(), recursive = TRUE, showWarnings = FALSE)
  write_atomic(yaml::as.yaml(cfg), chat_config_path())
  invisible(chat_config())
}

# The claude program, or "" when it cannot be found
find_claude <- function(cfg = chat_config()) {
  if (nzchar(cfg$claude)) return(if (file.exists(path.expand(cfg$claude))) norm_path(cfg$claude) else "")
  for (nm in c("claude", "claude.exe", "claude.cmd")) {
    w <- Sys.which(nm)
    if (nzchar(w)) return(norm_path(w))
  }
  # a background job has a short PATH; look where installers put it
  home <- path.expand("~")
  cand <- c(file.path(home, ".local", "bin", "claude"), "/opt/homebrew/bin/claude",
            "/usr/local/bin/claude", file.path(home, ".claude", "local", "claude"),
            file.path(Sys.getenv("APPDATA"), "npm", "claude.cmd"),
            file.path(home, ".local", "bin", "claude.exe"))
  hit <- cand[file.exists(cand)]
  if (length(hit)) norm_path(hit[1]) else ""
}

chat_efforts <- c("", "low", "medium", "high", "xhigh", "max")

# ---- tools -------------------------------------------------------------------

# always allowed: reading and editing inside the project, skills, and
# subagents (they get the same limits; mentor uses them for readers that
# did not write the draft)
chat_safe_tools <- c("Read", "Edit", "Write", "Glob", "Grep", "Skill", "Agent")
# offered to Claude but refused unless allowed, so a refusal is reported
chat_ask_tools <- c("Bash", "WebSearch", "WebFetch")

# running R and rendering, when the user turned that on
chat_run_rules <- c("Bash(Rscript:*)", "Bash(quarto:*)")

chat_allowed <- function(cfg, extra = character()) {
  unique(c(chat_safe_tools, if (isTRUE(cfg$web)) c("WebSearch", "WebFetch"),
           if (isTRUE(cfg$run_r)) chat_run_rules, extra))
}

chat_system_note <- paste(
  "You are running inside treehouse, a local dashboard, in the project folder.",
  "You can read and edit files in this folder, use skills and start subagents.",
  "Files outside this folder (and the skill folders) are refused, so stay inside it.",
  "To change a file always use Edit or Write, never a shell script (python, sed, awk,",
  "a heredoc or cat >): such scripts are refused. To look at files use Read, Glob and",
  "Grep rather than ls, cat or grep in the shell.",
  "Running commands and using the internet are refused unless the user allows them.",
  "If a call is refused and Read, Edit, Write, Glob or Grep can do the same job, do it",
  "that way and keep going; do not stop for it. Only when no allowed tool can do it:",
  "treehouse shows the user a button under your reply to allow that exact call, and",
  "pressing it sends you a message to try again with it allowed. So then say in one",
  "line what you tried and why, and end your turn; do not ask the user to change settings.",
  "In shell commands do not redirect output into files (> file): such a command is",
  "always refused. Let the script write its own files.",
  "Put one command per line, without comments or $( ). To copy files use plain",
  "`cp from to`, one file per line: cp with any option (-p, -r, -R) is always refused,",
  "even when the user allows it. To copy a folder or keep file dates, write a short R",
  "script with file.copy(..., recursive = TRUE, copy.date = TRUE) and run it with Rscript.",
  "Never ask the user to run a command in a terminal; find a way that treehouse allows.",
  "Anything you start in the background is stopped when your turn ends. So for a",
  "command that may take more than about five minutes (a long Rscript, a simulation,",
  "a quarto render), do not run it yourself: write what it is for, then end your reply",
  "with a line of its own, `treehouse-job: Rscript path/to/script.R` (Rscript or quarto",
  "only, run from the project folder, no pipes or redirection). treehouse runs it apart",
  "from this turn and, when it ends, sends you a message with its exit status and the",
  "last lines of its output; carry on from there. Never ask the user to run it in a",
  "terminal, and do not wait or poll for it.",
  "A spending cap, if you see one, is for this turn only; the next message starts afresh,",
  "so when a turn's budget runs low, stop at a clean point and say what is left.",
  "On the first turn of a conversation, read status.yaml, plan.md and the last 30 lines",
  "of log.md before anything else, and carry on from them; read further back in",
  "log.md, tests.md or the archives only when a question needs it.",
  "Never copy a file to keep its old version (no .bak, dated copies, backup folders or",
  "per-round change notes): treehouse keeps every file as it was before each turn and",
  "the author can put it back. Keep plan.md and tests.md current: replaced text moves",
  "to plan-archive.md or tests-archive.md, a rerun changes rows of tests.md in place,",
  "and each log.md line stays short (about 200 characters; detail goes in a file).",
  "Read placement.yaml too if there is one: the author's choice for each figure, table",
  "and formula (by label or figure file stem): main (in the body), appendix (in the",
  "appendix) or off (left out of the paper; keep it in report/ and do not cite it).",
  "When you write, revise or assemble the paper, make it match, and say what you moved.",
  "Only the author writes placement.yaml; never write it yourself.",
  "At the start of every turn, read author-notes.md if there is one: notes from the",
  "author. Answer each open note (do it, or say why not) with a line under it,",
  "`> Claude YYYY-MM-DD: ...`, and set its status to done, cannot or kept (a rule for",
  "all later work); never change the author's text. Kept notes bind every later step,",
  "writing above all. If a note would change a claim or a number, ask first.",
  "When you run a gate in a subagent, start it with model sonnet unless the user asks",
  "for another model, and give it the files changed since the gate last ran.",
  "There are no connectors (mail, calendar, Notion). Reply in the user's language.")

# A plugin folder holding copies of the user's personal skills, since
# --restricted does not read ~/.claude. Skills the mentor plugin already has
# are left out, so its newer copy wins.
prepare_skill_plugin <- function(cfg) {
  src <- path.expand(cfg$skills_dir %||% "")
  if (!nzchar(src) || !dir.exists(src)) return(character())
  dirs <- list.dirs(src, recursive = FALSE)
  dirs <- dirs[file.exists(file.path(dirs, "SKILL.md"))]
  if (nzchar(cfg$mentor_plugin)) {
    have <- basename(list.dirs(file.path(path.expand(cfg$mentor_plugin), "skills"), recursive = FALSE))
    dirs <- dirs[!basename(dirs) %in% have]
  }
  if (!length(dirs)) return(character())
  out <- file.path(th_home(), "skills-plugin")
  unlink(file.path(out, "skills"), recursive = TRUE)
  dir.create(file.path(out, ".claude-plugin"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(out, "skills"), recursive = TRUE, showWarnings = FALSE)
  writeLines(jsonlite::toJSON(list(name = "my-skills", version = "1.0.0",
    description = "Copies of personal skills, made by treehouse for its chat tab"),
    auto_unbox = TRUE, pretty = TRUE), file.path(out, ".claude-plugin", "plugin.json"))
  for (d in dirs) file.copy(d, file.path(out, "skills"), recursive = TRUE)
  norm_path(out)
}

chat_plugin_dirs <- function(cfg) {
  found <- mentor_found(cfg)
  cfg$mentor_plugin <- if (found[["kind"]] == "plugin") found[["path"]] else ""
  c(if (nzchar(cfg$mentor_plugin)) cfg$mentor_plugin, prepare_skill_plugin(cfg))
}

# A literature folder kept above the project (a few papers sharing one, as
# plan.md's ../../literature/ paths do). --restricted confines file tools to
# the project, so without this every check against a source is refused.
chat_read_dirs <- function(path, up = 2L) {
  if (is.null(path) || !nzchar(path)) return(character())
  out <- character(); d <- start <- norm_path(path)
  for (i in seq_len(up)) {
    up_d <- dirname(d)
    if (identical(up_d, d)) break
    d <- up_d
    lit <- file.path(d, "literature")
    if (dir.exists(lit) && !startsWith(paste0(start, "/"), paste0(norm_path(lit), "/")))
      out <- c(out, norm_path(lit))
  }
  out
}

# The command line for one turn. The prompt goes in on stdin.
# With remote = TRUE the same session settings start an interactive
# session in the background with Remote Control on (see remote.R).
chat_args <- function(cfg, session_id = NULL, extra = character(),
                      plugin_dirs = character(), remote = NULL, read_dirs = character()) {
  allowed <- chat_allowed(cfg, extra)
  tools <- unique(c(chat_safe_tools, chat_ask_tools, sub("\\(.*$", "", extra)))
  c(if (is.null(remote)) c("-p", "--output-format", "stream-json", "--verbose")
    else c("--bg", "--remote-control", remote, "--name", remote),
    "--restricted", "--strict-mcp-config",
    "--permission-mode", "dontAsk",
    "--tools", paste(tools, collapse = ","),
    "--allowedTools", allowed,
    "--append-system-prompt", paste(chat_system_note, summary_note,
      if (length(read_dirs)) paste("The literature folder outside the project can be read too:",
        paste(read_dirs, collapse = ", "))),
    # --restricted skips the user's settings, so say it here: a full context
    # is compacted, not cut off
    "--autocompact", "auto",
    if (is.null(remote) && is.finite(cfg$budget_usd) && cfg$budget_usd > 0)
      c("--max-budget-usd", format(cfg$budget_usd)),
    if (nzchar(cfg$model)) c("--model", cfg$model),
    if (nzchar(cfg$effort %||% "")) c("--effort", cfg$effort),
    unlist(lapply(plugin_dirs, function(d) c("--plugin-dir", d))),
    # a skill reads its own reference files, which sit outside the project
    unlist(lapply(c(plugin_dirs, read_dirs), function(d) c("--add-dir", d))),
    if (!is.null(session_id) && nzchar(session_id)) c("--resume", session_id))
}

# Claude Code refuses cp with any option (-p, -r, -R) whatever the rules say,
# so allowing such a call again cannot help
never_allowed <- function(rule) any(grepl("^Bash\\(cp\\s+-", unlist(rule)))

turn_reminder <- paste(
  "(treehouse: end this reply with the ```treehouse block, as the system prompt says;",
  "put any question for me in its ask: line and each choice in an option: line.)")

# a refused call that runs R or quarto, which the settings can allow for good
is_run_rule <- function(rule) any(grepl("^Bash\\((Rscript|R|quarto)( |\\))", unlist(rule)))

# The rules that allow one refused call again. Claude Code checks each line
# and each part of a chained or piped command on its own, so a rule for the
# whole script never matches; one rule per part does (read-only parts like
# tail pass anyway, and comment lines are skipped).
denial_rule <- function(tool, input) {
  if (identical(tool, "Bash") && !is.null(input$command)) {
    lines <- trimws(strsplit(input$command, "\n", fixed = TRUE)[[1]])
    lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
    parts <- unlist(strsplit(lines, "\\s*(&&|\\|\\||;|\\|)\\s*"))
    parts <- trimws(gsub("\\s*2>(&1|/dev/null)", "", parts))
    parts <- unique(parts[nzchar(parts)])
    return(paste0("Bash(", parts, ")"))
  }
  if (identical(tool, "WebFetch") && !is.null(input$url)) {
    host <- sub("^https?://([^/:]+).*$", "\\1", input$url)
    return(paste0("WebFetch(domain:", host, ")"))
  }
  tool
}

# ---- where runs are kept -----------------------------------------------------

chat_dir <- function(path) {
  path <- norm_path(path)
  tmp <- tempfile(); on.exit(unlink(tmp))
  writeLines(tolower(path), tmp, useBytes = TRUE)
  id <- substr(unname(tools::md5sum(tmp)), 1, 10)
  slug <- gsub("[^A-Za-z0-9_-]+", "-", basename(path))
  d <- file.path(th_home(), "projects", paste0(substr(slug, 1, 40), "-", id))
  dir.create(file.path(d, "runs"), recursive = TRUE, showWarnings = FALSE)
  if (!file.exists(file.path(d, "path.txt"))) writeLines(path, file.path(d, "path.txt"))
  d
}

read_json_file <- function(f, default = list()) {
  if (!file.exists(f)) return(default)
  tryCatch(jsonlite::fromJSON(paste(read_lines_utf8(f), collapse = "\n"),
                              simplifyVector = FALSE), error = function(e) default)
}
# the same, kept until the file's size or time changes: a turn's meta is
# read every few seconds while a project is open
json_cache <- new.env(parent = emptyenv())
read_json_cached <- function(f, default = list()) {
  i <- file.info(f, extra_cols = FALSE)
  if (is.na(i$size)) return(default)
  key <- paste(i$size, format(i$mtime, "%Y-%m-%d %H:%M:%OS6"))
  hit <- json_cache[[f]]
  if (!is.null(hit) && identical(hit$key, key)) return(hit$value)
  v <- read_json_file(f, default)
  assign(f, list(key = key, value = v), envir = json_cache)
  v
}
write_json_file <- function(x, f) {
  write_atomic(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", digits = NA,
                                pretty = TRUE), f)
}

phase_rank <- function(tab) match(tab, c("start", "p1", "p2", "p3"), nomatch = 0L)

# A conversation with no turns yet
chat_empty_state <- function() list(session_id = NULL, cost_total = 0, context = 0, turns = 0)

chat_state <- function(dir) read_json_file(file.path(dir, "chat.json"), chat_empty_state())

#' Start a new conversation for a project
#'
#' The next message starts a fresh Claude Code session. Earlier turns stay
#' on the page.
#' @param path The project folder.
#' @keywords internal
chat_new_session <- function(path) {
  d <- chat_dir(path)
  write_json_file(chat_empty_state(), file.path(d, "chat.json"))
  invisible(TRUE)
}

turn_files <- function(dir, turn) {
  b <- file.path(dir, "runs", turn)
  list(meta = paste0(b, ".meta.json"), out = paste0(b, ".jsonl"),
       err = paste0(b, ".err.txt"), prompt = paste0(b, ".prompt.txt"),
       before = paste0(b, ".before.rds"), restore = paste0(b, ".restore.rds"))
}

chat_turns <- function(dir) {
  f <- list.files(file.path(dir, "runs"), "^\\d{4}\\.meta\\.json$")
  sort(sub("\\.meta\\.json$", "", f))
}

# ---- running a turn ----------------------------------------------------------

th_state$runs <- list()   # chat_dir -> list(px, turn)

chat_running <- function(dir) {
  r <- th_state$runs[[dir]]
  !is.null(r) && isTRUE(tryCatch(r$px$is_alive(), error = function(e) FALSE))
}

# The environment for claude: drop the variables that make it think it runs
# inside another Claude Code session, and put quarto on PATH, since the copy
# bundled with RStudio or Positron is not there and Claude runs `quarto`.
chat_env <- function(quarto = quarto_bin()) {
  e <- Sys.getenv()
  e <- e[!names(e) %in% c("CLAUDECODE", "CLAUDE_CODE_ENTRYPOINT", "CLAUDE_CODE_SSE_PORT")]
  if (length(quarto) && nzchar(quarto %||% "") && file.exists(quarto)) {
    dir <- normalizePath(dirname(quarto), mustWork = FALSE)
    old <- strsplit(e[["PATH"]] %||% "", .Platform$path.sep, fixed = TRUE)[[1]]
    if (!dir %in% old) e[["PATH"]] <- paste(c(dir, old), collapse = .Platform$path.sep)
  }
  pe <- pandoc_env(quarto, e[["PATH"]] %||% "")
  for (k in names(pe)) e[[k]] <- pe[[k]]
  # one LANG, set when missing or empty (a second LANG entry would be
  # ambiguous)
  if (!"LANG" %in% names(e) || !nzchar(e[["LANG"]])) e[["LANG"]] <- "en_US.UTF-8"
  stats::setNames(as.character(e), names(e))
}

#' Send a message to Claude about a project
#'
#' Starts one `claude -p` turn in the project folder and returns at once.
#' The turn runs in the background; [chat_check()] finishes it.
#' @param path The project folder.
#' @param prompt The message.
#' @param extra Rules allowed for this turn only, like `"Bash(Rscript run.R)"`.
#' @param cfg Settings from [chat_config()].
#' @param step The flow step this message carries out, if any.
#' @param origin Who sent it: "user", "auto" (auto-run) or "job".
#' @return The turn number, as text.
#' @keywords internal
chat_send <- function(path, prompt, extra = character(), cfg = chat_config(),
                      step = NULL, origin = "user") {
  path <- norm_path(path)
  if (!dir.exists(path)) stop("The project folder does not exist.", call. = FALSE)
  if (!nzchar(trimws(prompt))) stop("The message is empty.", call. = FALSE)
  dir <- chat_dir(path)
  if (chat_running(dir)) stop("Claude is still working on the last message.", call. = FALSE)
  if (remote_active(dir)) stop(remote_busy_msg, call. = FALSE)
  claude <- find_claude(cfg)
  if (!nzchar(claude)) stop("Cannot find the claude program. Set its path in the chat settings.", call. = FALSE)
  # an earlier turn left running by a restart is closed first
  for (t in chat_turns(dir)) chat_finish(path, dir, t)

  st <- chat_state(dir)
  p0 <- tryCatch(read_project(path), error = function(e) NULL)
  # moving on to a later phase starts a new conversation; the files carry
  # what came before. A failed gate that sends the project back keeps the
  # conversation, since the fix needs what was just said.
  phase <- if (!is.null(p0) && identical(p0$state, "ok")) unname(current_tab(p0))
  new_phase <- isTRUE(cfg$phase_chat) && !is.null(st$session_id) && !is.null(phase) &&
    !is.null(st$phase) && phase_rank(phase) > phase_rank(st$phase)
  # a conversation grown long starts afresh too: past this size Claude
  # follows its own old replies, costs more per turn and finds the point
  # less well. A short note carries on from the last turn.
  new_long <- !new_phase && long_chat(st)
  handoff <- if (new_phase || new_long) handoff_note(dir, new_long)
  # chat.json is reset only once claude has started, so a failed start
  # keeps the old conversation
  if (new_phase || new_long) st <- chat_empty_state()
  turns <- chat_turns(dir)
  turn <- sprintf("%04d", if (length(turns)) as.integer(max(turns)) + 1L else 1L)
  f <- turn_files(dir, turn)
  writeLines(enc2utf8(prompt), f$prompt, useBytes = TRUE)
  # files unchanged since the last snapshot keep the text already read;
  # not compressed, since the file lives only until the turn ends
  saveRDS(list(files = snapshot_files(path, prev = snap_cache[[path]]),
               seen = if (!is.null(p0) && identical(p0$state, "ok")) seen_snapshot(p0)),
          f$before, compress = FALSE)
  meta <- list(turn = turn, prompt = prompt, extra = as.list(extra),
               started = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
               status = "running", session_in = st$session_id,
               cost_before = st$cost_total %||% 0, model = cfg$model, effort = cfg$effort,
               phase = phase, new_phase = new_phase, new_long = new_long,
               step = step, origin = origin)
  write_json_file(meta, f$meta)

  args <- chat_args(cfg, st$session_id, extra, chat_plugin_dirs(cfg),
                    read_dirs = chat_read_dirs(path))
  cmd <- claude; pre <- character()
  if (grepl("\\.cmd$", claude, ignore.case = TRUE)) { cmd <- "cmd.exe"; pre <- c("/c", claude) }
  # a reminder the author does not see: in a long conversation Claude may
  # follow its own earlier replies over the system prompt
  stdin_f <- sub("\\.prompt\\.txt$", ".stdin.txt", f$prompt)
  writeLines(enc2utf8(c(prompt, "", handoff, turn_reminder)), stdin_f, useBytes = TRUE)
  px <- tryCatch(processx::process$new(
    cmd, c(pre, args), wd = path, stdin = stdin_f, stdout = f$out, stderr = f$err,
    env = chat_env(), cleanup_tree = TRUE),
    error = function(e) e)
  if (inherits(px, "error")) {
    meta$status <- "error"; meta$error <- conditionMessage(px)
    write_json_file(meta, f$meta)
    stop(conditionMessage(px), call. = FALSE)
  }
  if (new_phase || new_long) write_json_file(st, file.path(dir, "chat.json"))
  th_state$runs[[dir]] <- list(px = px, turn = turn)
  turn
}

#' Stop the turn that is running
#' @param path The project folder.
#' @keywords internal
chat_cancel <- function(path) {
  dir <- chat_dir(path)
  r <- th_state$runs[[dir]]
  if (is.null(r)) return(invisible(FALSE))
  tryCatch(r$px$kill_tree(), error = function(e) tryCatch(r$px$kill(), error = function(e) NULL))
  chat_finish(path, dir, r$turn, status = "cancelled")
  invisible(TRUE)
}

#' Finish turns whose claude process has ended
#'
#' Safe to call often: a turn is finished once. Returns TRUE while a turn
#' is still running.
#' @param path The project folder.
#' @keywords internal
chat_check <- function(path) {
  dir <- chat_dir(path)
  if (chat_running(dir)) return(TRUE)
  r <- th_state$runs[[dir]]
  if (!is.null(r)) chat_finish(path, dir, r$turn)
  FALSE
}

chat_finish <- function(path, dir, turn, status = NULL) {
  f <- turn_files(dir, turn)
  meta <- read_json_file(f$meta)
  if (!identical(meta$status, "running")) return(invisible(meta))
  if (is.null(status) && chat_running(dir) && identical(th_state$runs[[dir]]$turn, turn))
    return(invisible(meta))
  ev <- parse_stream(f$out)
  res <- ev$result
  meta$status <- status %||% (if (is.null(res)) "interrupted"
                              else if (isTRUE(res$is_error)) "error" else "done")
  meta$ended <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  meta$session_out <- res$session_id %||% ev$session_id %||% meta$session_in
  if (!is.null(res$total_cost_usd)) {
    same <- identical(meta$session_out, meta$session_in)
    meta[["cost"]] <- res$total_cost_usd - if (same) as.numeric(meta$cost_before %||% 0) else 0
    meta$cost_total <- res$total_cost_usd
  }
  meta$result_text <- res$result
  meta$summary <- turn_summary(res$result)
  meta$subtype <- res$subtype
  meta$duration_s <- if (!is.null(res$duration_ms)) round(res$duration_ms / 1000) else NULL
  meta$context <- ev$context
  meta$model_used <- ev$model
  meta$window <- ev$window
  meta$denials <- lapply(res$permission_denials %||% list(), function(d) list(
    tool = d$tool_name %||% "", what = tool_summary(d$tool_name %||% "", d$tool_input %||% list(), path),
    rule = denial_rule(d$tool_name %||% "", d$tool_input %||% list())))
  # long runs Claude handed over, run apart from the turn
  if (identical(meta$status, "done"))
    meta$jobs <- jobs_from_turn(path, turn, meta$result_text, meta$extra)
  if (is.null(res) && file.exists(f$err)) {
    err <- tryCatch(utils::tail(read_lines_utf8(f$err), 8), error = function(e) character())
    meta$error <- paste(err, collapse = "\n")
  }
  meta$login <- needs_login(c(meta$result_text, meta$error))
  before <- tryCatch(readRDS(f$before), error = function(e) NULL)
  if (!is.null(before)) {
    after <- snapshot_files(path, prev = before$files)
    assign(norm_path(path), after, envir = snap_cache)
    meta$files <- compare_snapshots(before$files, after)
    p1 <- tryCatch(read_project(path), error = function(e) NULL)
    if (!is.null(p1) && !is.null(before$seen)) meta$progress <- changes_since(p1, before$seen)
    # the text of each file this turn changed or removed, as it was before:
    # small, and kept so the author can put a file back later
    ch <- vapply(meta$files, function(x) x$file, "")
    old <- lapply(before$files[intersect(ch, names(before$files))], function(x) x$text)
    old <- old[!vapply(old, is.null, TRUE)]
    if (length(old)) saveRDS(old, f$restore)
    unlink(f$before)
  }
  write_json_file(meta, f$meta)

  st <- chat_state(dir)
  if (!is.null(meta$session_out)) {
    if (!identical(st$session_id, meta$session_out)) st$turns <- 0
    st$session_id <- meta$session_out
  }
  if (!is.null(meta$cost_total)) st$cost_total <- meta$cost_total
  # the furthest phase this conversation has reached
  if (!is.null(meta$phase) && (is.null(st$phase) || isTRUE(meta$new_phase) ||
      phase_rank(meta$phase) > phase_rank(st$phase))) st$phase <- meta$phase
  if (!is.null(ev$context)) st$context <- ev$context
  if (!is.null(ev$model)) st$model <- ev$model
  if (!is.null(ev$window)) st$window <- ev$window
  if (!is.null(ev$skills)) st$skills <- as.list(ev$skills)
  save_usage(ev$limits)
  st$effort <- meta$effort
  st$turns <- (st$turns %||% 0) + 1
  write_json_file(st, file.path(dir, "chat.json"))
  if (identical(th_state$runs[[dir]]$turn, turn)) th_state$runs[[dir]] <- NULL
  invisible(meta)
}

# ---- reading claude's output -------------------------------------------------

# A finished turn's output does not change, so the history reads each one once
stream_cache <- new.env(parent = emptyenv())
parse_stream_cached <- function(file) {
  i <- file.info(file, extra_cols = FALSE)
  if (is.na(i$size)) return(parse_stream(file))
  key <- paste(i$size, format(i$mtime, "%Y-%m-%d %H:%M:%OS6"))
  hit <- stream_cache[[file]]
  if (!is.null(hit) && identical(hit$key, key)) return(hit$value)
  v <- parse_stream(file)
  assign(file, list(key = key, value = v), envir = stream_cache)
  v
}

# The events of one turn: Claude's text, the tools it used, and the result.
parse_stream <- function(file) {
  out <- list(events = list(), result = NULL, session_id = NULL, context = NULL,
              model = NULL, window = NULL, skills = NULL, limits = NULL)
  if (!file.exists(file)) return(out)
  lines <- tryCatch(read_lines_utf8(file), error = function(e) character())
  for (l in lines[nzchar(lines)]) {
    d <- tryCatch(jsonlite::fromJSON(l, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(d)) next   # a line still being written
    if (identical(d$type, "system") && identical(d$subtype, "init")) {
      out$session_id <- d$session_id
      out$model <- d$model
      out$skills <- unlist(d$skills %||% d$slash_commands)
    } else if (identical(d$type, "system") && identical(d$subtype, "compact_boundary")) {
      out$events[[length(out$events) + 1]] <- list(kind = "compact",
        pre = d$compact_metadata$pre_tokens %||% NA)
    } else if (identical(d$type, "rate_limit_event")) {
      out$limits <- rate_limits(d$rate_limit_info, out$limits)
    } else if (identical(d$type, "assistant")) {
      u <- d$message$usage
      if (!is.null(u)) out$context <- sum(unlist(u[c("input_tokens", "cache_read_input_tokens",
                                                     "cache_creation_input_tokens")]), na.rm = TRUE)
      for (b in d$message$content) {
        if (identical(b$type, "text") && nzchar(trimws(b$text %||% "")))
          out$events[[length(out$events) + 1]] <- list(kind = "text", text = b$text)
        else if (identical(b$type, "tool_use"))
          out$events[[length(out$events) + 1]] <- list(kind = "tool", name = b$name,
                                                        input = b$input %||% list())
      }
    } else if (identical(d$type, "result")) {
      out$result <- d
      mu <- d$modelUsage
      if (length(mu)) {
        k <- if (!is.null(out$model) && out$model %in% names(mu)) out$model else names(mu)[1]
        out$window <- mu[[k]]$contextWindow
      }
    }
  }
  out
}

# The subscription's usage windows from a rate_limit_event: share used (0-1)
# and when it resets, per window (seven_day, five_hour, ...)
rate_limits <- function(info, out = NULL) {
  out <- out %||% list()
  w <- info$unifiedWindows
  if (length(w)) {
    for (k in names(w)) if (!is.null(w[[k]]$utilization))
      out[[k]] <- list(used = as.numeric(w[[k]]$utilization), resets = w[[k]]$resetsAt %||% NA)
  } else if (!is.null(info$rateLimitType) && !is.null(info$utilization)) {
    out[[info$rateLimitType]] <- list(used = as.numeric(info$utilization), resets = info$resetsAt %||% NA)
  }
  out
}

# The last usage seen, for every project: the limits belong to the account
usage_path <- function() file.path(th_home(), "usage.json")
save_usage <- function(limits) {
  if (!length(limits)) return(invisible())
  old <- read_usage()
  for (k in names(limits)) old$windows[[k]] <- limits[[k]]
  old$seen <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  write_json_file(old, usage_path())
}
read_usage <- function() {
  u <- tryCatch(read_json_file(usage_path()), error = function(e) NULL)
  if (is.null(u)) list(windows = list()) else u
}

# One short line for a tool call, in plain words
tool_summary <- function(name, input, root = NULL) {
  f <- function(x) if (is.null(x)) "" else if (!is.null(root)) rel_path(x, root) else x
  cut <- function(x, n = 80) { x <- gsub("\\s+", " ", x %||% ""); if (nchar(x) > n) paste0(substr(x, 1, n), "\u2026") else x }
  switch(name,
    Read = paste("\u8b80", f(input$file_path)),
    Edit = paste("\u6539", f(input$file_path)),
    MultiEdit = paste("\u6539", f(input$file_path)),
    Write = paste("\u5beb", f(input$file_path)),
    Glob = paste("\u627e\u6a94\u6848", cut(input$pattern)),
    Grep = paste("\u641c\u5c0b", cut(input$pattern)),
    Skill = paste("\u8f09\u5165 skill", input$skill %||% input$command %||% ""),
    Agent = paste("\u958b\u5b50\u4ee3\u7406\uff1a", cut(input$description %||% "")),
    Task = paste("\u958b\u5b50\u4ee3\u7406\uff1a", cut(input$description %||% "")),
    Bash = paste("\u57f7\u884c", cut(input$command)),
    WebSearch = paste("\u4e0a\u7db2\u641c\u5c0b", cut(input$query)),
    WebFetch = paste("\u8b80\u7db2\u9801", cut(input$url)),
    name)
}

# ---- what changed in the folder ----------------------------------------------

text_ext <- c("md", "markdown", "txt", "yaml", "yml", "qmd", "rmd", "r", "py",
              "tex", "bib", "csv", "json", "toml", "css", "html", "lua")
skip_dirs <- c(".git", "renv", "node_modules", ".Rproj.user", ".quarto", "_freeze")

# The files of a project that can change in a turn. Raw output, earlier
# report versions and tidied-away files never do, and can be thousands of
# files: those folders are not walked at all.
walk_project <- function(path, skip = c(skip_dirs, "archive", ".treehouse"),
                         report_skip = c("estimates", "old")) {
  walk <- function(d, skip) {
    e <- list.files(d, all.files = FALSE, full.names = TRUE, include.dirs = TRUE, no.. = TRUE)
    isd <- dir.exists(e)
    sub <- e[isd & !(basename(e) %in% skip)]
    c(e[!isd], unlist(lapply(sub, list.files, recursive = TRUE, full.names = TRUE)))
  }
  fs <- walk(path, skip)
  rd <- file.path(path, "report")
  if (dir.exists(rd) && !("report" %in% skip))
    fs <- c(fs[!startsWith(fs, paste0(rd, "/"))], walk(rd, report_skip))
  fs[!grepl("(^|/)(\\.git|renv|node_modules)/", fs)]
}

# The text of a file, read again only when its size or time changes
text_cache <- new.env(parent = emptyenv())
read_text_cached <- function(f) {
  i <- file.info(f, extra_cols = FALSE)
  if (is.na(i$size)) return("")
  key <- paste(i$size, format(i$mtime, "%Y-%m-%d %H:%M:%OS6"))
  hit <- text_cache[[f]]
  if (!is.null(hit) && identical(hit$key, key)) return(hit$value)
  v <- tryCatch(paste(read_lines_utf8(f), collapse = "\n"), error = function(e) "")
  assign(f, list(key = key, value = v), envir = text_cache)
  v
}

# The last snapshot of each project, so the next turn reads only the files
# that changed since
snap_cache <- new.env(parent = emptyenv())

# Files in a project: size and time for all, text for small text files.
# A file with the same size and time as in `prev` keeps its text from there.
snapshot_files <- function(path, max_text = 5e5, max_total = 2e7, prev = NULL) {
  path <- norm_path(path)
  fs <- walk_project(path)
  rel <- rel_path(fs, path)
  info <- file.info(fs, extra_cols = FALSE)
  size <- info$size
  mt <- format(info$mtime, "%Y-%m-%d %H:%M:%OS6")
  out <- vector("list", length(fs)); names(out) <- rel
  # files with the same size and time as before: taken over whole
  same <- logical(length(fs))
  if (length(prev)) {
    j <- match(rel, names(prev))
    hit <- which(!is.na(j))
    ps <- vapply(prev[j[hit]], function(x) as.numeric(x$size %||% NA), 0)
    pm <- vapply(prev[j[hit]], function(x) x$mtime %||% "", "")
    ok <- hit[!is.na(ps) & ps == size[hit] & pm == mt[hit]]
    out[ok] <- prev[j[ok]]
    same[ok] <- TRUE
  }
  has_text <- vapply(out, function(x) !is.null(x$text), TRUE)
  total <- sum(size[same & has_text])
  readable <- tolower(tools::file_ext(fs)) %in% text_ext & !is.na(size) & size <= max_text
  for (i in which(!same)) {
    txt <- NULL
    if (readable[i] && total < max_total) {
      txt <- tryCatch(read_lines_utf8(fs[i]), error = function(e) NULL)
      total <- total + size[i]
    }
    out[[i]] <- list(size = size[i], mtime = mt[i], text = txt)
  }
  out
}

compare_snapshots <- function(before, after) {
  if (is.null(before)) return(list())
  changed <- list()
  for (f in union(names(before), names(after))) {
    a <- before[[f]]; b <- after[[f]]
    if (is.null(a)) {
      changed[[length(changed) + 1]] <- list(file = f, kind = "added",
        add = length(b$text), del = 0, diff = if (!is.null(b$text)) paste0("+", utils::head(b$text, 200)))
    } else if (is.null(b)) {
      changed[[length(changed) + 1]] <- list(file = f, kind = "removed", add = 0,
                                             del = length(a$text), diff = character(),
                                             restore = !is.null(a$text))
    } else if (!identical(a$size, b$size) || !identical(a$mtime, b$mtime)) {
      if (!is.null(a$text) && !is.null(b$text)) {
        if (identical(a$text, b$text)) next
        d <- line_diff(a$text, b$text)
        changed[[length(changed) + 1]] <- list(file = f, kind = "modified",
          add = sum(startsWith(d, "+")), del = sum(startsWith(d, "-")), diff = d)
      } else {
        changed[[length(changed) + 1]] <- list(file = f, kind = "modified", add = NA,
                                               del = NA, diff = character())
      }
    }
  }
  changed
}

# A unified-style diff of two sets of lines, with `context` lines around each
# change. Lines start with "+", "-", " " or "@" (a gap).
line_diff <- function(old, new, context = 2L, max_cells = 4e6) {
  n <- length(old); m <- length(new)
  pre <- 0L
  while (pre < min(n, m) && identical(old[pre + 1L], new[pre + 1L])) pre <- pre + 1L
  suf <- 0L
  while (suf < min(n, m) - pre && identical(old[n - suf], new[m - suf])) suf <- suf + 1L
  a <- old[seq_len(n - pre - suf) + pre]
  b <- new[seq_len(m - pre - suf) + pre]
  if (as.numeric(length(a)) * length(b) > max_cells) {
    ops <- c(paste0("-", a), paste0("+", b))
  } else {
    # longest common subsequence on the changed middle. Lines become
    # integers, and each row of the table is one vector step: from the
    # right, a cell is the larger of the row below and a match plus one,
    # carried left by cummax.
    la <- length(a); lb <- length(b)
    u <- unique(c(a, b)); ia <- match(a, u); ib <- match(b, u)
    L <- matrix(0L, la + 1L, lb + 1L)
    for (i in rev(seq_len(la))) {
      nx <- L[i + 1L, ]
      cand <- pmax(nx[seq_len(lb)], ifelse(ib == ia[i], nx[seq_len(lb) + 1L] + 1L, 0L))
      L[i, seq_len(lb)] <- rev(cummax(rev(cand)))
    }
    ops <- character(la + lb); k <- 0L; i <- 1L; j <- 1L
    while (i <= la || j <= lb) {
      k <- k + 1L
      if (i <= la && j <= lb && ia[i] == ib[j]) { ops[k] <- paste0(" ", a[i]); i <- i + 1L; j <- j + 1L }
      else if (i <= la && (j > lb || L[i + 1L, j] >= L[i, j + 1L])) { ops[k] <- paste0("-", a[i]); i <- i + 1L }
      else { ops[k] <- paste0("+", b[j]); j <- j + 1L }
    }
    ops <- ops[seq_len(k)]
  }
  # paste0() on no lines would give one stray " "
  ctx <- function(x) if (length(x)) paste0(" ", x) else character()
  all <- c(ctx(old[seq_len(pre)]), ops, ctx(old[seq_len(suf) + n - suf]))
  ch <- which(!startsWith(all, " "))
  if (!length(ch)) return(character())
  keep <- rep(FALSE, length(all))
  for (k in ch) keep[max(1L, k - context):min(length(all), k + context)] <- TRUE
  out <- character(); last <- 0L
  for (k in which(keep)) {
    if (last && k > last + 1L) out <- c(out, "@ \u2026")
    out <- c(out, all[k]); last <- k
  }
  out
}

# ---- showing it --------------------------------------------------------------

# Markdown from Claude, made safe: raw HTML is shown as text and only web and
# mail links stay links.
safe_markdown <- function(text) {
  pm <- math_protect(text %||% "")
  lines <- strsplit(pm$text, "\n", fixed = TRUE)[[1]]
  fence <- FALSE
  for (i in seq_along(lines)) {
    if (grepl("^\\s*(```|~~~)", lines[i])) { fence <- !fence; next }
    if (fence) next
    # escape "<" outside inline code; inside code, markdown escapes it
    m <- gregexpr("`+[^`]*`+", lines[i])
    code <- regmatches(lines[i], m)[[1]]
    rest <- gsub("<", "&lt;", regmatches(lines[i], m, invert = TRUE)[[1]], fixed = TRUE)
    out <- rest[1]
    for (k in seq_along(code)) out <- paste0(out, code[k], rest[k + 1])
    lines[i] <- out
  }
  html <- commonmark::markdown_html(paste(lines, collapse = "\n"), extensions = TRUE)
  html <- gsub('href="(?!https?://|mailto:|#)[^"]*"', 'href="#"', html, perl = TRUE, ignore.case = TRUE)
  html <- gsub("<a href=", '<a target="_blank" rel="noopener noreferrer" href=', html, fixed = TRUE)
  # a wide table scrolls sideways inside its own box, not the page
  html <- gsub("<table>", '<div class="th-tscroll"><table>', html, fixed = TRUE)
  html <- gsub("</table>", "</table></div>", html, fixed = TRUE)
  htmltools::HTML(math_restore(html, pm$math))
}

# LaTeX in Markdown: $$...$$, \[...\], \(...\) and $...$ are taken out
# before the Markdown is rendered (so _ and \ stay as written) and put back
# as \( \) or \[ \] spans for MathJax. Code blocks and inline code are
# left alone.
math_protect <- function(text) {
  math <- list()
  put <- function(tex, display) {
    math[[length(math) + 1]] <<- list(tex = tex, display = display)
    paste0("THMATH", length(math), "X")
  }
  sub_all <- function(x, re, display) {
    m <- gregexpr(re, x, perl = TRUE)
    hits <- regmatches(x, m)[[1]]
    if (!length(hits)) return(x)
    parts <- regmatches(x, m, invert = TRUE)[[1]]
    tex <- vapply(hits, function(h) sub(re, "\\1", h, perl = TRUE), "", USE.NAMES = FALSE)
    out <- parts[1]
    for (k in seq_along(hits)) out <- paste0(out, put(tex[k], display), parts[k + 1])
    out
  }
  one <- function(x) {
    # inline code first, so math inside it is left alone
    codes <- character()
    m <- gregexpr("`+[^`]*`+", x)
    cs <- regmatches(x, m)[[1]]
    if (length(cs)) {
      parts <- regmatches(x, m, invert = TRUE)[[1]]
      x <- parts[1]
      for (k in seq_along(cs)) { codes[k] <- cs[k]; x <- paste0(x, "THCODE", k, "X", parts[k + 1]) }
    }
    x <- sub_all(x, "(?s)\\$\\$(.+?)\\$\\$", TRUE)
    x <- sub_all(x, "(?s)\\\\\\[(.+?)\\\\\\]", TRUE)
    x <- sub_all(x, "(?s)\\\\\\((.+?)\\\\\\)", FALSE)
    x <- sub_all(x, "(?<![\\\\$\\w])\\$(?=[^\\s$])([^$\\n]*?[^\\s$\\\\])\\$(?![\\w$])", FALSE)
    for (k in rev(seq_along(codes))) x <- sub(paste0("THCODE", k, "X"), codes[k], x, fixed = TRUE)
    x
  }
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  if (!length(lines)) return(list(text = text, math = math))
  fence <- grepl("^\\s*(```|~~~)", lines)
  inside <- (cumsum(fence) %% 2 == 1) | fence
  # runs of lines outside code fences are worked on together ($$ may span lines)
  run <- cumsum(c(TRUE, diff(inside) != 0))
  out <- vapply(split(seq_along(lines), run), function(ix) {
    chunk <- paste(lines[ix], collapse = "\n")
    if (inside[ix[1]]) chunk else one(chunk)
  }, "")
  list(text = paste(out, collapse = "\n"), math = math)
}

math_restore <- function(html, math) {
  for (k in rev(seq_along(math))) {
    m <- math[[k]]
    tex <- htmltools::htmlEscape(trimws(m$tex))
    rep <- if (m$display) paste0('<span class="th-math th-math-d">\\[', tex, '\\]</span>')
           else paste0('<span class="th-math">\\(', tex, '\\)</span>')
    html <- gsub(paste0("THMATH", k, "X"), rep, html, fixed = TRUE)
  }
  # a display formula alone in its paragraph does not need the paragraph
  gsub('<p>(<span class="th-math th-math-d">.*?</span>)</p>', "\\1", html, perl = TRUE)
}

fmt_usd <- function(x) if (is.null(x) || is.na(x)) "" else sprintf("US$%.2f", x)

status_label <- c(running = "\u9032\u884c\u4e2d", done = "\u5b8c\u6210", error = "\u51fa\u932f",
                  cancelled = "\u5df2\u505c\u6b62", interrupted = "\u4e2d\u65b7\uff08app \u91cd\u958b\u904e\uff09")

turn_ui <- function(path, dir, turn, latest = TRUE) {
  f <- turn_files(dir, turn)
  meta <- read_json_file(f$meta)
  ev <- parse_stream_cached(f$out)
  running <- identical(meta$status, "running")
  # the tools Claude used, grouped between its messages
  body <- list(); tools <- character()
  flush <- function() {
    if (length(tools)) body[[length(body) + 1]] <<- htmltools::div(class = "th-chat-tools",
      lapply(tools, function(t) htmltools::div(t)))
    tools <<- character()
  }
  for (e in ev$events) {
    if (e$kind == "tool") tools <- c(tools, tool_summary(e$name, e$input, path))
    else if (e$kind == "compact") { flush(); body[[length(body) + 1]] <- htmltools::div(class = "th-chat-compact",
      "\u5c0d\u8a71\u5feb\u6eff\u4e86\uff0c\u5df2\u81ea\u52d5\u58d3\u7e2e\uff1a\u524d\u9762\u7684\u5167\u5bb9\u63db\u6210\u6458\u8981\uff0c\u5c0d\u8a71\u7e7c\u7e8c\u3002") }
    else { flush(); body[[length(body) + 1]] <- htmltools::div(class = "th-chat-claude", safe_markdown(strip_summary(strip_job_lines(e$text)))) }
  }
  flush()
  # the files whose text before this turn was kept, and so can be put back
  kept <- if (file.exists(f$restore)) tryCatch(names(readRDS(f$restore)), error = function(e) NULL)
  foot <- turn_footer(meta, turn, latest, kept = kept)
  htmltools::div(class = paste("th-turn", if (running) "th-turn-running"),
    if (isTRUE(meta$new_long)) htmltools::div(class = "th-chat-compact",
      "\u4e0a\u4e00\u6bb5\u5c0d\u8a71\u592a\u9577\u4e86\uff0c\u9019\u53e5\u958b\u4e86\u65b0\u5c0d\u8a71\uff1aClaude \u5f9e status.yaml\u3001plan.md \u548c\u7d00\u9304\u63a5\u7e8c\uff0c\u53e6\u5916\u5e36\u8457\u4e0a\u4e00\u8f2a\u7684\u7d50\u679c\u3002"),
    if (isTRUE(meta$new_phase)) htmltools::div(class = "th-chat-compact",
      "\u9032\u5165\u65b0\u7684\u4e00\u671f\uff0c\u9019\u53e5\u958b\u4e86\u65b0\u5c0d\u8a71\uff1aClaude \u5f9e plan.md\u3001log.md\u3001tests.md \u63a5\u7e8c\uff0c\u4e0d\u8b80\u4e4b\u524d\u7684\u5c0d\u8a71\u3002"),
    htmltools::div(class = "th-chat-user",
      htmltools::span(class = "th-chat-when", meta$started %||% ""),
      htmltools::div(meta$prompt %||% "")),
    body,
    if (running) htmltools::div(class = "th-chat-wait", "Claude \u6b63\u5728\u505a\u2026"),
    foot,
    # what came out and what to decide, last, next to the chat box
    if (!running) summary_ui(meta$summary %||% turn_summary(meta$result_text), latest))
}

# Claude Code says so when it is not logged in, or the login has expired
needs_login <- function(text) {
  text <- paste(unlist(text), collapse = "\n")
  grepl("not logged in|please run /login|invalid api key|authentication_error|oauth token has expired|login required",
        text, ignore.case = TRUE)
}

login_hint_ui <- function() {
  htmltools::div(class = "th-chat-denied",
    htmltools::strong("Claude Code \u9084\u6c92\u767b\u5165\uff0c\u6216\u767b\u5165\u904e\u671f\u4e86"),
    htmltools::p("treehouse \u7528\u7684\u662f\u9019\u53f0\u96fb\u8166\u4e0a\u7684 Claude Code\u3002\u6309\u4e0b\u9762\u7684\u6309\u9215\u6253\u958b\u7d42\u7aef\u6a5f\uff0c\u8f38\u5165 /login \u7167\u756b\u9762\u767b\u5165\uff0c\u767b\u5165\u5f8c\u56de\u4f86\u91cd\u9001\u9019\u4e00\u53e5\u3002"),
    htmltools::tags$button(type = "button", class = "btn btn-sm btn-outline-warning",
      onclick = "Shiny.setInputValue('chat_terminal', Math.random(), {priority: 'event'})",
      "\u6253\u958b\u7d42\u7aef\u6a5f\u767b\u5165"))
}

# Allow buttons sit under the latest turn only: an older refusal is stale.
turn_footer <- function(meta, turn, latest = TRUE, kept = NULL) {
  if (identical(meta$status, "running")) return(NULL)
  st <- meta$status %||% "done"
  line <- paste(c(status_label[[st]] %||% st,
                  if (!is.null(meta$duration_s)) paste0(meta$duration_s, " \u79d2"),
                  if (!is.null(meta[["cost"]])) paste("\u9019\u4e00\u8f2a", fmt_usd(meta[["cost"]])),
                  if (identical(meta$subtype, "error_max_budget_usd")) "\u8d85\u904e\u9810\u7b97\uff0c\u5df2\u505c\u4e0b",
                  if (length(meta$extra)) paste("\u9019\u4e00\u8f2a\u5141\u8a31\uff1a", paste(unlist(meta$extra), collapse = "\u3001"))),
                collapse = " \u00b7 ")
  files <- meta$files %||% list()
  prog <- meta$progress
  den <- meta$denials %||% list()
  htmltools::div(class = "th-chat-foot",
    htmltools::div(class = paste("th-chat-status", paste0("th-st-", st)), line),
    if (isTRUE(meta$login)) login_hint_ui(),
    if (!is.null(meta$error) && nzchar(meta$error))
      htmltools::tags$pre(class = "th-raw", meta$error),
    if (length(den)) htmltools::div(class = "th-chat-denied",
      htmltools::strong("\u88ab\u64cb\u4e0b\u7684\u52d5\u4f5c"),
      lapply(seq_along(den), function(i) htmltools::div(
        htmltools::code(den[[i]]$what),
        if (latest && never_allowed(den[[i]]$rule)) htmltools::span(class = "text-muted small",
          "Claude Code \u4e0d\u8b93 cp \u5e36\u53c3\u6578\uff0c\u5141\u8a31\u4e5f\u6c92\u7528\u3002\u8acb Claude \u6539\u7528 R \u8907\u88fd\u3002")
        else if (latest) htmltools::tags$button(type = "button", class = "btn btn-sm btn-outline-warning th-allow",
          onclick = sprintf("Shiny.setInputValue('chat_allow', {turn: %s, i: %d, n: Math.random()}, {priority: 'event'})",
                            js_quote(turn), i),
          "\u5141\u8a31\u4e00\u6b21\u518d\u8a66"),
        if (latest && is_run_rule(den[[i]]$rule)) htmltools::tags$button(type = "button",
          class = "btn btn-sm btn-outline-warning th-allow",
          onclick = sprintf("Shiny.setInputValue('chat_allow', {turn: %s, i: %d, always_r: true, n: Math.random()}, {priority: 'event'})",
                            js_quote(turn), i),
          "\u4ee5\u5f8c\u90fd\u5141\u8a31\u57f7\u884c R")))),
    turn_jobs_ui(meta$jobs, turn, latest),
    if (!is.null(prog)) htmltools::div(class = "th-chat-progress",
      htmltools::strong("\u5c08\u6848\u7684\u8b8a\u5316"),
      htmltools::tags$ul(
        if (isTRUE(prog$new_log > 0)) htmltools::tags$li(sprintf("\u7d00\u9304\u591a\u4e86 %d \u884c", prog$new_log)),
        lapply(unlist(prog$leaf_moves), function(x) htmltools::tags$li("\u8449\u5b50 ", x)),
        if (length(prog$added)) htmltools::tags$li("\u65b0\u8449\u5b50\uff1a", paste(unlist(prog$added), collapse = "\u3001")),
        if (isTRUE(prog$next_changed)) htmltools::tags$li("\u4e0b\u4e00\u6b65\u6539\u4e86"))),
    if (length(files)) htmltools::div(class = "th-chat-files",
      htmltools::strong(sprintf("\u6539\u4e86 %d \u500b\u6a94", length(files))),
      lapply(files, function(x) file_diff_ui(x, turn = if (x$file %in% kept) turn))))
}

file_diff_ui <- function(x, turn = NULL) {
  kind <- switch(x$kind, added = "\u65b0\u6a94", removed = "\u522a\u6389", "\u4fee\u6539")
  n <- if (is.na(x$add %||% NA)) "" else sprintf(" +%s \u2212%s", x$add, x$del)
  d <- unlist(x$diff)
  # a text file this turn changed or removed can be put back as it was
  can <- !is.null(turn) && !identical(x$kind, "added")
  htmltools::tags$details(class = "th-diff",
    htmltools::tags$summary(htmltools::code(x$file), " ", kind, n,
      if (can) htmltools::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary th-restore",
        onclick = sprintf("event.preventDefault(); Shiny.setInputValue('chat_restore', {turn: %s, file: %s, n: Math.random()}, {priority: 'event'})",
                          js_quote(turn), js_quote(x$file)),
        "\u9084\u539f\u6210\u9019\u8f2a\u4e4b\u524d")),
    # built as one string: whitespace between tags would show inside <pre>
    if (length(d)) htmltools::tags$pre(class = "th-raw th-diff-body", htmltools::HTML(paste0(
      '<span class="', vapply(substr(d, 1, 1), function(k) switch(k,
        "+" = "th-add", "-" = "th-del", "@" = "th-gap", "th-ctx"), ""), '">',
      htmltools::htmlEscape(d), "</span>", collapse = "\n")))
    else htmltools::p(class = "kit-hint", "\u4e0d\u662f\u6587\u5b57\u6a94\uff0c\u6216\u592a\u5927\uff0c\u4e0d\u986f\u793a\u5167\u5bb9\u3002"))
}

# Is this browser connection from this computer, to this computer? Stops other
# websites (cross-site WebSocket requests) and DNS rebinding from driving the
# chat.
local_request <- function(req) {
  host <- tolower(req$HTTP_HOST %||% "")
  ok_host <- grepl("^(127\\.0\\.0\\.1|localhost|\\[::1\\])(:[0-9]+)?$", host)
  origin <- tolower(req$HTTP_ORIGIN %||% "")
  ok_origin <- !nzchar(origin) || identical(origin, paste0("http://", host))
  ok_host && ok_origin
}

# "claude-opus-5-5" or "claude-sonnet-4-5-20250929" -> "Opus 5.5", "Sonnet 4.5"
model_label <- function(id) {
  if (is.null(id) || !nzchar(id)) return("")
  x <- sub("\\[.*$", "", sub("^claude-", "", id))
  x <- sub("-\\d{8}$", "", x)
  p <- strsplit(x, "-", fixed = TRUE)[[1]]
  if (length(p) < 2 || !grepl("^[a-z]+$", p[1])) return(id)
  paste(paste0(toupper(substr(p[1], 1, 1)), substr(p[1], 2, nchar(p[1]))), paste(p[-1], collapse = "."))
}

# ---- carrying on in a terminal -----------------------------------------------

# The line that carries the conversation on in an ordinary Claude Code
# session, in the project folder
terminal_command <- function(path, session_id = NULL, claude = "claude",
                             windows = .Platform$OS.type == "windows") {
  resume <- if (!is.null(session_id) && nzchar(session_id) && grepl("^[A-Za-z0-9-]+$", session_id))
    paste(" --resume", session_id) else ""
  if (windows) sprintf('cd /d "%s" && "%s"%s', gsub("/", "\\\\", path), gsub("/", "\\\\", claude), resume)
  else sprintf("cd %s && %s%s", shQuote(path), shQuote(claude), resume)
}

# Open a terminal window that runs that line. Returns "" or what went wrong.
open_terminal <- function(path, session_id = NULL, claude = find_claude()) {
  if (!nzchar(claude)) claude <- "claude"
  line <- terminal_command(path, session_id, claude)
  r <- tryCatch({
    if (.Platform$OS.type == "windows") {
      processx::process$new("cmd.exe", c("/c", "start", "\"\"", "cmd.exe", "/k", line),
                            cleanup = FALSE)
    } else if (Sys.info()[["sysname"]] == "Darwin") {
      f <- file.path(th_home(), "open-in-terminal.command")
      writeLines(c("#!/bin/sh", line), f)
      Sys.chmod(f, "755")
      processx::run("open", c("-a", "Terminal", f))
    } else {
      sh <- paste(line, "; exec $SHELL")
      cand <- list(c("x-terminal-emulator", "-e"), c("gnome-terminal", "--"),
                   c("konsole", "-e"), c("xterm", "-e"))
      hit <- Filter(function(x) nzchar(Sys.which(x[1])), cand)
      if (!length(hit)) stop("no terminal program found")
      processx::process$new(hit[[1]][1], c(hit[[1]][-1], "sh", "-c", sh), cleanup = FALSE)
    }
    ""
  }, error = function(e) conditionMessage(e))
  r
}

# Put a file back as it was before a turn, from the text treehouse kept
# then. What is there now is kept first in the chat folder (restored/), so
# a restore can itself be undone.
restore_file <- function(path, dir, turn, file) {
  stopifnot(grepl("^\\d{4}$", turn), !grepl("(^|/)\\.\\.(/|$)", file),
            !grepl("^(/|[A-Za-z]:)", file))
  tf <- turn_files(dir, turn)
  old <- if (file.exists(tf$restore)) readRDS(tf$restore)[[file]]
         else if (file.exists(tf$before)) readRDS(tf$before)$files[[file]]$text
  if (is.null(old)) stop("treehouse \u6c92\u6709\u7559\u9019\u500b\u6a94\u7684\u6587\u5b57\u3002", call. = FALSE)
  target <- file.path(path, file)
  if (file.exists(target)) {
    keep <- file.path(dir, "restored", format(Sys.time(), "%Y%m%d-%H%M%S"), file)
    dir.create(dirname(keep), recursive = TRUE, showWarnings = FALSE)
    file.copy(target, keep, copy.date = TRUE)
  }
  dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
  write_atomic(old, target)
  invisible(target)
}

# Past this many tokens of context a conversation is started afresh, or past
# 60% of the model's window when that is smaller.
long_chat_tokens <- 150000
long_chat <- function(st) {
  win <- as.numeric(st$window %||% 200000)
  !is.null(st$session_id) && isTRUE((st$context %||% 0) > min(0.6 * win, long_chat_tokens))
}

# What a new conversation is told about the one before: the last turn's
# request, result and open question. Hidden from the author like the
# per-turn reminder.
handoff_note <- function(dir, long = FALSE) {
  t <- chat_turns(dir)
  if (!length(t)) return(character())
  m <- tryCatch(read_json_file(turn_files(dir, t[length(t)])$meta), error = function(e) list())
  s <- m$summary %||% list()
  one <- function(x) { x <- paste(unlist(x), collapse = " "); if (nzchar(x)) substr(x, 1, 600) else NULL }
  c(paste0("(treehouse: ", if (long) "the last conversation grew too long, so this is a new one"
           else "this is a new conversation for the next phase",
           ". Read status.yaml, plan.md and the last 30 lines of log.md first.",
           " The last turn before it:"),
    if (!is.null(one(m$prompt))) paste0("- asked: ", one(m$prompt)),
    if (!is.null(one(s$result))) paste0("- result: ", one(s$result)),
    if (!is.null(one(s$status))) paste0("- status: ", one(s$status)),
    if (!is.null(one(s$ask))) paste0("- open question: ", one(s$ask)),
    ")", "")
}
