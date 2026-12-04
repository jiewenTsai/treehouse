# Keep treehouse running in the background, on macOS (a LaunchAgent),
# Linux (a systemd user unit) or Windows (a Task Scheduler task at logon).
# Every platform runs the same small R script, ~/.treehouse/runner.R, which
# rotates the log and starts the app; the system restarts it if it stops.

service_label <- "com.treehouse.app"

service_os <- function() {
  if (.Platform$OS.type == "windows") return("windows")
  if (Sys.info()[["sysname"]] == "Darwin") return("macos")
  "linux"
}

# treehouse's own folder; the option is for tests. It sits in the user's
# folder (home_dir(): on Windows that is USERPROFILE, where Claude Code keeps
# .claude, not the Documents folder R calls "~"). A Windows copy that older
# versions made in Documents is still used while it is the only one, so no
# project list goes missing.
th_home <- function() getOption("treehouse.home", th_home_default())
th_home_default <- function() {
  new <- file.path(home_dir(), ".treehouse")
  old <- file.path(path.expand("~"), ".treehouse")
  if (!dir.exists(new) && dir.exists(old)) old else new
}

service_files <- function(os = service_os()) {
  home <- path.expand("~")
  switch(os,
    macos = file.path(home, "Library", "LaunchAgents", paste0(service_label, ".plist")),
    linux = file.path(home, ".config", "systemd", "user", "treehouse.service"),
    windows = file.path(th_home(), "treehouse-start.vbs"))
}

# Rscript of this R (for the service and the desktop shortcuts)
rscript_path <- function() {
  exe <- if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"
  norm_path(file.path(R.home("bin"), exe))
}

# The script every platform runs. On Windows it also restarts the app
# itself, since a logon task does not.
runner_script <- function(port, loop = FALSE) {
  paste0(
'# written by treehouse::install_service(); safe to delete with uninstall_service()
logs <- file.path(', deparse(th_home()), ', "logs")
dir.create(logs, recursive = TRUE, showWarnings = FALSE)
f <- file.path(logs, "treehouse.log")
# keep the log small: one old copy, at most 5 MB each
if (file.exists(f) && file.size(f) > 5e6) file.rename(f, paste0(f, ".1"))
con <- file(f, open = "a")
sink(con); sink(con, type = "message")
run <- function() {
  cat(format(Sys.time()), "starting treehouse on port ', port, '\\n")
  treehouse::run_app(port = ', port, 'L, launch.browser = FALSE)
}
',
  if (loop) 'repeat {
  tryCatch(run(), error = function(e) cat(format(Sys.time()), "stopped:", conditionMessage(e), "\\n"))
  Sys.sleep(30)
}
' else 'run()
')
}

#' The service definition for this platform
#'
#' The LaunchAgent plist (macOS), the systemd user unit (Linux) or the
#' Windows starter script, as text. Nothing is written.
#' @param port The port; bookmark `http://127.0.0.1:<port>`.
#' @param os "macos", "linux" or "windows"; defaults to this computer.
#' @return The text of the file [install_service()] would write.
#' @export
service_plist <- function(port = 8790L, os = service_os()) {
  port <- as.integer(port)
  runner <- norm_path(file.path(th_home(), "runner.R"))
  rscript <- rscript_path()
  logs <- norm_path(file.path(th_home(), "logs"))
  # the PATH a background job gets is short; claude (for the chat in a later
  # version) is often in ~/.local/bin
  path_env <- paste(unique(c(file.path(path.expand("~"), ".local", "bin"),
                             "/opt/homebrew/bin", "/usr/local/bin", "/usr/bin", "/bin")),
                    collapse = ":")
  esc <- function(x) gsub("<", "&lt;", gsub("&", "&amp;", x, fixed = TRUE), fixed = TRUE)
  switch(os,
    macos = paste0(
'<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>Label</key><string>', service_label, '</string>
  <key>ProgramArguments</key>
  <array>
    <string>', esc(rscript), '</string>
    <string>', esc(runner), '</string>
  </array>
  <key>EnvironmentVariables</key>
  <dict>
    <key>LANG</key><string>en_US.UTF-8</string>
    <key>PATH</key><string>', esc(path_env), '</string>
  </dict>
  <key>RunAtLoad</key><true/>
  <key>KeepAlive</key><dict><key>SuccessfulExit</key><false/></dict>
  <key>ThrottleInterval</key><integer>30</integer>
  <key>ProcessType</key><string>Background</string>
  <key>StandardErrorPath</key><string>', esc(file.path(logs, "launchd.err.log")), '</string>
</dict>
</plist>
'),
    linux = paste0(
'[Unit]
Description=treehouse (research project dashboard) on port ', port, '

[Service]
ExecStart="', rscript, '" "', runner, '"
Environment=LANG=C.UTF-8
Environment=PATH=', path_env, '
Restart=on-failure
RestartSec=30

[Install]
WantedBy=default.target
'),
    windows = paste0(
'\' written by treehouse::install_service(): starts treehouse hidden at logon
CreateObject("WScript.Shell").Run """', gsub("/", "\\\\", rscript), '"" ""',
gsub("/", "\\\\", runner), '""", 0, False
'),
    stop("Unknown os: ", os, call. = FALSE))
}

#' Keep treehouse running in the background
#'
#' Starts treehouse when you log in and restarts it if it stops: a
#' LaunchAgent on macOS, a systemd user unit on Linux, a Task Scheduler task
#' at logon on Windows. Output goes to `~/.treehouse/logs/`. Undo with
#' [uninstall_service()].
#' @inheritParams service_plist
#' @export
install_service <- function(port = 8790L) {
  os <- service_os()
  port <- as.integer(port)
  if (!port_free(port)) stop("Port ", port, " is in use. Choose another port.", call. = FALSE)
  dir.create(file.path(th_home(), "logs"), recursive = TRUE, showWarnings = FALSE)
  writeLines(runner_script(port, loop = os == "windows"), file.path(th_home(), "runner.R"))
  f <- service_files(os)
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(f)) uninstall_service(quiet = TRUE, keep_runner = TRUE)
  writeLines(service_plist(port, os), f)
  switch(os,
    macos = system2("launchctl", c("bootstrap", paste0("gui/", user_id()), shQuote(f))),
    linux = {
      system2("systemctl", c("--user", "daemon-reload"))
      system2("systemctl", c("--user", "enable", "--now", "treehouse.service"))
      message("To keep it running after you log out: loginctl enable-linger")
    },
    windows = {
      system2("schtasks", c("/Create", "/F", "/SC", "ONLOGON", "/TN", "treehouse",
                            "/TR", shQuote(paste("wscript.exe", shQuote(norm_path(f), type = "cmd")), type = "cmd")))
      system2("wscript.exe", shQuote(gsub("/", "\\\\", norm_path(f)), type = "cmd"), wait = FALSE)
    })
  message("treehouse runs at http://127.0.0.1:", port, " and restarts if it stops.")
  invisible(f)
}

#' Stop the background treehouse and remove its service
#' @param quiet Suppress the message.
#' @param keep_runner Keep `~/.treehouse/runner.R` (used when reinstalling).
#' @export
uninstall_service <- function(quiet = FALSE, keep_runner = FALSE) {
  os <- service_os()
  f <- service_files(os)
  quietly <- function(cmd, args) suppressWarnings(
    tryCatch(system2(cmd, args, stdout = FALSE, stderr = FALSE), error = function(e) NULL))
  switch(os,
    macos = quietly("launchctl", c("bootout", paste0("gui/", user_id(), "/", service_label))),
    linux = quietly("systemctl", c("--user", "disable", "--now", "treehouse.service")),
    windows = quietly("schtasks", c("/Delete", "/F", "/TN", "treehouse")))
  if (file.exists(f)) file.remove(f)
  if (!keep_runner) unlink(file.path(th_home(), "runner.R"))
  if (!quiet) message("treehouse no longer runs in the background.")
  invisible(TRUE)
}

#' Is the background treehouse installed and running?
#' @export
service_status <- function() {
  os <- service_os()
  out <- suppressWarnings(tryCatch(switch(os,
    macos = system2("launchctl", c("print", paste0("gui/", user_id(), "/", service_label)),
                    stdout = TRUE, stderr = TRUE),
    linux = system2("systemctl", c("--user", "is-active", "treehouse.service"),
                    stdout = TRUE, stderr = TRUE),
    windows = system2("schtasks", c("/Query", "/TN", "treehouse"), stdout = TRUE, stderr = TRUE)),
    error = function(e) character()))
  running <- switch(os,
    macos = any(grepl("state = running", out)),
    linux = any(trimws(out) == "active"),
    windows = any(grepl("Running", out)))
  list(os = os, installed = file.exists(service_files(os)), running = running)
}

user_id <- function() system2("id", "-u", stdout = TRUE)

# TRUE when nothing listens on the port
port_free <- function(port) {
  s <- tryCatch(serverSocket(as.integer(port)), error = function(e) NULL)
  if (is.null(s)) return(FALSE)
  close(s)
  TRUE
}
