# Installing and starting treehouse without RStudio: desktop shortcuts and a
# check of this computer. install.R (repository root) calls both at the end;
# the one-line installers in unix/ and windows/ install R first, then run it.
# The shortcut code follows the kitverse installer of the same author.

th_install_base <- "https://raw.githubusercontent.com/jiewenTsai/treehouse/main"

th_say <- function(...) message(paste0(...))

# Rscript of this R
th_rscript <- function() {
  exe <- if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"
  norm_path(file.path(R.home("bin"), exe))
}

#' Make desktop shortcuts for treehouse
#'
#' Two shortcuts: one starts treehouse with this R and opens it in the
#' browser (a terminal window stays open while it runs; closing it stops
#' treehouse), the other updates treehouse from GitHub (the latest release, or
#' the main branch: see [treehouse_channel()]).
#' Windows makes `.lnk` files, macOS `.command` files that open in Terminal,
#' Ubuntu `.desktop` launchers on the desktop and in the application menu.
#' Run it again after installing a new R, so the shortcuts use it.
#' @param dir The folder for the shortcuts; `NULL` is the desktop.
#' @return The paths made, invisibly.
#' @export
treehouse_shortcuts <- function(dir = NULL) {
  apps <- th_shortcut_apps()
  rs <- th_rscript()
  sys <- Sys.info()[["sysname"]]
  made <- if (.Platform$OS.type == "windows") th_shortcuts_windows(apps, rs, dir) else
    switch(sys, Darwin = th_shortcuts_mac(apps, rs, dir),
           Linux = th_shortcuts_linux(apps, rs, dir), NULL)
  if (is.null(made)) {
    th_say("\u9019\u500b\u7cfb\u7d71\u4e0d\u5efa\u684c\u9762\u6377\u5f91\u3002\u5728 R \u88e1\u57f7\u884c treehouse::run_app() \u958b\u555f\u3002")
    return(invisible(character()))
  }
  for (f in made) th_say("\u2714 ", f)
  invisible(made)
}

th_shortcut_apps <- function(windows = .Platform$OS.type == "windows") {
  window <- if (windows) "\u9ed1\u8272\u8996\u7a97" else "\u7d42\u7aef\u6a5f\u8996\u7a97"
  list(
    list(id = "treehouse", name = "treehouse",
         expr = "treehouse::run_app(launch.browser = TRUE)",
         tip = paste0("\u96d9\u64ca\u958b\u555f treehouse\uff1b\u95dc\u6389", window, "\u5c31\u6703\u95dc\u9589")),
    # the update reruns the one-line installer, not this R: after R is
    # upgraded it finds the new R (or installs one), installs treehouse
    # there and points both shortcuts at it
    list(id = "treehouse-update", name = "treehouse \u66f4\u65b0",
         sh = paste0("(curl -fsSL ", th_install_base, "/unix/install.sh || wget -qO- ",
                     th_install_base, "/unix/install.sh) | bash; ",
                     "echo; read -r -p '\u6309 Enter \u95dc\u9589\u9019\u500b\u8996\u7a97\u3002' _"),
         ps = paste0("[Net.ServicePointManager]::SecurityProtocol = [Net.SecurityProtocolType]::Tls12; ",
                     "irm ", th_install_base, "/windows/install.ps1 | iex; ",
                     "Read-Host '\u6309 Enter \u95dc\u9589\u9019\u500b\u8996\u7a97'"),
         tip = paste0("\u96d9\u64ca\u628a treehouse \u66f4\u65b0\u5230\u6700\u65b0\u7248\uff08\u8acb\u5148\u95dc\u6389 treehouse \u7684", window, "\uff09")))
}

# What the update shortcut of treehouse 0.16.0 and 0.16.1 runs (kept so
# those shortcuts still work; the next update replaces them): the installer
# in a new R, then wait for Enter so the result can be read.
th_shortcut_update <- function() {
  th_say("== treehouse \u66f4\u65b0\uff08\u8acb\u5148\u95dc\u6389 treehouse \u7684\u8996\u7a97\uff09")
  url <- paste0(th_install_base, "/install.R")
  status <- system2(th_rscript(), c("-e", shQuote(sprintf("source('%s')", url))))
  th_say("")
  th_say(if (identical(status, 0L)) "\u66f4\u65b0\u5b8c\u6210\u3002" else "\u66f4\u65b0\u6c92\u6709\u5b8c\u6210\uff1a\u770b\u4e0a\u9762\u7684\u7d05\u5b57\u3002")
  th_say("\u6309 Enter \u95dc\u9589\u9019\u500b\u8996\u7a97\u3002")
  invisible(readLines(file("stdin"), n = 1))
}

th_sh_quote <- function(x) paste0("'", gsub("'", "'\\''", x, fixed = TRUE), "'")

th_shortcuts_mac <- function(apps, rscript, dir = NULL) {
  if (is.null(dir)) dir <- file.path(path.expand("~"), "Desktop")
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  vapply(apps, function(a) {
    run <- if (!is.null(a$sh)) a$sh else paste(th_sh_quote(rscript), "-e", th_sh_quote(a$expr))
    lines <- enc2utf8(c("#!/bin/bash", paste0("# ", a$tip), "cd \"$HOME\"", run))
    # An R in the C locale cannot open a file with a Chinese name: use the id
    path <- file.path(dir, paste0(a$name, ".command"))
    ok <- tryCatch({ writeLines(lines, path, useBytes = TRUE); TRUE }, error = function(e) FALSE)
    if (!ok) {
      path <- file.path(dir, paste0(a$id, ".command"))
      writeLines(lines, path, useBytes = TRUE)
    }
    Sys.chmod(path, "755")
    path
  }, character(1))
}

th_linux_desktop <- function() {
  d <- if (nzchar(Sys.which("xdg-user-dir"))) tryCatch(suppressWarnings(
    system2("xdg-user-dir", "DESKTOP", stdout = TRUE, stderr = FALSE)),
    error = function(e) character()) else character()
  if (length(d) == 1 && nzchar(d) && d != path.expand("~")) d else
    file.path(path.expand("~"), "Desktop")
}

th_shortcut_desktop <- function(a, rscript) {
  dq <- function(x) paste0("\"", gsub("([\"`$\\\\])", "\\\\\\1", x), "\"")
  c("[Desktop Entry]", "Type=Application", "Version=1.0",
    paste0("Name=", a$name), paste0("Comment=", a$tip),
    paste0("Exec=", if (!is.null(a$sh)) paste("bash -c", dq(a$sh)) else paste(dq(rscript), "-e", dq(a$expr))),
    "Terminal=true", "Icon=utilities-terminal", "Categories=Education;")
}

th_shortcuts_linux <- function(apps, rscript, dir = NULL) {
  if (is.null(dir)) dir <- th_linux_desktop()
  menu <- file.path(Sys.getenv("XDG_DATA_HOME", file.path(path.expand("~"), ".local", "share")),
                    "applications")
  made <- character()
  for (d in unique(c(dir, menu))) {
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
    for (a in apps) {
      path <- file.path(d, paste0(a$id, ".desktop"))
      writeLines(enc2utf8(th_shortcut_desktop(a, rscript)), path, useBytes = TRUE)
      Sys.chmod(path, "755")
      if (d == dir) {
        if (nzchar(Sys.which("gio")))
          suppressWarnings(system2("gio", c("set", shQuote(path), "metadata::trusted", "true"),
                                   stdout = FALSE, stderr = FALSE))
        made <- c(made, path)
      }
    }
  }
  made
}

# The PowerShell script that makes the .lnk files and prints each path
th_shortcut_ps <- function(apps, rscript, dir = NULL) {
  q <- function(x) paste0("'", gsub("'", "''", x, fixed = TRUE), "'")
  win <- function(x) gsub("/", "\\", x, fixed = TRUE)
  rscript <- win(normalizePath(rscript, winslash = "/", mustWork = FALSE))
  icon <- file.path(dirname(rscript), "Rgui.exe")
  folder <- if (is.null(dir)) "[Environment]::GetFolderPath('Desktop')" else q(win(dir))
  # WScript.Shell saves only names the system code page can write, so save
  # under an ASCII name and let PowerShell rename the file
  one <- function(a) c(
    "$tmp = Join-Path $dir 'treehouse-shortcut.lnk'",
    "$l = $sh.CreateShortcut($tmp)",
    if (!is.null(a$ps)) c(
      "$l.TargetPath = (Join-Path $env:SystemRoot 'System32\\WindowsPowerShell\\v1.0\\powershell.exe')",
      sprintf("$l.Arguments = %s", q(sprintf('-NoProfile -ExecutionPolicy Bypass -Command "%s"', a$ps))))
    else c(
      sprintf("$l.TargetPath = %s", q(rscript)),
      sprintf("$l.Arguments = %s", q(sprintf('-e "%s"', a$expr)))),
    "$l.WorkingDirectory = $env:USERPROFILE",
    sprintf("if (Test-Path %s) { $l.IconLocation = %s }", q(win(icon)), q(paste0(win(icon), ",0"))),
    sprintf("$l.Description = %s", q(a$tip)),
    "$l.Save()",
    sprintf("$final = Join-Path $dir %s", q(paste0(a$name, ".lnk"))),
    "Move-Item -LiteralPath $tmp -Destination $final -Force",
    "$final")
  c("$ErrorActionPreference = 'Stop'",
    "[Console]::OutputEncoding = [Text.Encoding]::UTF8",
    sprintf("$dir = %s", folder),
    "if (-not (Test-Path $dir)) { New-Item -ItemType Directory -Path $dir | Out-Null }",
    "$sh = New-Object -ComObject WScript.Shell",
    unlist(lapply(apps, one)))
}

th_shortcuts_windows <- function(apps, rscript, dir = NULL) {
  script <- tempfile(fileext = ".ps1"); on.exit(unlink(script), add = TRUE)
  con <- file(script, "wb")
  writeBin(as.raw(c(0xef, 0xbb, 0xbf)), con)
  writeBin(charToRaw(enc2utf8(paste0(paste(th_shortcut_ps(apps, rscript, dir), collapse = "\r\n"), "\r\n"))), con)
  close(con)
  out <- tryCatch(suppressWarnings(system2("powershell.exe",
    c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File", shQuote(script)),
    stdout = TRUE, stderr = TRUE)), error = function(e) conditionMessage(e))
  made <- out[file.exists(out)]
  if (!length(made)) th_say("\u2716 \u5efa\u4e0d\u51fa\u684c\u9762\u6377\u5f91\uff1a", paste(out, collapse = " "))
  made
}

# Which version the installer and the update shortcut install: "release"
# (the latest GitHub release) or "main" (every push). Kept in
# ~/.treehouse/channel, which install.R reads and writes.
th_channel_path <- function() file.path(th_home(), "channel")

#' Choose which treehouse the update installs
#'
#' `"release"` installs the latest GitHub release: a new version comes only
#' when one is published. `"main"` installs the main branch, every change as
#' soon as it is pushed. The update shortcut and the installer use this
#' choice.
#' @param channel `"release"` or `"main"`; `NULL` only reads it.
#' @return The channel, invisibly when set.
#' @export
treehouse_channel <- function(channel = NULL) {
  f <- th_channel_path()
  if (is.null(channel)) {
    x <- if (file.exists(f)) tolower(trimws(readLines(f, warn = FALSE)[1])) else ""
    return(if (identical(x, "main")) "main" else "release")
  }
  channel <- match.arg(channel, c("release", "main"))
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  writeLines(channel, f)
  invisible(channel)
}

#' Check what treehouse needs on this computer
#'
#' One line per item: R, treehouse, Claude Code (for the chat), Quarto (for
#' Word files) and the mentor skills, each with what to do when missing.
#' Only R and treehouse are needed to open the app; the rest are needed for
#' the chat and the Word files.
#' @return A data frame (item, ok, note), invisibly.
#' @export
treehouse_check <- function() {
  win <- .Platform$OS.type == "windows"
  claude <- tryCatch(find_claude(), error = function(e) "")
  quarto <- tryCatch(quarto_bin(), error = function(e) "")
  cfg <- tryCatch(chat_config(), error = function(e) chat_defaults)
  found <- mentor_found(cfg)
  mentor <- nzchar(found[["kind"]])
  rows <- list(
    list("R", TRUE, as.character(getRversion())),
    list("treehouse", TRUE, paste0(utils::packageVersion("treehouse"), "\uff08\u66f4\u65b0\uff1a",
      if (treehouse_channel() == "main") "main \u5206\u652f" else "\u767c\u5e03\u7684\u7248\u672c", "\uff09")),
    list("Claude Code\uff08\u5c0d\u8a71\uff09", nzchar(claude), if (nzchar(claude)) claude else paste0(
      "\u6c92\u627e\u5230\u3002\u5b89\u88dd\uff1a", if (win) "\u5728 PowerShell \u8cbc irm https://claude.ai/install.ps1 | iex" else
        "\u5728\u7d42\u7aef\u6a5f\u8cbc curl -fsSL https://claude.ai/install.sh | bash",
      "\uff0c\u518d\u57f7\u884c\u4e00\u6b21 claude \u767b\u5165")),
    list("Quarto\uff08\u7d44\u88dd Word\uff09", nzchar(quarto), if (nzchar(quarto)) quarto else
      "\u6c92\u627e\u5230\u3002\u5230 https://quarto.org/docs/get-started/ \u4e0b\u8f09\u5b89\u88dd"),
    list("mentor skills", mentor, if (mentor) paste0(found[["path"]],
      if (found[["kind"]] == "plugin") "\uff08\u5916\u639b\uff09") else
      "\u6c92\u627e\u5230\u3002\u5728 R \u88e1\u57f7\u884c treehouse::treehouse_install_mentor() \u5b89\u88dd"))
  out <- data.frame(item = vapply(rows, `[[`, "", 1), ok = vapply(rows, `[[`, TRUE, 2),
                    note = vapply(rows, `[[`, "", 3), stringsAsFactors = FALSE)
  th_say("== \u6aa2\u67e5\u9019\u53f0\u96fb\u8166")
  for (i in seq_len(nrow(out)))
    th_say(if (out$ok[i]) "\u2714 " else "\u2716 ", out$item[i], "\uff1a", out$note[i])
  th_say("\u53ea\u8981 R \u548c treehouse \u6253\u52fe\u5c31\u80fd\u958b\u555f\uff1b\u5c0d\u8a71\u8981 Claude Code \u548c mentor\uff0c\u7d44\u88dd Word \u8981 Quarto\u3002")
  invisible(out)
}
