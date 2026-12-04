# Install treehouse with one line: open R and paste
#
#   source("https://raw.githubusercontent.com/jiewenTsai/treehouse/main/install.R")
#
# Two channels:
# - "release" (default): the latest GitHub release. A new version reaches
#   users only when a release is tagged.
# - "main": the main branch, every push. Choose it with
#     Sys.setenv(TREEHOUSE_CHANNEL = "main")
#   before source(). The choice is kept in ~/.treehouse/channel, so later
#   updates (the desktop update shortcut) use the same channel
#   until TREEHOUSE_CHANNEL says otherwise.
#
# Steps:
# 1. creates the personal package library (a freshly installed R has none);
# 2. downloads treehouse from GitHub, installs the packages it needs
#    (kitDesign from r-universe; the rest from CRAN, pre-built from Posit
#    Package Manager on Windows and Ubuntu), then treehouse itself; skipped
#    when the installed treehouse is as new;
# 3. puts two shortcuts on the desktop: one starts treehouse, one updates it;
# 4. installs the mentor skills into ~/.claude/skills when none are found,
#    and updates them when this installer put them there;
# 5. checks this computer: R, treehouse, Claude Code, Quarto, mentor skills.
#
# windows/install.ps1 (Windows) and unix/install.sh (macOS, Ubuntu) also
# install R first, then run this file.
#
# Environment variables (tests):
#   TREEHOUSE_CHANNEL     release or main
#   TREEHOUSE_TARBALL     a local .tar.gz (or URL) to install instead of GitHub
#   TREEHOUSE_FORCE=1     install even when the installed version is as new
#   TREEHOUSE_SHORTCUTS   the folder for the shortcuts ("none": no shortcuts)
#   TREEHOUSE_MENTOR=none do not install or update the mentor skills
#   TREEHOUSE_REPO, TREEHOUSE_CRAN   package repositories
local({
  gh <- "jiewenTsai/treehouse"
  say <- function(...) message(paste0(...))
  kit <- Sys.getenv("TREEHOUSE_REPO", "https://jiewentsai.r-universe.dev")
  cran <- Sys.getenv("TREEHOUSE_CRAN", "https://cloud.r-project.org")
  if (.Platform$OS.type == "windows" && cran == "https://cloud.r-project.org")
    cran <- "https://packagemanager.posit.co/cran/latest"
  if (Sys.info()[["sysname"]] == "Linux" && file.exists("/etc/os-release") &&
      cran == "https://cloud.r-project.org") {
    rel <- readLines("/etc/os-release", warn = FALSE)
    id <- gsub("\"", "", sub("^ID=", "", grep("^ID=", rel, value = TRUE)[1]))
    code <- sub("^VERSION_CODENAME=", "", grep("^VERSION_CODENAME=", rel, value = TRUE)[1])
    if (id %in% c("ubuntu", "debian") && !is.na(code) && nzchar(code))
      cran <- paste0("https://packagemanager.posit.co/cran/__linux__/", code, "/latest")
  }
  repos <- c(kitverse = kit, CRAN = cran)
  options(repos = repos,
    # Posit Package Manager picks the binary for this R from the user agent
    HTTPUserAgent = sprintf("R/%s R (%s)", getRversion(),
      paste(getRversion(), R.version[["platform"]], R.version[["arch"]], R.version[["os"]])))

  lib <- path.expand(strsplit(Sys.getenv("R_LIBS_USER"), .Platform$path.sep, fixed = TRUE)[[1]][1])
  if (!is.na(lib) && nzchar(lib)) {
    dir.create(lib, recursive = TRUE, showWarnings = FALSE)
    .libPaths(c(lib, .libPaths()))
  }
  lib <- .libPaths()[1]

  # Download a file, trying again on Windows without the certificate
  # revocation check that some networks block
  fetch <- function(u, dest) {
    if (!grepl("^https?://", u)) return(file.copy(u, dest, overwrite = TRUE))
    tries <- list(list(), list(revoke = TRUE))
    if (.Platform$OS.type == "windows") tries <- c(tries, list(list(method = "wininet")))
    for (t in tries) {
      if (isTRUE(t$revoke)) Sys.setenv(R_LIBCURL_SSL_REVOKE_BEST_EFFORT = "TRUE")
      ok <- tryCatch({
        suppressWarnings(utils::download.file(u, dest, mode = "wb", quiet = TRUE,
          method = if (is.null(t$method)) "libcurl" else t$method))
        file.exists(dest) && file.size(dest) > 0
      }, error = function(e) FALSE)
      if (ok) return(TRUE)
    }
    FALSE
  }

  # 1. Which channel
  # the user's folder: on Windows R's "~" is Documents, Claude Code and
  # treehouse use USERPROFILE (a copy older versions left in Documents is
  # used while it is the only one)
  home <- file.path(path.expand("~"), ".treehouse")
  up <- Sys.getenv("USERPROFILE")
  if (.Platform$OS.type == "windows" && nzchar(up) &&
      (dir.exists(file.path(up, ".treehouse")) || !dir.exists(home)))
    home <- file.path(up, ".treehouse")
  keep <- file.path(home, "channel")
  channel <- tolower(Sys.getenv("TREEHOUSE_CHANNEL", ""))
  if (!nzchar(channel) && file.exists(keep)) channel <- tolower(trimws(readLines(keep, warn = FALSE)[1]))
  if (!channel %in% c("release", "main")) channel <- "release"
  dir.create(home, recursive = TRUE, showWarnings = FALSE)
  if (nzchar(Sys.getenv("TREEHOUSE_CHANNEL")) || !file.exists(keep)) writeLines(channel, keep)
  asked <- channel

  tarball <- Sys.getenv("TREEHOUSE_TARBALL", "")
  label <- tarball
  sha <- NA_character_
  json_field <- function(f, key) {
    j <- paste(readLines(f, warn = FALSE), collapse = "")
    m <- regmatches(j, regexpr(sprintf("\"%s\" *: *\"[^\"]+\"", key), j))
    if (length(m)) sub(".*\"([^\"]+)\"$", "\\1", m) else NA_character_
  }
  if (!nzchar(tarball) && channel == "release") {
    api <- tempfile(fileext = ".json")
    tag <- if (fetch(sprintf("https://api.github.com/repos/%s/releases/latest", gh), api))
      json_field(api, "tag_name") else NA_character_
    # the API allows 60 calls an hour per address (a classroom can use them
    # up); the release page redirects to the tag without it
    if (is.na(tag)) tag <- tryCatch({
      h <- curlGetHeaders(sprintf("https://github.com/%s/releases/latest", gh), redirect = FALSE)
      loc <- grep("^location:", h, ignore.case = TRUE, value = TRUE)[1]
      if (!is.na(loc) && grepl("/releases/tag/", loc)) trimws(sub("^.*/releases/tag/", "", loc)) else NA_character_
    }, error = function(e) NA_character_)
    if (is.na(tag))
      stop("\u627e\u4e0d\u5230 GitHub \u4e0a\u7684 release\u3002\u6aa2\u67e5\u7db2\u8def\u5f8c\u518d\u8cbc\u4e00\u6b21\uff1b",
           "\u8981\u88dd main \u5206\u652f\u5c31\u5148\u8a2d TREEHOUSE_CHANNEL=main\u3002", call. = FALSE)
    tarball <- sprintf("https://github.com/%s/archive/refs/tags/%s.tar.gz", gh, tag)
    label <- paste("release", tag)
  }
  if (!nzchar(tarball)) {
    # the commit on main: a push that keeps the version number still counts
    api <- tempfile(fileext = ".json")
    if (fetch(sprintf("https://api.github.com/repos/%s/commits/main", gh), api))
      sha <- json_field(api, "sha")
    tarball <- if (is.na(sha)) sprintf("https://github.com/%s/archive/refs/heads/main.tar.gz", gh) else
      sprintf("https://github.com/%s/archive/%s.tar.gz", gh, sha)
    label <- if (is.na(sha)) "main" else paste("main", substr(sha, 1, 7))
  }
  sha_file <- file.path(home, "installed-commit")
  sha_had <- if (file.exists(sha_file)) readLines(sha_file, warn = FALSE)[1] else NA_character_

  # 2. treehouse and the packages it needs
  say("== 1/4 \u5b89\u88dd treehouse\uff08", label, "\uff1b\u7b2c\u4e00\u6b21\u7d04 2-5 \u5206\u9418\uff0c\u8acb\u4e0d\u8981\u95dc\u6389 R\uff09")
  say("   \u4e0b\u8f09 treehouse\u2026")
  src <- file.path(tempdir(), "treehouse-src.tar.gz")
  if (!fetch(tarball, src))
    stop("\u4e0b\u8f09\u4e0d\u5230 treehouse\uff08", tarball, "\uff09\u3002\u6aa2\u67e5\u7db2\u8def\u5f8c\u518d\u8cbc\u4e00\u6b21\u3002", call. = FALSE)
  files <- utils::untar(src, list = TRUE)
  desc_in <- files[grepl("^[^/]+/DESCRIPTION$", files)][1]
  if (is.na(desc_in)) stop("\u4e0b\u8f09\u7684\u6a94\u6848\u88e1\u6c92\u6709 DESCRIPTION\uff1a", tarball, call. = FALSE)
  exdir <- file.path(tempdir(), "treehouse-src")
  unlink(exdir, recursive = TRUE)
  utils::untar(src, exdir = exdir)
  pkgdir <- file.path(exdir, dirname(desc_in))
  d <- read.dcf(file.path(pkgdir, "DESCRIPTION"), fields = c("Version", "Imports"))
  want <- d[1, "Version"]
  have <- tryCatch(as.character(utils::packageVersion("treehouse", lib.loc = .libPaths())),
                   error = function(e) NA_character_)

  # The packages in Imports that are missing or older than required
  items <- trimws(strsplit(gsub("\n", " ", d[1, "Imports"]), ",")[[1]])
  items <- items[nzchar(items)]
  pkgs <- sub("^([A-Za-z0-9.]+).*$", "\\1", items)
  mins <- ifelse(grepl(">=", items), sub("^.*>= *([0-9.-]+).*$", "\\1", items), NA)
  base <- rownames(utils::installed.packages(priority = "base"))
  outdated <- function(i) {
    v <- tryCatch(as.character(utils::packageVersion(pkgs[i])), error = function(e) NA_character_)
    is.na(v) || (!is.na(mins[i]) && package_version(v) < package_version(mins[i]))
  }
  todo <- pkgs[vapply(seq_along(pkgs), function(i) !pkgs[i] %in% base && outdated(i), logical(1))]
  # install.packages() only warns when a package fails; keep what it said,
  # so a failed install is not taken for a finished one
  install_quiet <- function(...) {
    said <- character()
    withCallingHandlers(install.packages(...), warning = function(w) {
      said <<- c(said, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
    said
  }
  why <- function(said) if (length(said))
    paste0("\nR \u7d66\u7684\u539f\u56e0\uff1a\n  ", paste(unique(said), collapse = "\n  ")) else ""
  if (length(todo)) {
    say("   \u5b89\u88dd\u9700\u8981\u7684\u5957\u4ef6\uff1a", paste(todo, collapse = ", "))
    said <- install_quiet(todo, lib = lib, repos = repos)
    left <- todo[vapply(match(todo, pkgs), outdated, logical(1))]
    if (length(left))
      stop("\u9019\u4e9b\u5957\u4ef6\u6c92\u6709\u88dd\u597d\uff1a", paste(left, collapse = ", "),
           "\u3002\u6aa2\u67e5\u7db2\u8def\u5f8c\u518d\u8cbc\u4e00\u6b21\u5b89\u88dd\u6307\u4ee4\u3002", why(said), call. = FALSE)
  }

  same <- !is.na(have) && package_version(have) >= package_version(want) &&
    (is.na(sha) || identical(sha, sha_had))
  # main with no commit known: install anyway, it is quick
  if (asked == "main" && is.na(sha) && !nzchar(Sys.getenv("TREEHOUSE_TARBALL"))) same <- FALSE
  if (same && !nzchar(Sys.getenv("TREEHOUSE_FORCE"))) {
    say("   treehouse ", have, " \u5df2\u7d93\u88dd\u597d\u4e86\uff08", label, " \u662f ", want, "\uff09")
  } else {
    if ("package:treehouse" %in% search() || "treehouse" %in% loadedNamespaces())
      say("   \u9019\u500b R \u5df2\u7d93\u8f09\u5165 treehouse\uff1a\u88dd\u597d\u5f8c\u8acb\u91cd\u958b R")
    # a lock left by an install that was cut short stops every later one
    unlink(file.path(lib, "00LOCK-treehouse"), recursive = TRUE)
    built <- function() file.mtime(file.path(lib, "treehouse", "DESCRIPTION"))
    before <- built()
    said <- install_quiet(pkgdir, lib = lib, repos = NULL, type = "source")
    now <- tryCatch(as.character(utils::packageVersion("treehouse", lib.loc = lib)),
                    error = function(e) NA_character_)
    # the version alone cannot tell: a push to main keeps the number, so a
    # failed install would leave the old copy looking right. R puts the old
    # copy back when an install fails, so a copy that was not rewritten is
    # a failed install (R's own warning is translated, so it is not matched)
    failed <- is.na(built()) || (!is.na(before) && built() <= before)
    if (failed || is.na(now) || package_version(now) < package_version(want))
      stop("treehouse \u6c92\u6709\u88dd\u597d\u3002\u5982\u679c treehouse \u9084\u958b\u8457\uff0c\u5148\u95dc\u6389\u5b83\u7684\u8996\u7a97\uff0c\u518d\u8cbc\u4e00\u6b21\u5b89\u88dd\u6307\u4ee4\u3002",
           why(said), call. = FALSE)
    say("   \u2714 treehouse ", now)
    if (is.na(sha)) unlink(sha_file) else writeLines(sha, sha_file)
  }

  # Shortcuts, mentor skills, the check; in a new R, so the new version is used
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  where <- Sys.getenv("TREEHOUSE_SHORTCUTS", "")
  run <- function(expr) system2(rscript, c("-e", shQuote(expr)))
  if (!identical(where, "none")) {
    say("== 2/4 \u684c\u9762\u6377\u5f91")
    run(if (nzchar(where)) sprintf("treehouse::treehouse_shortcuts(%s)", deparse(where)) else
      "treehouse::treehouse_shortcuts()")
  }
  if (!identical(Sys.getenv("TREEHOUSE_MENTOR"), "none")) {
    say("== 3/4 mentor skills")
    # installed when missing; updated when treehouse installed them before
    run(paste("f <- treehouse:::mentor_found();",
      "if (!nzchar(f[['kind']]) || file.exists(treehouse:::th_mentor_mark()))",
      "treehouse::treehouse_install_mentor() else",
      "message('   ', f[['path']], ' (\\u5df2\\u7d93\\u88dd\\u597d\\u4e86)')"))
  }
  say("== 4/4 \u6aa2\u67e5\u9019\u53f0\u96fb\u8166")
  run("invisible(treehouse::treehouse_check())")
  say("\u66f4\u65b0\u7684\u7248\u672c\uff1a", asked,
      if (asked == "release") "\uff08\u767c\u5e03\u7684\u7248\u672c\uff09" else "\uff08main \u5206\u652f\uff0c\u6bcf\u6b21\u63a8\u9001\u90fd\u6703\u66f4\u65b0\uff09")
})
