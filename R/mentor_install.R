# Finding and installing the mentor skills.
#
# The chat runs claude with --restricted, which does not read ~/.claude, so
# a mentor installed with /plugin install is not seen there unless its
# folder is passed with --plugin-dir. find_mentor_plugin() finds that folder.

th_mentor_repo <- "jiewenTsai/mentor-skill"
th_mentor_skills <- c("mentor", "mentor-framing", "mentor-testing", "mentor-writing",
                      "mentor-voice", "mentor-coldread")

# Claude Code's folder: in the user's folder (USERPROFILE on Windows)
th_claude_dir <- function() getOption("treehouse.claude_dir", file.path(home_dir(), ".claude"))

# The folder of a mentor installed with /plugin install, or ""
find_mentor_plugin <- function(claude_dir = th_claude_dir()) {
  f <- file.path(claude_dir, "plugins", "installed_plugins.json")
  if (!file.exists(f)) return("")
  x <- tryCatch(jsonlite::fromJSON(f, simplifyVector = FALSE), error = function(e) NULL)
  pl <- x$plugins %||% list()
  for (k in names(pl)[startsWith(names(pl), "mentor@")]) {
    for (inst in pl[[k]]) {
      p <- inst$installPath %||% ""
      if (nzchar(p) && dir.exists(file.path(p, ".claude-plugin")) &&
          file.exists(file.path(p, "skills", "mentor", "SKILL.md"))) return(norm_path(p))
    }
  }
  ""
}

# Where mentor is, the one rule for the chat and the check: the plugin
# folder named in the settings, else the skills folder, else a mentor
# installed with /plugin install. kind is "plugin", "skills" or "".
mentor_found <- function(cfg = chat_config()) {
  mp <- path.expand(cfg$mentor_plugin %||% "")
  if (nzchar(mp) && dir.exists(file.path(mp, ".claude-plugin"))) return(c(kind = "plugin", path = norm_path(mp)))
  skills <- path.expand(cfg$skills_dir %||% "")
  if (nzchar(skills) && file.exists(file.path(skills, "mentor", "SKILL.md")))
    return(c(kind = "skills", path = norm_path(skills)))
  mp <- find_mentor_plugin()
  if (nzchar(mp)) return(c(kind = "plugin", path = mp))
  c(kind = "", path = "")
}

th_mentor_mark <- function() file.path(th_home(), "mentor-installed")

#' Install or update the mentor skills
#'
#' Downloads the mentor skills (mentor, mentor-framing, mentor-testing,
#' mentor-writing, mentor-voice, mentor-coldread) from the main branch on
#' GitHub into the personal skills folder of Claude Code
#' (`~/.claude/skills`), where both Claude Code and the treehouse chat find
#' them. A skill folder already there is moved to `~/.treehouse/backup/`
#' first. Skills with other names (a private profile, for example) are not
#' touched.
#' @param dir The skills folder.
#' @param source A `.tar.gz` of the repository (a path or URL); `NULL` is
#'   the main branch on GitHub.
#' @return The folders installed, invisibly.
#' @export
treehouse_install_mentor <- function(dir = file.path(th_claude_dir(), "skills"), source = NULL) {
  if (is.null(source)) source <- sprintf("https://github.com/%s/archive/refs/heads/main.tar.gz", th_mentor_repo)
  tb <- tempfile(fileext = ".tar.gz")
  ok <- if (grepl("^https?://", source)) tryCatch({
    suppressWarnings(utils::download.file(source, tb, mode = "wb", quiet = TRUE)); file.size(tb) > 0
  }, error = function(e) FALSE) else file.copy(source, tb)
  if (!isTRUE(ok)) stop("\u4e0b\u8f09\u4e0d\u5230 mentor skills\uff08", source, "\uff09\u3002\u6aa2\u67e5\u7db2\u8def\u5f8c\u518d\u8a66\u4e00\u6b21\u3002", call. = FALSE)
  ex <- tempfile("mentor-src")
  utils::untar(tb, exdir = ex)
  top <- list.dirs(ex, recursive = FALSE)[1]
  src <- file.path(top, "skills", th_mentor_skills)
  src <- src[file.exists(file.path(src, "SKILL.md"))]
  if (!length(src)) stop("\u4e0b\u8f09\u7684\u6a94\u6848\u88e1\u6c92\u6709 mentor skills\uff1a", source, call. = FALSE)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  backup <- file.path(th_home(), "backup", format(Sys.time(), "%Y%m%d-%H%M%S"))
  made <- character()
  for (s in src) {
    to <- file.path(dir, basename(s))
    if (dir.exists(to)) {
      dir.create(backup, recursive = TRUE, showWarnings = FALSE)
      if (!file.rename(to, file.path(backup, basename(s)))) {
        file.copy(to, backup, recursive = TRUE)
        unlink(to, recursive = TRUE)
      }
    }
    file.copy(s, dir, recursive = TRUE)
    made <- c(made, norm_path(to))
  }
  dir.create(th_home(), recursive = TRUE, showWarnings = FALSE)
  writeLines(norm_path(dir), th_mentor_mark())
  v <- tryCatch({
    l <- read_lines_utf8(file.path(dir, "mentor", "SKILL.md"))
    sub("^.*version: *\"?([0-9.]+)\"?.*$", "\\1", grep("version:", l, value = TRUE)[1])
  }, error = function(e) NA)
  th_say("\u2714 mentor skills", if (!is.na(v)) paste0(" ", v), "\uff1a", norm_path(dir))
  if (dir.exists(backup)) th_say("  \u820a\u7684\u653e\u5728 ", norm_path(backup))
  invisible(made)
}
