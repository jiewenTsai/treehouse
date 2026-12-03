#' Find the Quarto command line tool
#'
#' Looks at QUARTO_PATH, then the PATH, then the copies that Positron and
#' RStudio bring with them, and the usual install folders on macOS, Windows
#' and Linux. When several are found, the newest version wins.
#' @return The path to quarto, or "" when none is found.
#' @export
quarto_bin <- function() {
  env <- Sys.getenv("QUARTO_PATH")
  if (nzchar(env) && file.exists(env)) return(env)
  exe <- if (.Platform$OS.type == "windows") "quarto.exe" else "quarto"
  bundled <- function(app) file.path(app, "quarto", "bin", exe)
  la <- Sys.getenv("LOCALAPPDATA")
  pf <- Sys.getenv("ProgramFiles", "C:/Program Files")
  cand <- c(
    unname(Sys.which("quarto")),
    "/Applications/quarto/bin/quarto",
    bundled("/Applications/Positron.app/Contents/Resources/app"),
    bundled("/Applications/RStudio.app/Contents/Resources/app"),
    file.path(la, "Programs", "Quarto", "bin", exe),
    file.path(pf, "Quarto", "bin", exe),
    bundled(file.path(la, "Programs", "Positron", "resources", "app")),
    bundled(file.path(pf, "Positron", "resources", "app")),
    bundled(file.path(pf, "RStudio", "resources", "app")),
    "/opt/quarto/bin/quarto",
    bundled("/usr/share/positron/resources/app"),
    bundled("/usr/lib/rstudio/resources/app")
  )
  cand <- unique(cand[nzchar(cand) & file.exists(cand)])
  if (!length(cand)) return("")
  if (length(cand) == 1) return(cand)
  v <- vapply(cand, quarto_version, "")
  ok <- nzchar(v)
  if (!any(ok)) return(cand[1])
  cand <- cand[ok]; v <- v[ok]
  cand[order(numeric_version(v), decreasing = TRUE)][1]
}

quarto_version <- function(bin) {
  r <- tryCatch(processx::run(bin, "--version", timeout = 30, error_on_status = FALSE),
                error = function(e) NULL)
  if (is.null(r) || r$status != 0) return("")
  v <- trimws(r$stdout)
  if (grepl("^[0-9]+(\\.[0-9]+)+$", v)) v else ""
}

apaquarto_dir <- function(path) {
  file.path(path, "paper", "_extensions", "wjschne", "apaquarto")
}

#' Version of apaquarto in a project
#'
#' @param path Project folder.
#' @return The version in paper/_extensions, or "" when it is not there.
#' @export
apaquarto_version <- function(path) {
  f <- file.path(apaquarto_dir(path), "_extension.yml")
  if (!file.exists(f)) return("")
  y <- tryCatch(yaml::read_yaml(f), error = function(e) NULL)
  if (is.null(y$version)) "" else as.character(y$version)
}

#' Download apaquarto into a project
#'
#' Runs `quarto add wjschne/apaquarto` in the project's paper folder, so
#' the newest release goes into paper/_extensions. The paper keeps that
#' version, and every machine renders it the same way.
#' @param path Project folder.
#' @param bin Path to quarto.
#' @return A list: ok, version and a message.
#' @export
add_apaquarto <- function(path, bin = quarto_bin()) {
  if (!nzchar(bin))
    return(list(ok = FALSE, version = "",
                message = "\u627e\u4e0d\u5230 Quarto\uff08\u88dd\u4e86 Positron\u3001RStudio \u6216 Quarto \u5c31\u6709\uff09"))
  paper <- file.path(path, "paper")
  dir.create(paper, showWarnings = FALSE)
  r <- tryCatch(processx::run(bin, c("add", "wjschne/apaquarto", "--no-prompt"),
                              wd = paper, timeout = 180, error_on_status = FALSE),
                error = function(e) list(status = -1, stdout = "", stderr = conditionMessage(e)))
  v <- apaquarto_version(path)
  if (r$status == 0 && nzchar(v))
    return(list(ok = TRUE, version = v,
                message = paste0("\u5df2\u4e0b\u8f09 apaquarto ", v, " \u5230 paper/_extensions")))
  err <- trimws(paste(r$stderr, r$stdout))
  err <- utils::tail(strsplit(err, "\n")[[1]], 3)
  list(ok = FALSE, version = "",
       message = paste0("apaquarto \u6c92\u6709\u4e0b\u8f09\u6210\u529f\uff08\u53ef\u80fd\u6c92\u6709\u7db2\u8def\uff09\uff1a", paste(err, collapse = " ")))
}

# The folder of the pandoc that ships with quarto (bin/tools/<arch>/ on macOS
# and Linux, bin/tools/ on Windows), or "". R code run during a render finds
# pandoc through RSTUDIO_PANDOC first, so pointing it here keeps a broken
# pandoc elsewhere on PATH from stopping the render.
quarto_pandoc_dir <- function(quarto = quarto_bin()) {
  if (!length(quarto) || !nzchar(quarto %||% "") || !file.exists(quarto)) return("")
  exe <- if (.Platform$OS.type == "windows") "pandoc.exe" else "pandoc"
  tools <- file.path(dirname(quarto), "tools")
  arch <- if (grepl("arm|aarch", R.version$arch)) "aarch64" else "x86_64"
  cand <- file.path(c(file.path(tools, arch), tools, list.dirs(tools, recursive = FALSE)), exe)
  cand <- cand[file.exists(cand)]
  if (length(cand)) normalizePath(dirname(cand[1]), mustWork = FALSE) else ""
}

# Environment for a process that may render: quarto's pandoc first on PATH
# (rmarkdown tries every pandoc it finds, so a broken one later on PATH is
# never reached), and RSTUDIO_PANDOC pointing to it unless the user set it.
pandoc_env <- function(quarto = quarto_bin(), path = Sys.getenv("PATH")) {
  d <- quarto_pandoc_dir(quarto)
  if (!nzchar(d)) return(character())
  old <- strsplit(path, .Platform$path.sep, fixed = TRUE)[[1]]
  out <- c(PATH = paste(c(d, setdiff(old, d)), collapse = .Platform$path.sep))
  if (!nzchar(Sys.getenv("RSTUDIO_PANDOC"))) out <- c(out, RSTUDIO_PANDOC = d)
  out
}
