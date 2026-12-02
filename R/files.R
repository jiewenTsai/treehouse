# File helpers that behave the same on macOS, Windows and Linux.

# Absolute path with forward slashes, so paths never need escaping as regex
# and compare the same on every platform.
norm_path <- function(x) {
  if (!length(x)) return(character())
  normalizePath(path.expand(x), winslash = "/", mustWork = FALSE)
}

# macOS and Windows file systems are case-insensitive by default
same_path <- function(a, b) {
  a <- norm_path(a); b <- norm_path(b)
  if (.Platform$OS.type == "windows" || Sys.info()[["sysname"]] == "Darwin")
    tolower(a) == tolower(b)
  else a == b
}

# Path of x relative to folder root (both absolute); no regex involved.
rel_path <- function(x, root) {
  x <- norm_path(x); root <- sub("/+$", "", norm_path(root))
  inside <- startsWith(tolower(x), tolower(paste0(root, "/")))
  ifelse(inside, substring(x, nchar(root) + 2L), x)
}

# Read a UTF-8 text file; drops a byte-order mark that Windows editors add.
read_lines_utf8 <- function(path) {
  con <- file(path, encoding = "UTF-8-BOM")
  on.exit(close(con))
  x <- readLines(con, warn = FALSE)
  enc2utf8(x)
}

# A date written as YYYY-MM-DD, or NA (never an error).
as_ymd <- function(x) {
  x <- as.character(x)
  out <- suppressWarnings(as.Date(x, format = "%Y-%m-%d"))
  out[!grepl("^\\s*\\d{4}-\\d{2}-\\d{2}", x %||% "")] <- as.Date(NA)
  out
}

# Write a file safely: to a temp file in the same folder, then rename.
write_atomic <- function(text, path) {
  tmp <- tempfile(".treehouse-", tmpdir = dirname(path))
  writeLines(enc2utf8(text), tmp, useBytes = TRUE)
  if (!file.rename(tmp, path)) {
    # rename over an open file can fail on Windows: copy instead
    ok <- file.copy(tmp, path, overwrite = TRUE)
    unlink(tmp)
    if (!ok) stop("Could not write ", path, call. = FALSE)
  }
  invisible(path)
}

# Open a folder in the system file manager.
open_folder <- function(path) {
  path <- norm_path(path)
  if (.Platform$OS.type == "windows") {
    shell.exec(path)
  } else if (Sys.info()[["sysname"]] == "Darwin") {
    system2("open", shQuote(path), wait = FALSE)
  } else {
    system2("xdg-open", shQuote(path), wait = FALSE, stdout = FALSE, stderr = FALSE)
  }
  invisible(path)
}
