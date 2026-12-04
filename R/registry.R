#' Where the project list lives
#'
#' Defaults to `projects.yaml` in treehouse's own folder
#' (`~/.treehouse`). Set the option `treehouse.registry` to use another file
#' (tests do).
#' @export
registry_path <- function() {
  getOption("treehouse.registry", file.path(th_home(), "projects.yaml"))
}

#' List registered projects
#'
#' Each project is bound to exactly one folder.
#' @return A data frame with name, path, added.
#' @export
list_projects <- function() {
  f <- registry_path()
  empty <- data.frame(name = character(), path = character(),
                      added = character(), stringsAsFactors = FALSE)
  if (!file.exists(f)) return(empty)
  rd <- function(x) yaml::yaml.load(paste(read_lines_utf8(x), collapse = "\n"))$projects
  r <- tryCatch(rd(f), error = function(e) {
    # a damaged list falls back to the copy kept before the last write
    bak <- paste0(f, ".bak")
    if (file.exists(bak)) {
      warning("projects.yaml could not be read; using projects.yaml.bak", call. = FALSE)
      tryCatch(rd(bak), error = function(e2) stop(e))
    } else stop(e)
  })
  if (!length(r)) return(empty)
  data.frame(
    name = vapply(r, function(x) as.character(x$name %||% basename(x$path)), ""),
    path = vapply(r, function(x) as.character(x$path), ""),
    added = vapply(r, function(x) as.character(x$added %||% NA), ""),
    stringsAsFactors = FALSE
  )
}

write_registry <- function(df) {
  f <- registry_path()
  dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
  items <- lapply(seq_len(nrow(df)), function(i)
    list(name = df$name[i], path = df$path[i], added = df$added[i]))
  # keep the previous list, then write the new one in a single step, so a
  # crash or a second writer never leaves a half-written file
  # only a list that still reads becomes the backup
  readable <- file.exists(f) && !inherits(tryCatch(
    yaml::yaml.load(paste(read_lines_utf8(f), collapse = "\n")), error = function(e) e), "error")
  if (readable) file.copy(f, paste0(f, ".bak"), overwrite = TRUE)
  write_atomic(yaml::as.yaml(list(projects = items)), f)
  invisible(df)
}

#' Bind a folder as a project
#'
#' One folder, one project: binding a folder that is already bound is an
#' error. The folder must exist; it need not hold plan.md yet (the project
#' then shows as not started).
#' @param path Folder.
#' @param name Display name; defaults to the folder name.
#' @export
add_project <- function(path, name = NULL) {
  if (!dir.exists(path)) stop("Folder not found: ", path, call. = FALSE)
  path <- norm_path(path)
  df <- list_projects()
  if (any(same_path(df$path, path))) stop("This folder is already a project: ", path,
                              call. = FALSE)
  if (is.null(name) || !nzchar(name)) name <- basename(path)
  if (name %in% df$name) stop("A project with this name exists: ", name,
                              call. = FALSE)
  df[nrow(df) + 1, ] <- list(name, path, as.character(Sys.Date()))
  write_registry(df)
}

#' Unbind a project (the folder is not touched)
#' @param name Project name.
#' @export
remove_project <- function(name) {
  df <- list_projects()
  if (!name %in% df$name) stop("No project named ", name, call. = FALSE)
  write_registry(df[df$name != name, , drop = FALSE])
}

#' Point a project at its moved folder
#' @param name Project name.
#' @param path New folder.
#' @export
relocate_project <- function(name, path) {
  df <- list_projects()
  if (!name %in% df$name) stop("No project named ", name, call. = FALSE)
  if (!dir.exists(path)) stop("Folder not found: ", path, call. = FALSE)
  path <- norm_path(path)
  if (any(same_path(df$path[df$name != name], path)))
    stop("This folder is already a project: ", path, call. = FALSE)
  df$path[df$name == name] <- path
  write_registry(df)
}

#' Rename a project (the folder is not touched)
#' @param name Current name.
#' @param new_name New name.
#' @export
rename_project <- function(name, new_name) {
  df <- list_projects()
  new_name <- trimws(new_name)
  if (!name %in% df$name) stop("No project named ", name, call. = FALSE)
  if (!nzchar(new_name)) stop("The new name is empty.", call. = FALSE)
  if (new_name %in% df$name[df$name != name])
    stop("A project with this name exists: ", new_name, call. = FALSE)
  df$name[df$name == name] <- new_name
  write_registry(df)
}

#' Make a new project folder and bind it
#'
#' Creates a folder (it must not exist yet) and binds it. Claude Code,
#' started in that folder, then writes plan.md and the other files from the
#' mentor templates. When `apaquarto` is TRUE, the newest apaquarto is also
#' downloaded into paper/_extensions, for Word output later; if that fails,
#' the folder is still made and the reason is kept in the "apaquarto"
#' attribute of the result.
#' @param parent Folder to create the project in.
#' @param name Folder and project name.
#' @param apaquarto Download apaquarto into paper/_extensions.
#' @export
create_project <- function(parent, name, apaquarto = TRUE) {
  name <- trimws(name)
  if (!nzchar(name) || grepl("[/\\\\:*?\"<>|]", name))
    stop("Use a folder name without / \\ : * ? \" < > |", call. = FALSE)
  if (!dir.exists(parent)) stop("Folder not found: ", parent, call. = FALSE)
  path <- file.path(norm_path(parent), name)
  if (file.exists(path)) stop("This folder already exists: ", path,
                              "; bind it instead.", call. = FALSE)
  if (name %in% list_projects()$name)
    stop("A project with this name exists: ", name, call. = FALSE)
  dir.create(path)
  add_project(path, name)
  if (isTRUE(apaquarto)) attr(path, "apaquarto") <- add_apaquarto(path)
  invisible(path)
}
