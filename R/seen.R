# What the user saw last time, per project, so the app can say what changed
# since. Kept in ~/.treehouse/seen.yaml (next to the registry), never in the
# project folder.

seen_path <- function() file.path(dirname(registry_path()), "seen.yaml")

read_seen <- function() {
  f <- seen_path()
  if (!file.exists(f)) return(list())
  tryCatch(yaml::yaml.load(paste(read_lines_utf8(f), collapse = "\n")) %||% list(),
           error = function(e) list())
}

# the snapshot of a project: log length and leaf states
seen_snapshot <- function(p) {
  list(log = nrow(p$log),
       leaves = as.list(stats::setNames(p$leaves$state, p$leaves$id)),
       next_action = p$next_action %||% NA_character_,
       at = format(Sys.time(), "%Y-%m-%d %H:%M"))
}

mark_seen <- function(key, p) {
  if (is.null(p) || !identical(p$state, "ok")) return(invisible())
  s <- read_seen()
  s[[key]] <- seen_snapshot(p)
  tryCatch({
    dir.create(dirname(seen_path()), recursive = TRUE, showWarnings = FALSE)
    write_atomic(yaml::as.yaml(s), seen_path())
  }, error = function(e) NULL)
  invisible()
}

#' What changed in a project since the user last looked
#' @keywords internal
changes_since <- function(p, before) {
  if (is.null(before) || !identical(p$state, "ok")) return(NULL)
  n_new <- max(0L, nrow(p$log) - as.integer(before$log %||% nrow(p$log)))
  old <- unlist(before$leaves %||% list())
  now <- stats::setNames(p$leaves$state, p$leaves$id)
  ids <- intersect(names(now), names(old))
  moved <- ids[now[ids] != old[ids]]
  lab <- function(s) leaf_state_label[[if (s %in% names(leaf_state_label)) s else "unknown"]]
  leaf_moves <- vapply(moved, function(i) paste0(i, " ", lab(old[[i]]), "\u2192", lab(now[[i]])), "")
  added <- setdiff(names(now), names(old))
  next_changed <- !identical(as.character(before$next_action %||% NA),
                             as.character(p$next_action %||% NA))
  if (!n_new && !length(moved) && !length(added) && !next_changed) return(NULL)
  list(new_log = n_new, leaf_moves = unname(leaf_moves), added = added,
       next_changed = next_changed, since = before$at %||% "")
}
