#' Read one mentor project folder
#'
#' Combines plan.md, log.md and status.yaml. plan.md is the source of
#' truth; status.yaml adds leaf states and the next action. Where the two
#' disagree, the plan value is kept and the disagreement is listed in
#' `mismatches`.
#'
#' @param path Project folder.
#' @param today Date for the day count.
#' @return A list describing the project.
#' @export
read_project <- function(path, today = Sys.Date()) {
  path <- norm_path(path)
  if (!dir.exists(path)) {
    return(list(path = path, state = "missing"))
  }
  plan <- tryCatch(read_plan(file.path(path, "plan.md"), today = today),
                   error = function(e) structure(list(), error = conditionMessage(e)))
  if (!is.null(attr(plan, "error"))) {
    return(list(path = path, state = "error",
                error = paste("plan.md could not be read:", attr(plan, "error"))))
  }
  if (is.null(plan)) {
    return(list(path = path, state = "not started"))
  }
  mism <- character()
  # each file is read on its own: one bad file never hides the others
  log <- tryCatch(read_log(file.path(path, "log.md")), error = function(e) {
    mism <<- c(mism, paste("log.md could not be read:", conditionMessage(e)))
    read_log(tempfile())
  })
  status <- tryCatch(read_status(file.path(path, "status.yaml")),
                     error = function(e) structure(list(), error = conditionMessage(e)))

  leaves <- plan$leaves
  leaves$state <- if (nrow(leaves)) "unknown" else character()

  has_status <- !is.null(status) && length(status) > 0
  if (has_status && !is.null(status$leaves)) {
    sl <- status$leaves
    i <- match(leaves$id, sl$id)
    leaves$state[!is.na(i)] <- sl$state[i[!is.na(i)]]
    only_plan <- setdiff(leaves$id, sl$id)
    only_status <- setdiff(sl$id, leaves$id)
    if (length(only_plan))
      mism <- c(mism, paste("leaves in plan.md, not in status.yaml:",
                            paste(only_plan, collapse = ", ")))
    if (length(only_status))
      mism <- c(mism, paste("leaves in status.yaml, not in plan.md:",
                            paste(only_status, collapse = ", ")))
    kp <- leaves$id[leaves$kill]
    ks <- sl$id[sl$kill]
    if (length(kp) && length(ks) && !setequal(kp, ks))
      mism <- c(mism, sprintf("kill leaf: plan.md %s, status.yaml %s",
                              paste(kp, collapse = ","),
                              paste(ks, collapse = ",")))
    bad <- setdiff(unique(sl$state), leaf_states)
    if (length(bad))
      mism <- c(mism, paste("unknown leaf states in status.yaml:",
                            paste(bad, collapse = ", ")))
  }
  if (has_status) {
    sp <- suppressWarnings(as.integer(sub("\\D.*", "", as.character(status$phase %||% ""))))
    if (length(sp) == 1 && !is.na(sp) && !is.na(plan$phase$number) &&
        sp != plan$phase$number)
      mism <- c(mism, sprintf("phase: plan.md %s, status.yaml %s",
                              plan$phase$number, status$phase))
    sd <- status$decision
    if (length(sd) == 1 && !is.na(sd) && !is.na(plan$decision$exit) &&
        !identical(toupper(as.character(sd)), plan$decision$exit))
      mism <- c(mism, sprintf("decision: plan.md %s, status.yaml %s",
                              plan$decision$exit, sd))
  }
  if (!is.null(attr(status, "error")))
    mism <- c(mism, paste("status.yaml could not be read:",
                          attr(status, "error")))

  list(
    path = path,
    state = "ok",
    title = plan$title,
    plan = plan,
    log = log,
    status = if (has_status) status else NULL,
    leaves = leaves,
    next_action = if (has_status) status[["next"]] else NA_character_,
    updated = latest_mtime(path),
    mismatches = mism
  )
}

latest_mtime <- function(path) {
  f <- file.path(path, c("plan.md", "log.md", "tests.md", "status.yaml"))
  f <- f[file.exists(f)]
  if (!length(f)) return(NA)
  max(file.mtime(f))
}

# The files a change in which is shown. report/estimates (raw replicate
# output) and report/old (earlier versions) can hold thousands of files and
# are never shown, so they are not listed at all.
tracked_files <- function(p) {
  r <- file.path(p, "report")
  top <- list.files(r, full.names = TRUE)
  sub <- top[dir.exists(top)]
  sub <- sub[!basename(sub) %in% c("estimates", "old")]
  c(top[!dir.exists(top)],
    list.files(c(sub, file.path(p, c("paper", "figures", "source", "reviews"))),
               recursive = TRUE, full.names = TRUE))
}

#' Signature of a project's files, for polling
#' @param paths Project folders.
#' @keywords internal
files_signature <- function(paths) {
  f <- unlist(lapply(paths, function(p) {
    c(file.path(p, c("plan.md", "log.md", "tests.md", "status.yaml",
                     "reviewer-notes.md", "author-notes.md", "placement.yaml")),
      tracked_files(p))
  }))
  f <- f[file.exists(f)]
  if (!length(f)) return("")
  # size as well as mtime, and mtime to the microsecond: two writes within
  # one second must still count as a change
  info <- file.info(f, extra_cols = FALSE)
  paste(f, info$size, format(info$mtime, "%Y-%m-%d %H:%M:%OS6"), collapse = "\n")
}
