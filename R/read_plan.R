#' Read a mentor plan.md
#'
#' Parses the fixed header fields, the gate table and the hypothesis tree.
#' Anything it cannot parse is left as NA; the raw text is kept so the app
#' can always show it.
#'
#' @param path Path to plan.md.
#' @param today Date used for the day count when plan.md gives none.
#' @return A list: title, fields, phase, decision, gates, top, claims,
#'   leaves, raw.
#' @export
read_plan <- function(path, today = Sys.Date()) {
  if (!file.exists(path)) return(NULL)
  lines <- read_lines_utf8(path)
  title <- sub("^#\\s*plan:\\s*", "", lines[grepl("^#\\s*plan:", lines)][1])

  field <- function(key) {
    hit <- grep(paste0("^", key, ":"), lines, value = TRUE)[1]
    if (is.na(hit)) return(NA_character_)
    trimws(sub(paste0("^", key, ":\\s*"), "", hit))
  }

  list(
    title = if (is.na(title)) NA_character_ else trimws(title),
    fields = list(
      working_title = field("Working title"),
      journal = field("Target journal"),
      status = field("Status"),
      answer = field("Answer"),
      plan_version = field("Plan version"),
      frozen = field("Frozen")
    ),
    phase = parse_phase(field("Phase"), today),
    decision = parse_decision(field("Decision point")),
    gates = parse_gates(lines),
    top = parse_top(lines),
    claims = parse_tree(lines)$claims,
    leaves = parse_tree(lines)$leaves,
    raw = lines
  )
}

parse_phase <- function(x, today = Sys.Date()) {
  out <- list(number = NA_integer_, name = NA_character_,
              since = as.Date(NA), day = NA_integer_)
  if (is.na(x) || !nzchar(x)) return(out)
  num <- regmatches(x, regexpr("^\\s*[123]", x))
  if (length(num)) out$number <- as.integer(num)
  nm <- regmatches(x, regexpr("(explore|form|refine)", x))
  if (length(nm)) out$name <- nm
  since <- regmatches(x, regexpr("\\d{4}-\\d{2}-\\d{2}", x))
  if (length(since)) out$since <- as_ymd(since)
  # the day in plan.md is only as fresh as the last edit, so count from
  # "since" when it is there; fall back to the written day
  day <- regmatches(x, regexpr("day\\s+\\d+", x))
  if (!is.na(out$since)) {
    out$day <- as.integer(as.Date(today) - out$since) + 1L
  } else if (length(day)) {
    out$day <- as.integer(sub("day\\s+", "", day))
  }
  out
}

parse_decision <- function(x) {
  out <- list(exit = NA_character_, date = as.Date(NA))
  if (is.na(x)) return(out)
  ex <- regmatches(x, regexpr("\\b(GO|NARROW|PIVOT|STOP)\\b", x))
  # the template line lists all four; only a single exit counts
  all <- regmatches(x, gregexpr("\\b(GO|NARROW|PIVOT|STOP)\\b", x))[[1]]
  if (length(all) == 1) out$exit <- ex
  d <- regmatches(x, regexpr("\\d{4}-\\d{2}-\\d{2}", x))
  if (length(d)) out$date <- as_ymd(d)
  out
}

gate_keys <- c("1", "decision", "2", "3", "4", "5")

parse_gates <- function(lines) {
  out <- data.frame(gate = gate_keys,
                    label = c("1 Framing", "Decision", "2 Report",
                              "3 Pyramid", "4 Draft", "5 Release"),
                    state = "not run", date = NA_character_,
                    stringsAsFactors = FALSE)
  rows <- grep("^\\|\\s*(\\d\\s+\\w+|Decision)\\s*\\|", lines, value = TRUE)
  for (r in rows) {
    f <- trimws(strsplit(sub("^\\|", "", r), "|", fixed = TRUE)[[1]])
    key <- if (grepl("^Decision", f[1])) "decision" else substr(f[1], 1, 1)
    i <- match(key, out$gate)
    if (is.na(i)) next
    out$state[i] <- if (length(f) >= 2 && nzchar(f[2])) f[2] else "not run"
    if (length(f) >= 3 && nzchar(f[3])) out$date[i] <- f[3]
  }
  out
}

tree_block <- function(lines) {
  start <- grep("^###\\s*3\\.?\\s*Hypothesis tree", lines)
  if (!length(start)) return(character())
  rest <- lines[(start[1] + 1):length(lines)]
  end <- grep("^#{2,3}\\s", rest)
  if (length(end)) rest <- rest[seq_len(end[1] - 1)]
  rest
}

parse_top <- function(lines) {
  hit <- grep("^TOP", tree_block(lines), value = TRUE)[1]
  if (is.na(hit)) return(NA_character_)
  trimws(sub("^TOP[^:]*:\\s*", "", hit))
}

parse_tree <- function(lines) {
  block <- tree_block(lines)
  claims <- data.frame(id = character(), text = character(),
                       confidence = character(), stringsAsFactors = FALSE)
  leaves <- data.frame(id = character(), claim = character(),
                       test = character(), object = character(),
                       kill = logical(), kill_if = character(),
                       stringsAsFactors = FALSE)
  cur_claim <- NA_character_
  cur_leaf <- NA_integer_
  for (ln in block) {
    if (grepl("^\\d+\\s+\\S", ln)) {
      id <- sub("^(\\d+).*", "\\1", ln)
      body <- sub("^\\d+\\s+", "", ln)
      conf <- NA_character_
      if (grepl("confidence:", body)) {
        conf <- trimws(sub(".*confidence:\\s*", "", body))
        body <- sub("\\s*confidence:.*$", "", body)
      }
      claims[nrow(claims) + 1, ] <- list(id, trimws(body), conf)
      cur_claim <- id
      cur_leaf <- NA_integer_
    } else if (grepl("^\\s+\\d+[a-z]\\s+test:", ln)) {
      id <- sub("^\\s+(\\d+[a-z]).*", "\\1", ln)
      test <- trimws(sub("^\\s+\\d+[a-z]\\s+test:\\s*", "", ln))
      kill <- grepl("KILL LEAF", test)
      test <- trimws(sub("KILL LEAF", "", test))
      leaves[nrow(leaves) + 1, ] <- list(id, sub("[a-z]$", "", id), test,
                                         NA_character_, kill, NA_character_)
      cur_leaf <- nrow(leaves)
    } else if (!is.na(cur_leaf)) {
      if (grepl("KILL LEAF", ln)) leaves$kill[cur_leaf] <- TRUE
      if (grepl("^\\s+kill if", ln)) {
        k <- sub("^\\s+kill if[^:]*:", "", ln)
        k <- trimws(sub("(^|\\s{2,})source:.*$", "", k))
        leaves$kill_if[cur_leaf] <- if (nzchar(k)) k else NA_character_
      }
      if (grepl("^\\s+object:", ln)) {
        obj <- trimws(sub("^\\s+object:\\s*", "", ln))
        leaves$object[cur_leaf] <- trimws(sub("KILL LEAF", "", obj))
      }
    }
  }
  list(claims = claims, leaves = leaves)
}
