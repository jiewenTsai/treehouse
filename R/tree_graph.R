#' Nodes and edges of a project's hypothesis tree
#' @keywords internal
tree_graph <- function(p) {
  top <- p$plan$top %||% NA
  claims <- p$plan$claims
  leaves <- p$leaves
  wrap <- function(x, n = 28) {
    x <- ifelse(is.na(x), "", x)
    vapply(x, function(s) paste(strwrap(s, n), collapse = "\n"), "",
           USE.NAMES = FALSE)
  }
  trunc <- function(x, n) ifelse(nchar(x) > n, paste0(substr(x, 1, n - 1), "\u2026"), x)

  nodes <- data.frame(
    id = "TOP", label = wrap(trunc(gsub("\\s*->\\s*", " \u2192 ", ifelse(is.na(top), "TOP", top)), 110), 34),
    title = ifelse(is.na(top), "", top), level = 1, shape = "box",
    color.background = dracula[["line"]], color.border = dracula[["fg"]],
    font.color = dracula[["fg"]], borderWidth = 2, stringsAsFactors = FALSE
  )
  if (nrow(claims)) {
    nodes <- rbind(nodes, data.frame(
      id = paste0("c", claims$id),
      label = wrap(paste0(claims$id, "  ", trunc(claims$text, 70))),
      title = paste0(claims$text, "<br>confidence: ", claims$confidence),
      level = 2, shape = "box",
      color.background = dracula[["darker"]], color.border = dracula[["comment"]],
      font.color = dracula[["fg"]], borderWidth = 1.5, stringsAsFactors = FALSE))
  }
  if (nrow(leaves)) {
    cols <- leaf_state_colors()
    st <- ifelse(leaves$state %in% names(cols), leaves$state, "unknown")
    nodes <- rbind(nodes, data.frame(
      id = paste0("l", leaves$id),
      label = paste0(leaves$id, ifelse(leaves$kill, "  KILL", ""),
                     " \u00b7 ", unname(leaf_state_label[st]), "\n",
                     wrap(trunc(sub("\\s*;.*$", "", leaves$test), 36), 18)),
      title = paste0(leaves$test, "<br>object: ", leaves$object),
      level = 3, shape = "box",
      color.background = dracula[["darker"]],
      color.border = unname(cols[st]),
      font.color = unname(cols[st]),
      borderWidth = ifelse(leaves$kill, 4, 2),
      stringsAsFactors = FALSE))
  }
  edges <- data.frame(from = character(), to = character())
  if (nrow(claims)) edges <- rbind(edges, data.frame(from = "TOP", to = paste0("c", claims$id)))
  if (nrow(leaves)) {
    from <- ifelse(paste0("c", leaves$claim) %in% nodes$id,
                   paste0("c", leaves$claim), "TOP")
    edges <- rbind(edges, data.frame(from = from, to = paste0("l", leaves$id)))
  }
  # a clicked or hovered node keeps a dark fill, so its text stays readable
  nodes$color.highlight.background <- "#343746"
  nodes$color.highlight.border <- dracula[["fg"]]
  nodes$color.hover.background <- "#343746"
  nodes$color.hover.border <- nodes$color.border
  list(nodes = nodes, edges = edges)
}

#' Log lines that mention a leaf
#' @keywords internal
leaf_log <- function(log, id) {
  if (!nrow(log)) return(log)
  pat <- paste0("(^|[^0-9a-z])", id, "([^0-9a-z]|$)")
  hit <- grepl(pat, log$part) | grepl(pat, log$what)
  log[hit, , drop = FALSE]
}
