# The hypothesis tree as a list: the top, each sub-claim under it, each
# leaf under its claim with its light, threshold and object. A leaf opens to
# its full test, its log lines and two buttons that hand it to Claude. The
# picture of the tree is a static SVG kept below as an overview.

# A claim's light from its leaves: the most urgent state wins
claim_state <- function(states) {
  states <- states[!is.na(states)]
  if (!length(states)) return("todo")
  for (s in c("failed", "inconclusive", "running", "todo", "unknown"))
    if (s %in% states) return(if (s == "unknown") "todo" else s)
  if ("passed" %in% states) return("passed")
  if (all(states == "dropped")) return("dropped")
  "described"
}

tree_light <- function(state) {
  cols <- leaf_state_colors()
  st <- if (state %in% names(cols)) state else "unknown"
  htmltools::span(class = "th-light", style = paste0("--c:", cols[[st]]),
    htmltools::tags$i(), leaf_state_label[[st]])
}

tree_list_ui <- function(p, oc = NULL) {
  top <- p$plan$top %||% NA
  claims <- p$plan$claims
  leaves <- p$leaves
  if (is.na(top) && !nrow(claims) && !nrow(leaves))
    return(htmltools::p(class = "kit-hint", "plan.md \u88e1\u9084\u6c92\u6709\u5047\u8a2d\u6a39\u3002"))
  leaf_items <- function(ls) {
    if (!nrow(ls)) return(NULL)
    htmltools::tags$ul(class = "th-leaves", lapply(seq_len(nrow(ls)), function(i)
      htmltools::tags$li(tree_leaf(p, ls[i, , drop = FALSE], oc))))
  }
  all_states <- if (nrow(leaves)) leaves$state else character()
  htmltools::div(class = "th-treelist",
    htmltools::div(class = "th-tl-top",
      tree_light(claim_state(all_states)),
      htmltools::span(class = "th-tl-tag", "TOP"),
      htmltools::span(if (is.na(top)) "\u9084\u6c92\u5beb top" else top)),
    lapply(seq_len(nrow(claims)), function(i) {
      cl <- claims[i, ]
      ls <- leaves[leaves$claim == cl$id, , drop = FALSE]
      htmltools::div(class = "th-tl-claim",
        htmltools::div(class = "th-tl-claimhead",
          tree_light(claim_state(ls$state)),
          htmltools::span(class = "th-tl-tag", cl$id),
          htmltools::span(cl$text),
          if (!is.na(cl$confidence) && nzchar(cl$confidence))
            htmltools::span(class = "th-tl-meta", paste0("confidence: ", cl$confidence)),
          outline_chip(oc, cl$id)),
        leaf_items(ls))
    }),
    # leaves whose claim is not in the tree still show
    leaf_items(leaves[!leaves$claim %in% claims$id, , drop = FALSE]))
}

tree_leaf <- function(p, lf, oc = NULL) {
  short <- sub("\\s*;.*$", "", lf$test)
  kill_if <- lf$kill_if %||% NA
  has_kill <- !is.na(kill_if) && nzchar(kill_if) && !grepl("^(none|\u7121)", kill_if, ignore.case = TRUE)
  lg <- leaf_log(p$log, lf$id)
  htmltools::tags$details(class = paste("th-tl-leaf", if (isTRUE(lf$kill)) "th-tl-kill"),
    htmltools::tags$summary(
      tree_light(lf$state),
      htmltools::span(class = "th-tl-tag", lf$id),
      if (isTRUE(lf$kill)) htmltools::span(class = "th-tl-killtag", "KILL"),
      htmltools::span(class = "th-tl-test", short),
      if (!is.na(lf$object) && nzchar(lf$object))
        htmltools::span(class = "th-tl-obj", paste0("\u2192 ", sub("[,\uff0c].*$", "", lf$object))),
      outline_chip(oc, lf$id)),
    htmltools::div(class = "th-tl-body",
      htmltools::p(htmltools::strong("\u6aa2\u5b9a\uff1a"), lf$test),
      htmltools::p(htmltools::strong("\u9580\u6abb\uff1a"),
        if (has_kill) kill_if else "\u7121\uff08\u53ea\u63cf\u8ff0\uff09"),
      htmltools::p(htmltools::strong("\u7522\u51fa\uff1a"), lf$object %||% ""),
      if (nrow(lg)) htmltools::tags$ul(class = "th-tl-log",
        lapply(utils::tail(seq_len(nrow(lg)), 5), function(j)
          htmltools::tags$li(paste0(format(lg$date[j]), " ", lg$type[j], " \u00b7 ", lg$what[j]))))
      else htmltools::p(class = "kit-hint", "\u7d00\u9304\u88e1\u9084\u6c92\u6709\u63d0\u5230\u9019\u7247\u8449\u5b50\u3002"),
      htmltools::div(class = "th-tl-acts",
        htmltools::tags$button(type = "button", class = "btn btn-sm btn-secondary th-step-btn",
          `data-prompt` = paste0("\u8dd1\u8449\u5b50 ", lf$id, "\uff1a\u5beb\u7a0b\u5f0f\u3001\u8dd1\u3001\u5c0d\u7167\u9580\u6abb\uff0c\u7d50\u679c\u5beb\u9032\u5831\u544a\u548c log\u3002"),
          "\u8dd1\u9019\u7247"),
        htmltools::tags$button(type = "button", class = "btn btn-sm btn-secondary th-fill-btn",
          `data-fill` = paste0("\u6539\u8449\u5b50 ", lf$id, "\uff1a"),
          "\u6539\u9019\u7247"))))
}

# ---- static overview picture --------------------------------------------------

tree_svg <- function(p) {
  claims <- p$plan$claims
  leaves <- p$leaves
  if (!nrow(leaves) && !nrow(claims)) return(NULL)
  cols <- leaf_state_colors()
  col_of <- function(s) unname(cols[ifelse(s %in% names(cols), s, "unknown")])
  bw <- 92; gap <- 14; bh <- 34; pad <- 16
  # leaves in claim order, so each claim sits over its own leaves
  ord <- order(match(leaves$claim, claims$id), seq_len(nrow(leaves)))
  leaves <- leaves[ord, , drop = FALSE]
  n <- max(nrow(leaves), nrow(claims), 1)
  W <- pad * 2 + n * bw + (n - 1) * gap
  lx <- pad + (seq_len(nrow(leaves)) - 1) * (bw + gap)
  y <- c(top = 14, claim = 92, leaf = 170); H <- y[["leaf"]] + bh + 14
  esc <- function(x) htmltools::htmlEscape(x)
  box <- function(x, yy, label, sub, col, w = bw, thick = FALSE, tip = "")
    sprintf(paste0('<g><title>%s</title><rect x="%.1f" y="%.1f" width="%.1f" height="%d" rx="6" ',
                   'fill="#21222c" stroke="%s" stroke-width="%s"/>',
                   '<text x="%.1f" y="%.1f" text-anchor="middle" fill="%s" font-size="12" font-weight="700">%s</text>',
                   '<text x="%.1f" y="%.1f" text-anchor="middle" fill="%s" font-size="10">%s</text></g>'),
            esc(tip), x, yy, w, bh, col, if (thick) 3.5 else 1.5,
            x + w / 2, yy + 14, col, esc(label), x + w / 2, yy + 27, col, esc(sub))
  line <- function(x1, y1, x2, y2)
    sprintf('<line x1="%.1f" y1="%.1f" x2="%.1f" y2="%.1f" stroke="#6272a4" stroke-width="1.2"/>', x1, y1, x2, y2)
  parts <- character()
  cx <- numeric()
  for (i in seq_len(nrow(claims))) {
    k <- which(leaves$claim == claims$id[i])
    cx[i] <- if (length(k)) mean(lx[k]) else pad + (i - 1) * (bw + gap)
  }
  top_x <- W / 2 - bw * 0.75
  all_st <- claim_state(leaves$state)
  for (i in seq_along(cx)) {
    parts <- c(parts, line(top_x + bw * 0.75, y[["top"]] + bh, cx[i] + bw / 2, y[["claim"]]))
    st <- claim_state(leaves$state[leaves$claim == claims$id[i]])
    parts <- c(parts, box(cx[i], y[["claim"]], claims$id[i], leaf_state_label[[if (st %in% names(leaf_state_label)) st else "unknown"]],
                          col_of(st), tip = claims$text[i]))
  }
  for (j in seq_len(nrow(leaves))) {
    i <- match(leaves$claim[j], claims$id)
    if (!is.na(i)) parts <- c(parts, line(cx[i] + bw / 2, y[["claim"]] + bh, lx[j] + bw / 2, y[["leaf"]]))
    st <- if (leaves$state[j] %in% names(leaf_state_label)) leaves$state[j] else "unknown"
    parts <- c(parts, box(lx[j], y[["leaf"]], paste0(leaves$id[j], if (isTRUE(leaves$kill[j])) " KILL"),
                          leaf_state_label[[st]], col_of(st), thick = isTRUE(leaves$kill[j]),
                          tip = leaves$test[j]))
  }
  parts <- c(box(top_x, y[["top"]], "TOP", leaf_state_label[[all_st]], col_of(all_st),
                 w = bw * 1.5, tip = p$plan$top %||% ""), parts)
  htmltools::HTML(sprintf(paste0('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 %.0f %.0f" ',
    'width="%.0f" style="max-width:100%%;height:auto" role="img" aria-label="hypothesis tree" ',
    'font-family="TH DM Sans, TH Noto Sans TC, PingFang TC, Microsoft JhengHei, sans-serif">%s</svg>'),
    W, H, W, paste(parts, collapse = "")))
}

tree_list_css <- "
.th-treelist { margin: 6px 0 14px 0; }
.th-light { display:inline-flex; align-items:center; gap:4px; min-width:4.2em; font-size:.75rem; color: var(--c); }
.th-light i { width:10px; height:10px; border-radius:50%; background: var(--c); display:inline-block; }
.th-tl-tag { font-family: 'JetBrains Mono', monospace; font-weight:700; color:#bd93f9; margin: 0 6px 0 2px; }
.th-tl-top { font-size:1.15rem; font-weight:700; display:flex; gap:6px; align-items:baseline; padding: 6px 0 10px 0; border-bottom: 1px solid rgba(255,255,255,.12); }
.th-tl-claim { margin: 12px 0 0 14px; }
.th-tl-claimhead { font-size:1rem; font-weight:700; display:flex; gap:6px; align-items:baseline; }
.th-tl-meta { font-weight:400; font-size:.78rem; color:#a3a8c3; margin-left:8px; }
.th-leaves { list-style:none; margin: 4px 0 0 22px; padding:0; }
.th-tl-leaf summary { display:flex; gap:6px; align-items:baseline; cursor:pointer; padding:3px 0; font-size:.92rem; }
.th-tl-leaf summary::marker { content: ''; }
.th-tl-kill summary .th-tl-test { font-weight:700; }
.th-tl-killtag { font-size:.7rem; font-weight:700; padding:0 6px; border-radius:999px; background:#ff5555; color:#21222c; }
.th-tl-obj { margin-left:auto; padding-left:10px; font-size:.8rem; color:#8be9fd; white-space:nowrap; }
.th-tl-body { margin: 2px 0 10px 4.6em; padding: 8px 12px; border-left: 2px solid #44475a; font-size:.88rem; }
.th-tl-body p { margin: 0 0 4px 0; }
.th-tl-log { font-size:.8rem; color:#a3a8c3; margin: 4px 0; padding-left: 18px; }
.th-tl-acts { display:flex; gap:8px; margin-top:6px; }
.th-tree-svg { overflow-x:auto; padding: 10px; }
.th-tl-head { flex: none; font-weight:400; font-size:.76rem; color:#50fa7b; margin-left:10px; padding:0 6px; border:1px solid rgba(80,250,123,.4); border-radius:4px; white-space:nowrap; overflow:hidden; text-overflow:ellipsis; max-width:22em; }
.th-tl-nohead { color:#a3a8c3; border-color:rgba(163,168,195,.35); }
.th-tl-under { color:#a3a8c3; border-style:dashed; }
"

#' Log lines that mention a leaf
#' @keywords internal
leaf_log <- function(log, id) {
  if (!nrow(log)) return(log)
  pat <- paste0("(^|[^0-9a-z])", id, "([^0-9a-z]|$)")
  hit <- grepl(pat, log$part) | grepl(pat, log$what)
  log[hit, , drop = FALSE]
}
