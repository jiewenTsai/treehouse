# Choosing folders by clicking, and showing paths so they can be copied.
#
# A browser page cannot hand a full folder path to the server, so the folder
# list is read by the server (which runs on this computer) and shown in a
# dialog. Only folder names are listed; nothing is opened or changed.

# The folders in one folder, for the picker
folder_listing <- function(path, bound = character(), max = 500L) {
  path <- norm_path(path)
  if (!dir.exists(path)) path <- home_dir()
  d <- tryCatch(list.dirs(path, recursive = FALSE, full.names = TRUE),
                error = function(e) character())
  d <- d[!startsWith(basename(d), ".") & !startsWith(basename(d), "$")]
  d <- d[order(tolower(basename(d)))]
  more <- length(d) > max
  d <- utils::head(d, max)
  par <- norm_path(dirname(path))
  list(
    path = path,
    parent = if (same_path(par, path)) NA_character_ else par,
    more = more,
    dirs = data.frame(
      name = basename(d),
      path = norm_path(d),
      project = file.exists(file.path(d, "plan.md")),
      bound = vapply(d, function(x) any(same_path(bound, x)), TRUE, USE.NAMES = FALSE),
      stringsAsFactors = FALSE))
}

home_dir <- function() {
  h <- if (.Platform$OS.type == "windows" && nzchar(Sys.getenv("USERPROFILE")))
    Sys.getenv("USERPROFILE") else path.expand("~")
  norm_path(h)
}

# Places to jump to: home, Documents, Dropbox, the drives on Windows, and
# the folders that already hold projects. Not Desktop or Downloads: on macOS
# reading them makes the system ask for permission, and the app waits.
folder_shortcuts <- function(bound = character()) {
  h <- home_dir()
  cand <- c(stats::setNames(h, "\u5bb6\u76ee\u9304"),
            stats::setNames(file.path(h, "Documents"), "\u6587\u4ef6"),
            stats::setNames(file.path(h, "Dropbox"), "Dropbox"))
  cs <- file.path(h, "Library", "CloudStorage")
  if (dir.exists(cs)) {
    db <- list.dirs(cs, recursive = FALSE)
    db <- db[grepl("^Dropbox", basename(db))]
    if (length(db)) cand <- c(cand, stats::setNames(db[1], "Dropbox"))
  }
  if (.Platform$OS.type == "windows") {
    drv <- paste0(LETTERS[3:26], ":/")
    drv <- drv[dir.exists(drv)]
    cand <- c(cand, stats::setNames(drv, sub("/$", "", drv)))
  }
  up <- unique(norm_path(dirname(bound)))
  up <- utils::head(up[dir.exists(up)], 5)
  if (length(up)) cand <- c(cand, stats::setNames(up, paste0("\u5c08\u6848\u6240\u5728\uff1a", basename(up))))
  cand <- cand[dir.exists(cand)]
  cand <- stats::setNames(norm_path(cand), names(cand))
  cand[!duplicated(tolower(cand))]
}

# ---- small pieces of page ----------------------------------------------------

# A button that copies text; it never opens the card it sits on
copy_button <- function(text, label = "\u8907\u88fd") {
  htmltools::tags$button(type = "button", class = "btn btn-sm th-copy",
    title = "\u8907\u88fd\u8def\u5f91", `data-copy` = text,
    onclick = "event.stopPropagation(); thCopy(this);",
    onkeydown = "event.stopPropagation();", label)
}

# A path, shown whole, with a copy button
path_line <- function(path) {
  htmltools::div(class = "th-path",
    htmltools::tags$code(path), copy_button(path))
}

# The "choose a folder" button next to a text box
pick_button <- function(target, title = "") {
  htmltools::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary th-pick",
    `data-target` = target, `data-title` = title,
    "\u9078\u8cc7\u6599\u593e\u2026")
}

# A text box for a path, with the picker button beside it
path_input <- function(id, label, placeholder = "", title = "") {
  htmltools::div(class = "th-pathinput",
    shiny::textInput(id, label, width = "100%", placeholder = placeholder),
    pick_button(id, title))
}

folder_js <- "
(function(){
  window.thCopy = function(btn){
    var text = btn.getAttribute('data-copy') || '';
    var done = function(){
      var old = btn.textContent; btn.textContent = '\\u5df2\\u8907\\u88fd';
      setTimeout(function(){ btn.textContent = old; }, 1500);
    };
    var fallback = function(){
      var t = document.createElement('textarea'); t.value = text;
      t.style.position = 'fixed'; t.style.opacity = '0';
      document.body.appendChild(t); t.select();
      try { document.execCommand('copy'); done(); } catch (e) {}
      document.body.removeChild(t);
    };
    if (navigator.clipboard && window.isSecureContext)
      navigator.clipboard.writeText(text).then(done, fallback);
    else fallback();
  };
  $(document).on('click', '.th-pick', function(){
    var id = this.getAttribute('data-target');
    var box = document.getElementById(id);
    Shiny.setInputValue('pick_open', {target: id, title: this.getAttribute('data-title') || '',
      start: box ? box.value : '', n: Math.random()}, {priority: 'event'});
  });
  $(document).on('click', '.th-pick-dir', function(){
    Shiny.setInputValue('pick_go', {path: this.getAttribute('data-path'), n: Math.random()}, {priority: 'event'});
  });
  $(document).on('keydown', '#pick_typed', function(e){
    if (e.key === 'Enter') { e.preventDefault();
      Shiny.setInputValue('pick_go', {path: this.value, n: Math.random()}, {priority: 'event'}); }
  });
  $(document).on('click', '.th-manage-act', function(){
    window.thCardAct(this.getAttribute('data-name'), this.getAttribute('data-act'));
  });
  window.thCardAct = function(name, act){
    Shiny.setInputValue('card_act', {name: name, act: act, n: Math.random()}, {priority: 'event'});
  };
})();
"

# ---- the picker dialog -------------------------------------------------------

# open_picker(start, title, on_ok) shows the dialog; on_ok(path) runs when
# the user chooses a folder.
folder_server <- function(input, output, session, bound_paths) {
  ok <- local_request(session$request)
  pick <- shiny::reactiveValues(path = NULL, on_ok = NULL, last = NULL)

  open_picker <- function(start = "", title = "", on_ok) {
    if (!ok) return(notify("\u53ea\u80fd\u5f9e\u9019\u53f0\u96fb\u8166\u64cd\u4f5c\u3002", "error"))
    start <- trimws(start %||% "")
    start <- if (nzchar(start) && dir.exists(path.expand(start))) start
             else if (!is.null(pick$last) && dir.exists(pick$last)) pick$last
             else { b <- bound_paths(); if (length(b)) dirname(b[1]) else home_dir() }
    pick$path <- norm_path(start)
    pick$on_ok <- on_ok
    shiny::showModal(shiny::modalDialog(
      title = if (nzchar(title)) title else "\u9078\u4e00\u500b\u8cc7\u6599\u593e",
      size = "l", easyClose = TRUE,
      shiny::uiOutput("pick_body"),
      footer = htmltools::tagList(
        shiny::modalButton("\u53d6\u6d88"),
        kitDesign::kit_button("pick_ok", "\u9078\u9019\u500b\u8cc7\u6599\u593e", kind = "primary"))))
  }

  shiny::observeEvent(input$pick_open, {
    x <- input$pick_open
    id <- x$target
    open_picker(x$start, x$title, function(path) shiny::updateTextInput(session, id, value = path))
  })

  shiny::observeEvent(input$pick_go, {
    p <- trimws(input$pick_go$path %||% "")
    if (!nzchar(p)) return()
    if (!dir.exists(path.expand(p))) return(notify("\u627e\u4e0d\u5230\u9019\u500b\u8cc7\u6599\u593e\u3002", "warning"))
    pick$path <- norm_path(p)
  })

  output$pick_body <- shiny::renderUI({
    shiny::req(pick$path)
    b <- bound_paths()
    l <- folder_listing(pick$path, b)
    sc <- folder_shortcuts(b)
    dir_row <- function(i) {
      r <- l$dirs[i, ]
      htmltools::tags$button(type = "button", class = "th-pick-dir", `data-path` = r$path,
        htmltools::span(class = "th-pick-name", paste0("\U0001F4C1 ", r$name)),
        if (r$bound) htmltools::span(class = "th-pick-tag", "\u5df2\u5728\u6e05\u55ae")
        else if (r$project) htmltools::span(class = "th-pick-tag", "mentor \u5c08\u6848"))
    }
    htmltools::tagList(
      htmltools::div(class = "th-pick-short",
        lapply(seq_along(sc), function(i) htmltools::tags$button(type = "button",
          class = "btn btn-sm th-pick-dir th-pick-jump", `data-path` = sc[[i]], names(sc)[i]))),
      htmltools::div(class = "th-pick-here",
        htmltools::span(class = "kit-hint", "\u73fe\u5728\u5728\uff1a"),
        path_line(l$path)),
      if (!is.na(l$parent)) htmltools::tags$button(type = "button",
        class = "th-pick-dir th-pick-up", `data-path` = l$parent, "\u2b06 \u4e0a\u4e00\u5c64"),
      htmltools::div(class = "th-pick-list",
        if (!nrow(l$dirs)) htmltools::p(class = "kit-hint", "\u9019\u4e00\u5c64\u6c92\u6709\u5b50\u8cc7\u6599\u593e\u3002")
        else lapply(seq_len(nrow(l$dirs)), dir_row),
        if (l$more) htmltools::p(class = "kit-hint", "\u8cc7\u6599\u593e\u592a\u591a\uff0c\u53ea\u5217\u51fa\u524d 500 \u500b\u3002")),
      htmltools::div(class = "th-pick-typed",
        shiny::textInput("pick_typed", "\u6216\u8cbc\u4e0a\u8def\u5f91\uff0c\u6309 Enter \u524d\u5f80",
                         width = "100%", placeholder = "/path/to/folder")))
  })

  shiny::observeEvent(input$pick_ok, {
    shiny::req(pick$path)
    p <- pick$path
    f <- pick$on_ok
    pick$last <- p
    shiny::removeModal()
    if (is.function(f)) f(p)
  })

  open_picker
}
