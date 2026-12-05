#' Run treehouse
#'
#' Opens the local dashboard. It reads the registered project folders and
#' refreshes when their files change. It never writes into a project
#' itself; in the chat tab, Claude Code does.
#' @param poll_ms How often to check the files, in milliseconds.
#' @param launch.browser Passed to [shiny::runApp()].
#' @param port Port, or NULL for a random one.
#' @export
run_app <- function(poll_ms = 5000, launch.browser = interactive(),
                    port = NULL) {
  if (!is.null(port) && !port_free(port))
    stop("Port ", port, " is in use: treehouse may already be running at http://127.0.0.1:",
         port, call. = FALSE)
  # only this computer can connect
  shiny::runApp(treehouse_app(poll_ms), launch.browser = launch.browser,
                port = port, host = "127.0.0.1")
}

#' The treehouse Shiny app object
#' @inheritParams run_app
#' @export
treehouse_app <- function(poll_ms = 5000) {
  shiny::shinyApp(app_ui, app_server(poll_ms))
}

# One poller for the whole app, shared by every open browser tab: the files
# are checked once per interval however many tabs are open. Errors (a
# registry being written, a folder on a disconnected drive) never stop it.
make_shared_poll <- function(poll_ms) {
  shiny::reactivePoll(poll_ms, NULL, checkFunc = poll_signature,
                      valueFunc = load_all_projects)
}

# app-wide state shared by all browser tabs
th_state <- new.env(parent = emptyenv())
th_state$sessions <- 0L
th_state$cache <- list()       # path -> list(sig, day, project)
th_state$last_sig <- ""
th_state$last_check <- Sys.time() - 3600
th_state$visible <- new.env(parent = emptyenv())   # session token -> in front
# checks derived from a project's files, kept by (step, path, files
# signature): computed once for all browser tabs, and not again when only
# another project or the busy flag changed
th_state$memo <- kitDesign::kit_memo(max_mb = 64)

# compute(), or the value kept for this project's files; `extra` adds what
# else the value depends on (the manuscript version, for example)
project_memo <- function(p, step, compute, extra = NULL) {
  sig <- p$sig %||% ""
  if (!nzchar(sig)) return(compute())
  # the signature lists every file, longer than a key may be: keep its hash
  th_state$memo$get(c(step, p$path, rlang::hash(sig), extra), compute)
}

# a project is "being written" while one of its files changed in the last
# quiet_secs seconds: Claude is in the middle of a turn
quiet_secs <- 15

poll_signature <- function() {
  # with no browser tab in front, check every 30 seconds instead
  if ((th_state$sessions == 0L || !any_visible()) &&
      difftime(Sys.time(), th_state$last_check, units = "secs") < 30)
    return(th_state$last_sig)
  th_state$last_check <- Sys.time()
  sig <- tryCatch({
    reg <- list_projects()
    rf <- registry_path()
    busy <- vapply(reg$path, project_busy, TRUE)
    paste(if (file.exists(rf)) format(file.mtime(rf), "%Y-%m-%d %H:%M:%OS6") else "",
          files_signature(reg$path), paste(busy, collapse = ""), Sys.Date())
  }, error = function(e) paste("error", conditionMessage(e), Sys.time()))
  th_state$last_sig <- sig
  sig
}

project_busy <- function(path) {
  m <- tryCatch(latest_mtime(path), error = function(e) NA)
  !is.na(m) && difftime(Sys.time(), m, units = "secs") < quiet_secs
}

# re-read only the projects whose files changed
load_all_projects <- function() {
  reg <- tryCatch(list_projects(), error = function(e) e)
  if (inherits(reg, "error")) {
    return(structure(list(), registry_error = conditionMessage(reg)))
  }
  ps <- lapply(seq_len(nrow(reg)), function(i) {
    path <- reg$path[i]
    sig <- tryCatch(files_signature(path), error = function(e) "")
    hit <- th_state$cache[[path]]
    p <- if (!is.null(hit) && nzchar(sig) && identical(hit$sig, sig) &&
             identical(hit$day, Sys.Date())) hit$project else {
      q <- tryCatch(read_project(path),
                    error = function(e) list(path = path, state = "error",
                                             error = conditionMessage(e)))
      if (identical(q$state, "ok"))
        q$figures <- tryCatch(trace_figures(path), error = function(e) NULL)
      th_state$cache[[path]] <- list(sig = sig, day = Sys.Date(), project = q)
      q
    }
    p$name <- reg$name[i]
    p$sig <- sig
    p$busy <- project_busy(path)
    p
  })
  names(ps) <- reg$name
  ps
}

project_tabs <- c(start = "\u958b\u59cb", p1 = "\u7b2c 1 \u671f \u63a2\u7d22",
                  p2 = "\u7b2c 2 \u671f \u5f62\u6210", p3 = "\u7b2c 3 \u671f \u4fee\u8a02",
                  notes = "\u610f\u898b", log = "\u7d00\u9304\u8207\u539f\u59cb\u6a94")
# LaTeX is drawn by the MathJax that the mathjaxr package ships, so
# nothing is fetched from the internet. Without it the TeX shows as written.
# diffobj and commonmark: kitDesign's line diff and chat markdown need them,
# but kitDesign only suggests them, so treehouse imports them to have them
# installed.
#' @importFrom mathjaxr preview_rd
#' @importFrom diffobj ses_dat
#' @importFrom commonmark markdown_html
#' @noRd
math_head <- function() {
  dir <- system.file("doc", "mathjax", package = "mathjaxr")
  if (!nzchar(dir) || !file.exists(file.path(dir, "tex-chtml.js"))) return(NULL)
  shiny::addResourcePath("th-mathjax", dir)
  htmltools::tagList(
    htmltools::tags$script(htmltools::HTML(math_js)),
    htmltools::tags$script(src = "th-mathjax/tex-chtml.js", id = "MathJax-script", async = NA))
}

math_js <- "
// the speech and braille parts are not shipped with mathjaxr; keep them off
window.MathJax = { tex: { inlineMath: [['\\\\(', '\\\\)']], displayMath: [['\\\\[', '\\\\]']], tags: 'ams' },
  options: { processHtmlClass: 'th-math|kit-math', ignoreHtmlClass: 'tex2jax_ignore|th-chat-user|kit-chat-user|th-raw|kit-diff-body',
    enableSpeech: false, enableBraille: false, enableEnrichment: false, enableExplorer: false,
    a11y: { speech: false, braille: false },
    menuOptions: { settings: { enrich: false, speech: false, braille: false, collapsible: false } } },
  startup: { typeset: false } };
// typeset the formulas of each output Shiny redraws
$(document).on('shiny:value', function(e){
  setTimeout(function(){
    if (window.MathJax && MathJax.typesetPromise) {
      var el = document.getElementById(e.name);
      MathJax.typesetPromise(el ? [el] : undefined).catch(function(){});
    }
  }, 30);
});
"

# tabs of earlier versions, for old addresses and bookmarks
old_tabs <- c(tree = "p1", report = "p1", paper = "p2", export = "p3")

app_ui <- function(request) {
  brand <- treehouse_brand()
  ver <- as.character(utils::packageVersion("treehouse"))
  kitDesign::kit_page(
    "treehouse", "\u8ad6\u6587\u5c08\u6848\u7e3d\u89bd",
    version = ver, brand = brand,
    # fonts come from treehouse itself, so nothing is fetched from the
    # internet: drop the Google Fonts links kitDesign's theme adds
    htmltools::suppressDependencies("Chiron_GoRound_TC", "JetBrains_Mono"),
    font_link(),
    htmltools::tags$style(htmltools::HTML(app_css)),
    htmltools::tags$style(htmltools::HTML(theme_css())),
    htmltools::tags$script(htmltools::HTML(reconnect_js)),
    htmltools::tags$script(htmltools::HTML(folder_js)),
    htmltools::tags$script(htmltools::HTML(flow_js)),
    math_head(),
    htmltools::tags$style(htmltools::HTML(flow_css)),
    htmltools::tags$style(htmltools::HTML(tree_list_css)),
    htmltools::tags$style(htmltools::HTML(manuscript_css)),
    htmltools::tags$style(htmltools::HTML(notes_css)),
    htmltools::tags$style(htmltools::HTML(placement_css)),
    htmltools::tags$script(htmltools::HTML(notes_js)),
    kitDesign::kit_navgroups(list(
      kitDesign::kit_navgroup("\u7e3d\u89bd", c(home = "\u6240\u6709\u5c08\u6848")),
      kitDesign::kit_navgroup("\u9019\u500b\u5c08\u6848", project_tabs)
    ), tabset = "tabs"),
    shiny::conditionalPanel(
      "input.tabs != 'home'",
      kitDesign::kit_scope_bar(
        shiny::selectInput("proj", "\u5c08\u6848", choices = NULL, width = "320px"),
        line = shiny::uiOutput("scope_line", inline = TRUE),
        actions = htmltools::tagList(
          kitDesign::kit_button("open_folder", "\u958b\u555f\u8cc7\u6599\u593e"),
          kitDesign::kit_button("manage", "\u7ba1\u7406"))
      ),
      shiny::uiOutput("next_step"),
      shiny::uiOutput("changes")
    ),
    shiny::tabsetPanel(
      id = "tabs", type = "hidden",
      shiny::tabPanel("\u6240\u6709\u5c08\u6848", value = "home", home_ui()),
      shiny::tabPanel(project_tabs[["start"]], value = "start",
        shiny::uiOutput("layout_note_start"),
        shiny::uiOutput("flow_start"),
        shiny::uiOutput("overview"),
        intake_start_ui(),
        shiny::uiOutput("start_summary")),
      shiny::tabPanel(project_tabs[["p1"]], value = "p1",
        shiny::uiOutput("flow_p1"),
        htmltools::h4("\u5047\u8a2d\u6a39"),
        shiny::uiOutput("outline_note_p1"),
        shiny::uiOutput("legend"),
        shiny::uiOutput("tree_list"),
        # drawn only when opened
        kitDesign::kit_details_row(kitDesign::kit_lazy_detail(
          "\u6a39\u72c0\u5716\uff08\u7e3d\u89bd\uff09", "tree_svg")),
        htmltools::h4(id = "th-report", "\u5831\u544a\u8207\u5716"),
        shiny::uiOutput("report")),
      shiny::tabPanel(project_tabs[["p2"]], value = "p2",
        shiny::uiOutput("flow_p2"),
        htmltools::h4("\u7a3f\u5b50"),
        shiny::uiOutput("outline_note_p2"),
        htmltools::p(class = "kit-hint", "\u5beb\u7a3f\u6642\u8981\u5c0d\u7684\u5716\u548c\u6578\u5b57\uff0c\u5728",
          htmltools::tags$a(href = "#", onclick = "thGoTo('p1', 'th-report'); return false;",
                            "\u7b2c 1 \u671f\u7684\u5831\u544a\u8207\u5716"), "\u3002"),
        shiny::uiOutput("paper_versions"),
        shiny::uiOutput("paper")),
      shiny::tabPanel(project_tabs[["p3"]], value = "p3",
        shiny::uiOutput("flow_p3"),
        htmltools::div(class = "th-return", id = "th-return",
          htmltools::h4("\u4ea4\u56de\u4f60\u6539\u904e\u7684 Word"),
          htmltools::p(class = "kit-hint",
            "\u5728 Word \u88e1\u76f4\u63a5\u6539\uff08\u53ef\u4ee5\u958b\u8ffd\u8e64\u4fee\u8a02\uff09\uff0c\u5b58\u6a94\u5f8c\u5f9e\u9019\u88e1\u4ea4\u56de\u3002treehouse \u628a\u5b83\u5b58\u9032 paper/returned/\uff0c\u8f49\u4e00\u4efd\u6587\u5b57\u7248\uff0c\u518d\u8acb Claude \u5c0d\u7167\u4f75\u56de\u7a3f\u5b50\uff1b\u52d5\u5230\u4e3b\u5f35\u6216\u6578\u5b57\u7684\u5730\u65b9\u6703\u5148\u505c\u4e0b\u4f86\u554f\u4f60\u3002\u4f75\u597d\u4e4b\u5f8c\uff0c\u5728\u4e0b\u9762\u7d44\u4e00\u4efd\u65b0\u7684 Word\u3002"),
          shiny::fileInput("return_docx", NULL, accept = ".docx", width = "420px",
                           buttonLabel = "\u9078 Word \u6a94\u2026", placeholder = "\u9084\u6c92\u9078"),
          shiny::uiOutput("return_result")),
        htmltools::hr(),
        export_ui(),
        htmltools::hr(),
        intake_review_ui()),
      shiny::tabPanel(project_tabs[["notes"]], value = "notes", notes_tab_ui()),
      shiny::tabPanel(project_tabs[["log"]], value = "log",
        shiny::uiOutput("layout_note_log"),
        htmltools::h4("\u7d00\u9304\uff08log.md\uff09"),
        htmltools::p(class = "kit-hint", "\u65b0\u7684\u5728\u4e0a\u9762\u3002\u53ef\u4ee5\u641c\u5c0b\u3002"),
        DT::DTOutput("log_table"),
        kitDesign::kit_details_row(
          kitDesign::kit_lazy_detail("plan.md \u539f\u6587", "plan_raw"),
          kitDesign::kit_lazy_detail("tests.md \u539f\u6587", "tests_raw")))
    ),
    # Claude stays at the side of every page
    chat_ui()
  )
}

home_ui <- function() {
  create <- kitDesign::kit_detail(
    "\u958b\u4e00\u500b\u65b0\u5c08\u6848",
    htmltools::p(class = "kit-hint",
      "\u5728\u4e0a\u5c64\u8cc7\u6599\u593e\u88e1\u5efa\u4e00\u500b\u7a7a\u7684\u65b0\u8cc7\u6599\u593e\u4e26\u7d81\u5b9a\u5b83\u3002\u5efa\u597d\u5f8c\u6703\u76f4\u63a5\u9032\u5230\u9019\u500b\u5c08\u6848\uff0c\u6d41\u7a0b\u5f9e\u300c\u69cb\u60f3\u300d\u958b\u59cb\uff1a\u6309\u300c\u958b\u59cb\u8ac7\u300d\uff0c\u548c Claude \u8ac7\u4f60\u7684\u60f3\u6cd5\u3002"),
    path_input("create_parent", "\u4e0a\u5c64\u8cc7\u6599\u593e", "~/papers",
               "\u65b0\u5c08\u6848\u8981\u653e\u5728\u54ea\u500b\u8cc7\u6599\u593e\u88e1"),
    shiny::textInput("create_name", "\u65b0\u8cc7\u6599\u593e\u540d\u7a31", width = "320px"),
    kitDesign::kit_button("create", "\u5efa\u7acb\u4e26\u7d81\u5b9a", kind = "primary"))
  bind <- kitDesign::kit_detail(
    "\u7d81\u5b9a\u4e00\u500b\u5df2\u7d93\u6709\u7684\u5c08\u6848\u8cc7\u6599\u593e",
    htmltools::p(class = "kit-hint",
      "\u4e00\u500b\u5c08\u6848\u5c0d\u61c9\u4e00\u500b\u8cc7\u6599\u593e\uff0c\u5c31\u662f Claude \u5de5\u4f5c\u7684\u90a3\u500b\u8cc7\u6599\u593e\u3002\u7d81\u5b9a\u4e0d\u6703\u5728\u8cc7\u6599\u593e\u88e1\u52a0\u4efb\u4f55\u6771\u897f\u3002"),
    path_input("new_path", "\u8cc7\u6599\u593e\u8def\u5f91", "/path/to/paper-folder",
               "\u9078\u8981\u7d81\u5b9a\u7684\u5c08\u6848\u8cc7\u6599\u593e"),
    shiny::textInput("new_name", "\u986f\u793a\u540d\u7a31\uff08\u53ef\u4e0d\u586b\uff09", width = "320px"),
    kitDesign::kit_button("add", "\u7d81\u5b9a\u9019\u500b\u8cc7\u6599\u593e"))
  shiny::tagList(
    htmltools::div(class = "th-home-head",
      htmltools::h4("\u6240\u6709\u5c08\u6848"),
      htmltools::tags$button(type = "button", class = "btn btn-primary",
        onclick = "var d=document.querySelector('#th-create details'); if(d){d.open=true; d.scrollIntoView({behavior:'smooth'});}",
        "\uff0b \u958b\u65b0\u5c08\u6848")),
    shiny::uiOutput("cards"),
    htmltools::div(id = "th-create", kitDesign::kit_details_row(create)),
    kitDesign::kit_details_row(bind)
  )
}

# The project's admin actions (rename, relocate, remove) in one dialog,
# opened from the scope bar; the same actions as a card's menu on the home
# page, so they share its handlers.
manage_ui <- function(nm) {
  act <- function(a, label, kind = "secondary")
    htmltools::tags$button(type = "button",
      class = paste0("btn btn-", kind, " th-manage-act"),
      `data-name` = nm, `data-act` = a, label)
  shiny::modalDialog(
    title = paste0("\u7ba1\u7406\uff1a", nm), easyClose = TRUE,
    htmltools::p(class = "kit-hint",
      "\u9019\u88e1\u7684\u52d5\u4f5c\u53ea\u6539 treehouse \u7684\u5c08\u6848\u6e05\u55ae\uff0c\u4e0d\u6703\u52d5\u8cc7\u6599\u593e\u88e1\u7684\u6a94\u6848\u3002"),
    htmltools::div(class = "th-manage-acts",
      act("rename", "\u6539\u540d"),
      act("relocate", "\u8cc7\u6599\u593e\u642c\u5bb6\u4e86"),
      act("remove", "\u5f9e treehouse \u79fb\u9664", "outline-danger")),
    footer = shiny::modalButton("\u95dc\u9589"))
}

# When the connection drops and Shiny cannot resume the old session (the
# server restarted, say after a reboot), wait until the server answers again
# and reload the page; the address keeps the project and tab.
# Whether a tab is in front: kitDesign's kit.js sends input$kit_visible. A
# tab in the background checks every 30 seconds instead of every few
# (kit_tick_ms); Claude's runs, jobs and notices do not depend on this.
# whether any open tab is in front
any_visible <- function() {
  v <- as.list(th_state$visible)
  !length(v) || any(unlist(v))
}

reconnect_js <- "
(function(){
  var timer = null;
  $(document).on('shiny:disconnected', function(){
    if (timer) return;
    timer = setInterval(function(){
      if (window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected && Shiny.shinyapp.isConnected()) {
        clearInterval(timer); timer = null; return;
      }
      fetch(window.location.pathname, {cache: 'no-store'})
        .then(function(r){ if (r.ok) window.location.reload(); })
        .catch(function(){});
    }, 5000);
  });
})();
"

notify <- function(text, type = "message") {
  shiny::showNotification(text, type = type)
}

app_server <- function(poll_ms) {
  shared_projects <- make_shared_poll(poll_ms)
  function(input, output, session) {
    # after a sleep or a dropped connection, reconnect to the same session
    # instead of greying out the page
    session$allowReconnect(TRUE)
    reg_version <- shiny::reactiveVal(0)
    th_state$sessions <- th_state$sessions + 1L
    viewing <- new.env()
    viewing$name <- NULL
    viewing$project <- NULL
    shiny::observe({
      v <- input$kit_visible
      if (!is.null(v)) assign(session$token, isTRUE(v), envir = th_state$visible)
    })
    session$onSessionEnded(function() {
      if (exists(session$token, envir = th_state$visible, inherits = FALSE))
        rm(list = session$token, envir = th_state$visible)
      th_state$sessions <- max(0L, th_state$sessions - 1L)
      if (!is.null(viewing$name)) mark_seen(viewing$name, viewing$project)
    })
    unbind_name <- shiny::reactiveVal(NULL)

    # the address bar keeps the project and tab (?p=...&t=...), so a reload
    # or a bookmark comes back to the same place
    shiny::observe({
      q <- shiny::parseQueryString(shiny::isolate(session$clientData$url_search))
      if (!is.null(q$t) && q$t %in% names(old_tabs)) q$t <- old_tabs[[q$t]]
      if (!is.null(q$t) && q$t %in% c("home", names(project_tabs))) {
        shiny::updateTabsetPanel(session, "tabs", selected = q$t)
        # the address names the tab: do not jump to the current phase
        session$userData$keep_tab <- TRUE
      }
      # the chat used to be a tab; an old address opens the side panel
      if (identical(q$t, "chat")) {
        shiny::updateTabsetPanel(session, "tabs", selected = "start")
        kitDesign::kit_chat_open("chat", TRUE)
      }
      if (!is.null(q$p)) start_proj(q$p)
    }) |> shiny::bindEvent(TRUE, once = TRUE)
    start_proj <- shiny::reactiveVal(NULL)
    shiny::observe({
      shiny::req(input$tabs)
      q <- paste0("?t=", utils::URLencode(input$tabs, reserved = TRUE),
                  if (!is.null(input$proj) && nzchar(input$proj))
                    paste0("&p=", utils::URLencode(input$proj, reserved = TRUE)))
      shiny::updateQueryString(q, mode = "replace")
    })

    projects <- shared_projects
    all_projects <- shiny::reactive({ reg_version(); projects() })

    shiny::observe({
      nm <- names(all_projects())
      sel <- shiny::isolate(input$proj)
      if (is.null(sel) || !nzchar(sel)) sel <- shiny::isolate(start_proj())
      want <- shiny::isolate(start_proj())
      # only the address the page opened with can name a missing project
      first <- length(nm) && !isTRUE(session$userData$start_checked)
      if (length(nm)) session$userData$start_checked <- TRUE
      if (first && !is.null(want) && !want %in% nm) {
        notify(paste0("\u627e\u4e0d\u5230\u5c08\u6848\u300c", want, "\u300d\uff0c\u6539\u986f\u793a\u300c", nm[1], "\u300d\u3002"), "warning")
        start_proj(NULL)
      }
      shiny::updateSelectInput(session, "proj", choices = nm,
        selected = if (!is.null(sel) && sel %in% nm) sel else nm[1])
    })

    # remember what the user saw: when they leave a project (another
    # project, or the home page), that project counts as seen
    shiny::observe({
      tab <- input$tabs; nm <- input$proj
      ps <- shiny::isolate(all_projects())
      now <- if (!is.null(tab) && tab != "home" && !is.null(nm) && nm %in% names(ps)) nm else NULL
      if (!identical(now, viewing$name)) {
        if (!is.null(viewing$name)) mark_seen(viewing$name, viewing$project)
        viewing$name <- now
      }
      viewing$project <- if (!is.null(now)) ps[[now]] else NULL
    })

    output$cards <- shiny::renderUI({
      ps <- all_projects()
      if (!is.null(attr(ps, "registry_error"))) {
        return(kitDesign::kit_callout(warn = TRUE,
          "\u8b80\u4e0d\u5230\u5c08\u6848\u6e05\u55ae\uff08", registry_path(), "\uff09\uff1a",
          attr(ps, "registry_error")))
      }
      if (!length(ps)) {
        return(kitDesign::kit_callout(
          "\u9084\u6c92\u6709\u5c08\u6848\u3002\u5728\u4e0b\u9762\u300c\u7d81\u5b9a\u4e00\u500b\u5c08\u6848\u8cc7\u6599\u593e\u300d\u586b\u5165\u8def\u5f91\uff0c\u6216\u5728 R \u88e1\u57f7\u884c ",
          htmltools::code("treehouse::add_project(\"/path\")"), "\u3002"))
      }
      seen <- read_seen()
      htmltools::div(class = "th-grid",
        lapply(names(ps), function(nm) project_card(ps[[nm]], nm,
          changes_since(ps[[nm]], seen[[nm]]))))
    })

    open_picker <- folder_server(input, output, session,
      function() tryCatch(list_projects()$path, error = function(e) character()))

    # opening a project goes to the tab of the phase it is in now
    go_now <- function(nm) {
      p <- shiny::isolate(all_projects())[[nm]]
      shiny::updateTabsetPanel(session, "tabs", selected = if (is.null(p)) "start" else current_tab(p))
    }
    shiny::observeEvent(input$card_click, {
      shiny::updateSelectInput(session, "proj", selected = input$card_click)
      go_now(input$card_click)
    })
    # so does choosing another project in the selector
    shiny::observeEvent(input$proj, {
      if (isTRUE(session$userData$keep_tab)) {
        session$userData$keep_tab <- FALSE
        return()
      }
      if (!identical(shiny::isolate(input$tabs), "home")) go_now(input$proj)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$add, {
      res <- tryCatch({
        add_project(trimws(input$new_path), trimws(input$new_name))
        "ok"
      }, error = function(e) conditionMessage(e))
      if (identical(res, "ok")) {
        notify("\u5df2\u7d81\u5b9a\u9019\u500b\u8cc7\u6599\u593e\u3002")
        shiny::updateTextInput(session, "new_path", value = "")
        shiny::updateTextInput(session, "new_name", value = "")
        reg_version(reg_version() + 1)
      } else {
        notify(res, "error")
      }
    })

    shiny::observeEvent(input$create, {
      res <- shiny::withProgress(message = "\u5efa\u7acb\u8cc7\u6599\u593e\uff0c\u4e0b\u8f09 apaquarto\u2026", value = 0.5,
        tryCatch(create_project(trimws(input$create_parent), trimws(input$create_name)),
                 error = function(e) structure(conditionMessage(e), class = "th_err")))
      if (inherits(res, "th_err")) return(notify(unclass(res), "error"))
      notify(paste0("\u5df2\u5efa\u7acb\u4e26\u7d81\u5b9a\uff1a", res))
      apa <- attr(res, "apaquarto")
      if (!is.null(apa)) notify(if (apa$ok) apa$message else
        paste0(apa$message, "\u3002\u4e4b\u5f8c\u7d44\u88dd Word \u6642\u53ef\u4ee5\u518d\u4e0b\u8f09\u3002"), if (apa$ok) "message" else "warning")
      nm <- trimws(input$create_name)
      shiny::updateTextInput(session, "create_name", value = "")
      # go straight to the new project, where the flow starts with the idea
      start_proj(nm)
      reg_version(reg_version() + 1)
      shiny::updateSelectInput(session, "proj", selected = nm)
      shiny::updateTabsetPanel(session, "tabs", selected = "start")
    })

    shiny::observeEvent(input$open_folder, {
      p <- cur()
      if (!dir.exists(p$path)) return(notify("\u627e\u4e0d\u5230\u9019\u500b\u8cc7\u6599\u593e\u3002", "error"))
      tryCatch(open_folder(p$path), error = function(e) notify(conditionMessage(e), "error"))
    })

    do_rename <- function(old, new) {
      new <- trimws(new %||% "")
      res <- tryCatch({ rename_project(old, new); "ok" },
                      error = function(e) conditionMessage(e))
      if (!identical(res, "ok")) { notify(res, "error"); return(FALSE) }
      s <- read_seen()
      if (!is.null(s[[old]])) {
        s[[new]] <- s[[old]]; s[[old]] <- NULL
        tryCatch(write_atomic(yaml::as.yaml(s), seen_path()), error = function(e) NULL)
      }
      if (identical(viewing$name, old)) viewing$name <- new
      was <- identical(input$proj, old)
      if (was) start_proj(new)
      reg_version(reg_version() + 1)
      if (was) shiny::updateSelectInput(session, "proj", selected = new)
      notify("\u5df2\u6539\u540d\u3002")
      TRUE
    }
    do_relocate <- function(name, path) {
      res <- tryCatch({ relocate_project(name, trimws(path)); "ok" },
                      error = function(e) conditionMessage(e))
      if (!identical(res, "ok")) { notify(res, "error"); return(FALSE) }
      reg_version(reg_version() + 1)
      notify(paste0("\u5df2\u6307\u5b9a\u65b0\u4f4d\u7f6e\uff1a", norm_path(path)))
      TRUE
    }
    ask_unbind <- function(nm) {
      unbind_name(nm)
      shiny::showModal(shiny::modalDialog(
        title = "\u5f9e\u6e05\u55ae\u79fb\u9664",
        paste0("\u8981\u628a\u300c", nm, "\u300d\u5f9e treehouse \u7684\u6e05\u55ae\u79fb\u9664\u55ce\uff1f",
               "\u8cc7\u6599\u593e\u548c\u88e1\u9762\u7684\u6a94\u6848\u90fd\u4e0d\u6703\u52d5\uff0c\u4e4b\u5f8c\u53ef\u4ee5\u518d\u7d81\u5b9a\u56de\u4f86\u3002"),
        footer = htmltools::tagList(
          shiny::modalButton("\u53d6\u6d88"),
          kitDesign::kit_button("unbind_ok", "\u79fb\u9664", kind = "danger"))))
    }


    # the menu on a project card
    card_target <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$manage, {
      shiny::req(input$proj)
      shiny::showModal(manage_ui(input$proj))
    })
    shiny::observeEvent(input$card_act, {
      nm <- input$card_act$name; act <- input$card_act$act
      ps <- shiny::isolate(all_projects())
      if (!nm %in% names(ps)) return()
      card_target(nm)
      if (identical(act, "rename")) {
        shiny::showModal(shiny::modalDialog(
          title = paste0("\u6539\u540d\uff1a", nm), easyClose = TRUE,
          shiny::textInput("card_rename_to", "\u65b0\u540d\u7a31", nm, width = "100%"),
          htmltools::p(class = "kit-hint", "\u53ea\u6539 treehouse \u88e1\u7684\u540d\u7a31\uff0c\u8cc7\u6599\u593e\u4e0d\u6703\u6539\u540d\u3002"),
          footer = htmltools::tagList(shiny::modalButton("\u53d6\u6d88"),
            kitDesign::kit_button("card_rename_ok", "\u6539\u540d", kind = "primary"))))
      } else if (identical(act, "relocate")) {
        open_picker(dirname(ps[[nm]]$path), paste0("\u300c", nm, "\u300d\u7684\u8cc7\u6599\u593e\u642c\u5230\u54ea\u88e1\u4e86"),
                    function(path) do_relocate(nm, path))
      } else if (identical(act, "open")) {
        p <- ps[[nm]]
        if (!dir.exists(p$path)) return(notify("\u627e\u4e0d\u5230\u9019\u500b\u8cc7\u6599\u593e\u3002", "error"))
        tryCatch(open_folder(p$path), error = function(e) notify(conditionMessage(e), "error"))
      } else if (identical(act, "remove")) {
        ask_unbind(nm)
      }
    })
    shiny::observeEvent(input$card_rename_ok, {
      nm <- card_target(); shiny::req(nm)
      if (do_rename(nm, input$card_rename_to)) shiny::removeModal()
    })


    cur <- shiny::reactive({
      ps <- all_projects()
      shiny::req(input$proj, input$proj %in% names(ps))
      ps[[input$proj]]
    })
    ok_cur <- shiny::reactive({ p <- cur(); shiny::req(p$state == "ok"); p })
    jobs_loop()
    chat_server(input, output, session, cur)
    export_server(input, output, session, cur)
    notes_server(input, output, session, cur, notify)
    placement_server(input, cur, notify)

    output$scope_line <- shiny::renderUI({
      p <- cur()
      if (p$state != "ok") return(htmltools::span(class = "kit-scopebar-todo", project_state_text(p), " ",
        htmltools::tags$code(class = "th-folder", p$path), copy_button(p$path)))
      ph <- p$plan$phase
      htmltools::span("\u76ee\u524d\uff1a", htmltools::strong(p$title %||% p$name), " \u00b7 ",
                      phase_label(ph$number),
                      if (!is.na(ph$day)) sprintf(" \u00b7 \u7b2c %d \u5929", ph$day),
                      " \u00b7 ", htmltools::tags$code(class = "th-folder", p$path), copy_button(p$path),
                      if (isTRUE(p$busy)) htmltools::span(class = "th-busy", " \u00b7 Claude \u6b63\u5728\u5beb\u2026"))
    })

    shiny::observeEvent(input$unbind_ok, {
      nm <- unbind_name()
      shiny::removeModal()
      res <- tryCatch({ remove_project(nm); "ok" }, error = function(e) conditionMessage(e))
      if (!identical(res, "ok")) return(notify(res, "error"))
      if (identical(viewing$name, nm)) viewing$name <- NULL
      reg_version(reg_version() + 1)
      notify(paste0("\u5df2\u5f9e\u6e05\u55ae\u79fb\u9664\u300c", nm, "\u300d\u3002\u8cc7\u6599\u593e\u9084\u5728\u3002"))
      shiny::updateTabsetPanel(session, "tabs", selected = "home")
    })

    output$overview <- shiny::renderUI({
      p <- cur()
      if (p$state != "ok") {
        return(kitDesign::kit_status(if (p$state == "not started") "idle" else "warning",
                                     project_state_text(p)))
      }
      project_overview(p)
    })

    # the three phases, each step with a button that asks Claude to do it
    # how each step's last run went, looked at every two seconds; the steps
    # are drawn again only when that changes
    step_state <- shiny::reactiveVal(NULL)
    shiny::observe({
      shiny::invalidateLater(kitDesign::kit_tick_ms(2000))
      p <- cur(); shiny::req(p$state %in% c("ok", "not started"))
      if (identical(p$state, "ok")) chat_check(p$path)
      step_state(tryCatch(list(runs = step_runs(p),
        auto = if (identical(p$state, "ok")) auto_get(chat_dir(p$path))),
        error = function(e) NULL))
    })
    flow_out <- function(phases) shiny::renderUI({
      p <- cur(); shiny::req(p$state %in% c("ok", "not started"))
      st <- step_state()
      flow_ui(p, phases, st$runs, st$auto)
    })
    shiny::observeEvent(input$auto_toggle, {
      # it sends turns on its own, so only from this computer, like the chat
      if (!local_request(session$request))
        return(notify("\u5c0d\u8a71\u53ea\u80fd\u5f9e\u672c\u6a5f\u958b\u3002", "error"))
      p <- cur(); shiny::req(p$state == "ok")
      auto_set(p$path, isTRUE(input$auto_toggle$on))
      step_state(list(runs = step_runs(p), auto = auto_get(chat_dir(p$path))))
    })
    # rigor and skipping write plan.md and log.md: from this computer only,
    # and not while Claude may be writing them
    project_write_ok <- function(p) {
      if (!local_request(session$request)) {
        notify("\u53ea\u80fd\u5f9e\u672c\u6a5f\u6539\u3002", "error"); return(FALSE)
      }
      if (chat_running(chat_dir(p$path))) {
        notify("Claude \u6b63\u5728\u505a\u4e8b\uff0c\u7b49\u5b83\u505a\u5b8c\u518d\u6539\u3002", "warning"); return(FALSE)
      }
      TRUE
    }
    shiny::observeEvent(input$rigor_set, {
      p <- cur(); shiny::req(p$state == "ok")
      if (!project_write_ok(p)) return()
      r <- tryCatch(rigor_set(p$path, input$rigor_set$level), error = function(e) e)
      if (inherits(r, "error")) notify(conditionMessage(r), "error")
      else if (isTRUE(r)) notify(paste0("\u56b4\u683c\u5ea6\u6539\u6210\u300c",
        rigor_labels[[input$rigor_set$level]], "\u300d\uff0c\u5beb\u9032 plan.md \u548c log.md\u3002"))
    })
    skip_target <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$step_skip, {
      p <- cur(); shiny::req(p$state == "ok")
      if (!project_write_ok(p)) return()
      id <- input$step_skip$id
      if (isTRUE(input$step_skip$undo)) {
        r <- tryCatch(step_skip(p$path, id, undo = TRUE), error = function(e) e)
        if (inherits(r, "error")) notify(conditionMessage(r), "error")
        return()
      }
      s <- flow_steps(p); i <- match(id, s$id); shiny::req(!is.na(i))
      skip_target(id)
      shiny::showModal(shiny::modalDialog(
        title = paste0("\u8df3\u904e\uff1a", s$label[i]), easyClose = TRUE,
        shiny::textInput("skip_reason", "\u70ba\u4ec0\u9ebc\u8df3\u904e\uff08\u4e00\u53e5\uff09", "", width = "100%"),
        htmltools::p(class = "kit-hint",
          "\u6703\u5beb\u9032 log.md\uff08SKIP\uff09\uff0c\u4e4b\u5f8c\u53ef\u4ee5\u6309\u300c\u6062\u5fa9\u300d\u6539\u56de\u4f86\u3002"),
        footer = htmltools::tagList(shiny::modalButton("\u53d6\u6d88"),
          kitDesign::kit_button("skip_ok", "\u8df3\u904e", kind = "primary"))))
    })
    shiny::observeEvent(input$skip_ok, {
      p <- cur(); shiny::req(p$state == "ok", skip_target())
      if (!project_write_ok(p)) return()
      r <- tryCatch(step_skip(p$path, skip_target(), input$skip_reason %||% ""), error = function(e) e)
      if (inherits(r, "error")) return(notify(conditionMessage(r), "error"))
      skip_target(NULL)
      shiny::removeModal()
    })
    output$flow_start <- flow_out(0)
    output$flow_p1 <- flow_out(1)
    output$flow_p2 <- flow_out(2)
    output$flow_p3 <- flow_out(3:4)
    # the tab of the current phase is marked in the tab bar
    shiny::observe({
      p <- cur()
      session$sendCustomMessage("th_now", if (is.null(p)) "" else current_tab(p))
    })
    shiny::observeEvent(input$tabs_go, shiny::updateTabsetPanel(session, "tabs", selected = input$tabs_go))

    output$next_step <- shiny::renderUI({
      p <- cur(); shiny::req(p$state == "ok")
      if (is.na(p$next_action %||% NA)) return(NULL)
      htmltools::div(class = "th-nextstep", htmltools::tags$b("\u4e0b\u4e00\u6b65"), p$next_action)
    })

    output$changes <- shiny::renderUI({
      p <- cur(); shiny::req(p$state == "ok")
      ch <- changes_since(p, read_seen()[[input$proj]])
      if (is.null(ch)) return(NULL)
      kitDesign::kit_callout(
        htmltools::strong(paste0("\u4e0a\u6b21\u770b\u4e4b\u5f8c\uff08", ch$since, "\uff09")),
        htmltools::tags$ul(
          if (ch$new_log) htmltools::tags$li(sprintf("\u7d00\u9304\u591a\u4e86 %d \u884c", ch$new_log)),
          if (length(ch$leaf_moves)) htmltools::tags$li(paste0("\u8449\u5b50\uff1a", paste(ch$leaf_moves, collapse = "\u3001"))),
          if (length(ch$added)) htmltools::tags$li(paste0("\u65b0\u8449\u5b50\uff1a", paste(ch$added, collapse = "\u3001"))),
          if (ch$next_changed) htmltools::tags$li("\u4e0b\u4e00\u6b65\u6539\u4e86")))
    })

    output$legend <- shiny::renderUI({
      cols <- leaf_state_colors()
      htmltools::div(class = "th-legend",
        lapply(setdiff(names(cols), "unknown"), function(s)
          htmltools::span(htmltools::tags$i(style = paste0("border-color:", cols[[s]], ";background:transparent")),
                          leaf_state_label[[s]])),
        htmltools::span(htmltools::strong("\u7c97\u6846"), "\uff1a\u95dc\u9375\u8449\u5b50\uff08KILL\uff0c\u5931\u6557\u5c31\u505c\uff09"))
    })

    # the draft's headings against the tree: read when files change
    outline_now <- shiny::reactive({
      p <- ok_cur()
      project_memo(p, "outline", function() tryCatch(outline_check(p), error = function(e) NULL))
    })
    outline_out <- function() shiny::renderUI({
      p <- ok_cur()
      outline_ui(outline_now(), busy = isTRUE(p$busy))
    })
    output$outline_note_p1 <- outline_out()
    output$outline_note_p2 <- outline_out()
    output$tree_list <- shiny::renderUI(tree_list_ui(ok_cur(), outline_now()))
    output$tree_svg <- shiny::renderUI(
      htmltools::div(class = "th-tree th-tree-svg", tree_svg(ok_cur())))

    # files kept where treehouse does not look; checked when the project's
    # files change, not on every poll
    layout_now <- shiny::reactive({
      p <- ok_cur()
      project_memo(p, "layout", function() tryCatch(layout_check(p$path), error = function(e) NULL))
    })
    layout_out <- function() shiny::renderUI({
      p <- ok_cur()
      layout_ui(layout_now(), busy = isTRUE(p$busy))
    })
    output$layout_note_log <- layout_out()
    output$layout_note_start <- layout_out()

    output$log_table <- DT::renderDT({
      p <- ok_cur()
      # log.md is appended in time order, so within a day the later line is newer
      lg <- p$log[order(p$log$date, seq_len(nrow(p$log)), decreasing = TRUE), , drop = FALSE]
      log_dt(lg, search = TRUE, page_length = 25L)
    })

    # what the report page reads from the files, once per change of them
    report_data <- shiny::reactive({
      p <- ok_cur()
      project_memo(p, "report", function() {
        root <- report_root(p$path)
        mdf <- file.path(root, c("derived.md", "CHECKS.md"))
        list(files = list.files(file.path(p$path, "report"), recursive = TRUE),
             ptab = paper_tables(p$path), rtab = report_tables(p$path),
             rel = sub(paste0("^", normalizePath(file.path(p$path, "report"), mustWork = FALSE), "/?"), "",
                       normalizePath(root, mustWork = FALSE)),
             mdf = mdf[file.exists(mdf)], cards = object_cards(p$path),
             labels = paper_labels(p$path), eqs = paper_equations(p$path),
             blocks = paper_code_blocks(p$path), place = read_placement(p$path))
      })
    })
    # a report table is read and sent only when its detail is opened
    # (outputs are added as the report page needs them, from its renderUI,
    # so nothing is computed while the page is not shown)
    report_csv_id <- function(i) paste0("th_rtab_", i)
    report_csv_n <- 0L
    report_csv_outputs <- function(n) {
      if (n <= report_csv_n) return(invisible())
      lapply(seq.int(report_csv_n + 1L, n), function(i) {
        output[[report_csv_id(i)]] <- shiny::renderUI({
          p <- ok_cur(); rtab <- report_data()$rtab
          shiny::req(i <= length(rtab))
          htmltools::div(class = "th-csv", csv_table(file.path(p$path, "report", rtab[i])))
        })
      })
      report_csv_n <<- n
    }

    output$report <- shiny::renderUI({
      p <- ok_cur()
      fig <- p$figures %||% trace_figures(p$path)
      rd <- report_data()
      files <- rd$files; ptab <- rd$ptab; rtab <- rd$rtab; rel <- rd$rel; mdf <- rd$mdf
      cards <- rd$cards; labels <- rd$labels; eqs <- rd$eqs; blocks <- rd$blocks
      card_labels <- vapply(cards, function(c) c$label, "")
      report_csv_outputs(length(rtab))
      # a draft table with a card is shown once, by its card
      ptab <- Filter(function(t) !(nzchar(t$label) && t$label %in% card_labels), ptab)
      kind_cards <- function(k) Filter(function(c) c$kind == k, cards)
      fig_cards <- kind_cards("figure")
      fig_card <- function(stem) Filter(function(c) c$label == stem, fig_cards)[1][[1]]
      # where the author wants each object, and where the draft has it now
      place <- rd$place
      fig_keys <- vapply(fig$stem, function(st) figure_key(labels, st), "")
      now <- paper_placement(p$path, c(fig_keys, vapply(ptab, function(t) t$label, ""),
        card_labels, eqs$label, blocks$label))
      # an object without a label cannot be placed: say how to give it one
      pick_ui <- function(key, kind = NULL) if (!is.null(key) && nzchar(key))
        placement_ui(key, place[key] %||% NA, now[key] %||% NA) else if (!is.null(kind)) no_label_ui(kind)
      htmltools::tagList(
        htmltools::p(class = "kit-hint",
          "\u6bcf\u500b\u7269\u4ef6\u7684\u6a19\u984c\u3001\u8aaa\u660e\uff08note\uff09\u548c\u639b\u5728\u54ea\u7247\u8449\u5b50\uff0c\u5beb\u5728 ",
          htmltools::code("report/objects/<\u6a19\u7c64>.md"),
          "\uff1b\u516c\u5f0f\u63a8\u5c0e\u3001\u6f14\u7b97\u6cd5\u548c\u7a0b\u5f0f\u7247\u6bb5\u4e5f\u5beb\u5728\u90a3\u88e1\u3002\u7a3f\u5b50\u88e1\u7684 apa-note \u4e5f\u6703\u986f\u793a\u3002"),
        htmltools::h4("\u5716"),
        htmltools::p(class = "kit-hint",
          "\u8cc7\u6599\u5716\u8981\u6709\u8cc7\u6599\u6a94\u548c\u756b\u5716\u7a0b\u5f0f\uff1b\u6d41\u7a0b\u5716\u8981\u6709\u53ef\u7de8\u8f2f\u7684\u539f\u59cb\u6a94\uff08.pptx\u3001Mermaid \u6216 DiagrammeR\uff09\u3002"),
        if (!nrow(fig)) htmltools::p(class = "kit-hint", "\u9084\u6c92\u6709\u5716\u3002") else
          # figures that cannot be traced come first
          lapply(order(fig$ok), function(i) figure_block(p$path, fig[i, ],
            card = fig_card(fig$stem[i]), paper = paper_label_for(labels, fig$stem[i]),
            place = pick_ui(fig_keys[[i]]))),
        htmltools::h4("\u8868"),
        if (!length(ptab) && !length(kind_cards("table")))
          htmltools::p(class = "kit-hint", "\u7a3f\u5b50\u88e1\u9084\u6c92\u6709\u8868\uff08\u7b2c 2 \u671f\u5beb\u5728 paper/figures-tables.qmd\uff09\u3002"),
        lapply(ptab, function(t) {
          pl <- if (nzchar(t$label)) paper_label_for(labels, t$label)
          cap <- if (nzchar(t$caption)) t$caption else pl$caption %||% NA
          note <- if (nzchar(t$note)) t$note else pl$note %||% NA
          htmltools::div(class = "th-ptable",
            object_title(if (nzchar(t$label)) t$label else t$file, cap),
            pick_ui(t$label, "table"),
            kitDesign::kit_safe_markdown(t$md),
            object_note(note, missing = TRUE))
        }),
        lapply(kind_cards("table"), function(c) object_block(p$path, c, pick_ui(c$label))),
        lapply(c("equation", "algorithm", "code"), function(k) {
          ks <- kind_cards(k)
          # draft formulas that have no card of their own
          loose <- if (k == "equation") eqs[!(nzchar(eqs$label) & eqs$label %in% vapply(ks, function(c) c$label, "")), , drop = FALSE]
          # code and algorithms the draft shows that have no card
          lb <- blocks[blocks$kind == k & !(nzchar(blocks$label) & blocks$label %in% card_labels), , drop = FALSE]
          htmltools::tagList(htmltools::h4(object_labels[[k]]),
            if (k == "equation") htmltools::p(class = "kit-hint",
              "\u516c\u5f0f\u8981\u8aaa\u660e\u6bcf\u500b\u7b26\u865f\u7684\u610f\u601d\uff1a\u5beb\u5728\u5361\u7247\u7684 ",
              htmltools::code("symbols:"), "\uff08\u4e00\u884c\u4e00\u500b\uff0c", htmltools::code("\\theta_j: \u53d7\u8a66\u8005 j \u7684\u80fd\u529b"), "\uff09\u3002"),
            if (!length(ks) && !(k == "equation" && nrow(loose)) && !nrow(lb)) htmltools::p(class = "kit-hint", "\u9084\u6c92\u6709\u3002")
            else lapply(ks[order(vapply(ks, function(c) c$ok, TRUE))], function(c) object_block(p$path, c, pick_ui(c$label))),
            if (k == "equation" && nrow(loose)) lapply(seq_len(nrow(loose)), function(i) equation_block(loose[i, ], pick_ui(loose$label[i]))),
            lapply(seq_len(nrow(lb)), function(i) code_block_ui(lb[i, ], pick_ui(lb$label[i], k))))
        }),
        htmltools::h4("\u5831\u544a"),
        if (nzchar(rel)) htmltools::p(class = "kit-hint", "\u986f\u793a\u6700\u65b0\u7684\u7248\u672c\uff1a", htmltools::code(paste0("report/", rel, "/"))),
        if (!length(mdf) && !length(rtab)) htmltools::p(class = "kit-hint", "report/ \u88e1\u9084\u6c92\u6709\u5831\u544a\u3002"),
        kitDesign::kit_details_row(
          lapply(seq_along(mdf), function(i) kitDesign::kit_detail(
            paste0("report/", if (nzchar(rel)) paste0(rel, "/"), basename(mdf[i])),
            htmltools::div(class = "th-md", kitDesign::kit_safe_markdown(paste(read_lines_utf8(mdf[i]), collapse = "\n"))),
            open = i == 1)),
          lapply(seq_along(rtab), function(i)
            kitDesign::kit_lazy_detail(paste0("report/", rtab[i]), report_csv_id(i))),
          kitDesign::kit_detail(sprintf("report/ \u88e1\u7684\u6a94\u6848\uff08%d \u500b\uff09", length(files)),
            if (!length(files)) htmltools::p("\u7a7a\u7684\u3002") else
              htmltools::tags$ul(lapply(files, htmltools::tags$li))))
      )
    })

    # the draft in its languages
    output$paper_versions <- shiny::renderUI({
      p <- ok_cur(); v <- manuscript_versions(p$path)
      if (nrow(v) < 2) return(NULL)
      shiny::radioButtons("paper_main", "\u770b\u54ea\u4e00\u7248", inline = TRUE,
        choiceNames = paste0(vapply(v$code, lang_name, ""), ifelse(v$original, "\uff08\u539f\u7a3f\uff09", "\uff08\u5c0d\u7167\u7a3f\uff09")),
        choiceValues = v$file, selected = shiny::isolate(input$paper_main) %||% v$file[1])
    })

    output$paper <- shiny::renderUI({
      p <- ok_cur()
      d <- file.path(p$path, "paper")
      files <- if (dir.exists(d)) list.files(d, recursive = TRUE) else character()
      files <- files[!grepl("^_extensions/", files)]
      reps <- c(adversarial = "\u5c0d\u6297\u5831\u544a", coldread = "\u51b7\u8b80\u5831\u544a", gates = "\u95dc\u5361\u5831\u544a")
      paths <- file.path(d, paste0(names(reps), "-report.md"))
      v <- manuscript_versions(p$path)
      main <- if (!is.null(input$paper_main) && input$paper_main %in% v$file) input$paper_main else "main.qmd"
      md <- project_memo(p, "manuscript", function() manuscript_markdown(p$path, main), extra = main)
      htmltools::tagList(
        kitDesign::kit_details_row(lapply(which(file.exists(paths)), function(i)
          kitDesign::kit_detail(paste0(reps[[i]], "\uff08", basename(paths[i]), "\uff09"),
            # files written by Claude are shown as text: raw HTML is escaped
            # outside code (inside code, markdown escapes it itself)
            htmltools::div(class = "th-md", kitDesign::kit_safe_markdown(paste(read_lines_utf8(paths[i]), collapse = "\n"))),
            # a failed gate opens its report
            open = names(reps)[i] == "gates" &&
              any(vapply(p$plan$gates$state, gate_kind, "") == "fail")))),
        htmltools::h5("\u7a3f\u5b50\u5167\u6587"),
        bare_math_ui(project_memo(p, "bare_math", function()
          tryCatch(paper_bare_math(p$path), error = function(e) NULL)), busy = isTRUE(p$busy)),
        if (is.na(md))
          htmltools::p(class = "kit-hint", "\u9084\u6c92\u6709 paper/main.qmd\uff1a\u7b2c 2 \u671f\u5beb\u6bb5\u843d\u6642\u624d\u6703\u6709\u3002")
        else htmltools::div(class = "th-manuscript", kitDesign::kit_safe_markdown(bare_to_tex(md))),
        kitDesign::kit_details_row(kitDesign::kit_detail(
          sprintf("paper/ \u88e1\u7684\u6a94\u6848\uff08%d \u500b\uff09", length(files)),
          if (!length(files)) htmltools::p("\u7a7a\u7684\u3002") else
            htmltools::tags$ul(lapply(files, htmltools::tags$li))))
      )
    })

    # phase 3: the author's edited Word comes back, Claude merges it
    returned <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$return_docx, {
      p <- cur(); shiny::req(p$state == "ok")
      up <- input$return_docx
      r <- tryCatch(return_docx(p$path, up$datapath, up$name),
                    error = function(e) structure(conditionMessage(e), class = "th_err"))
      if (inherits(r, "th_err")) return(notify(unclass(r), "error"))
      returned(r)
      notify(paste0("\u5df2\u5b58\u5230 ", r$docx))
    })
    output$return_result <- shiny::renderUI({
      r <- returned(); shiny::req(r)
      htmltools::div(
        htmltools::p(paste0("\u5df2\u5b58\uff1a", r$docx,
          if (is.na(r$md)) "\uff08\u6c92\u6709\u8f49\u6210\u6587\u5b57\u7248\uff0cClaude \u8b80\u4e0d\u5230 Word\uff1a\u5148\u88dd Quarto\uff0c\u518d\u4ea4\u4e00\u6b21\uff09" else paste0("\uff0c\u6587\u5b57\u7248\uff1a", r$md))),
        htmltools::tags$button(type = "button", class = "btn btn-sm btn-primary th-step-btn",
          `data-prompt` = merge_prompt(r), title = merge_prompt(r), "\u8acb Claude \u4f75\u56de\u7a3f\u5b50"))
    })

    # files from outside: a manuscript written elsewhere, and reviews
    intake_v <- shiny::reactiveVal(0)
    intake_take <- function(up, kind) {
      p <- cur(); shiny::req(p$state %in% c("ok", "not started"), up)
      r <- tryCatch(intake_files(p$path, up$datapath, up$name, kind),
                    error = function(e) structure(conditionMessage(e), class = "th_err"))
      if (inherits(r, "th_err")) return(notify(unclass(r), "error"))
      intake_v(intake_v() + 1)
      notify(paste0("\u5df2\u5b58\u5230 ", attr(r, "dir"), "/\uff1a", paste(r$name, collapse = "\u3001")))
    }
    shiny::observeEvent(input$src_files, intake_take(input$src_files, "manuscript"))
    shiny::observeEvent(input$rev_files, intake_take(input$rev_files, "reviews"))
    shiny::observeEvent(input$rev_files_start, intake_take(input$rev_files_start, "reviews"))
    intake_now <- shiny::reactive({
      intake_v()
      p <- cur(); shiny::req(p$state %in% c("ok", "not started"))
      intake_state(p$path)
    })
    output$src_result <- shiny::renderUI(intake_source_ui(intake_now()))
    output$rev_result <- shiny::renderUI(intake_rounds_ui(intake_now()))
    output$rev_result_start <- shiny::renderUI(intake_rounds_ui(intake_now()))

    output$start_summary <- shiny::renderUI({
      p <- ok_cur()
      md <- start_summary(p)
      if (!nzchar(md)) return(NULL)
      htmltools::div(class = "th-md th-start", kitDesign::kit_safe_markdown(md))
    })

    output$tests_raw <- shiny::renderUI({
      p <- ok_cur()
      f <- file.path(p$path, "tests.md")
      if (!file.exists(f)) return(htmltools::p(class = "kit-hint", "\u9084\u6c92\u6709 tests.md\u3002"))
      htmltools::pre(class = "th-raw", paste(read_lines_utf8(f), collapse = "\n"))
    })

    output$plan_raw <- shiny::renderUI({
      p <- ok_cur()
      htmltools::pre(class = "th-raw", paste(p$plan$raw, collapse = "\n"))
    })

  }
}

project_state_text <- function(p) {
  switch(p$state,
    missing = "\u8cc7\u6599\u593e\u4e0d\u898b\u4e86\uff1a\u53ef\u80fd\u642c\u8d70\u4e86\uff0c\u6216\u5916\u63a5\u786c\u789f\u3001\u96f2\u7aef\u786c\u789f\u9084\u6c92\u9023\u4e0a\u3002\u642c\u8d70\u7684\u8a71\uff0c\u5728\u9996\u9801\u5361\u7247\u53f3\u4e0a\u89d2\u7684\u300c\u22ef\u300d\u9078\u300c\u6307\u5b9a\u65b0\u4f4d\u7f6e\u300d\u3002",
    `not started` = "\u9084\u6c92\u958b\u59cb\uff1a\u8cc7\u6599\u593e\u88e1\u6c92\u6709 plan.md\u3002\u5728\u6d41\u7a0b\u7684\u300c\u69cb\u60f3\u300d\u6309\u300c\u958b\u59cb\u8ac7\u300d\uff0c\u5148\u548c Claude \u8ac7\u4f60\u7684\u60f3\u6cd5\u3002",
    error = paste("\u8b80\u4e0d\u4e86\uff1a", p$error %||% ""),
    "")
}

project_card <- function(p, nm, changes = NULL) {
  onclick <- sprintf("Shiny.setInputValue('card_click', %s, {priority:'event'})",
                     js_quote(nm))
  attrs <- list(class = "th-card", onclick = onclick, tabindex = "0", role = "button",
                onkeydown = paste0("if(event.key==='Enter'||event.key===' '){event.preventDefault();", onclick, "}"))
  if (p$state != "ok") {
    return(do.call(htmltools::div, c(attrs, list(
      card_menu(nm), htmltools::h5(nm), path_line(p$path),
      htmltools::div(class = "th-warn", project_state_text(p))))))
  }
  dec <- p$plan$decision$exit
  probs <- project_problems(p)
  do.call(htmltools::div, c(attrs, list(
    card_menu(nm),
    htmltools::h5(nm,
      if (isTRUE(p$busy)) htmltools::span(class = "th-new", "Claude \u6b63\u5728\u5beb\u2026")
      else if (!is.null(changes)) htmltools::span(class = "th-new",
        if (changes$new_log) sprintf("\u65b0\u7d00\u9304 %d", changes$new_log) else "\u6709\u66f4\u65b0")),
    htmltools::div(class = "th-sub", p$title %||% ""),
    path_line(p$path),
    htmltools::span(class = "th-phase", phase_label(p$plan$phase$number)),
    if (!is.na(dec)) htmltools::span(class = "th-phase", paste("\u6c7a\u7b56", dec)),
    countdown_bar(countdown_status(p)),
    gate_chips(p$plan$gates),
    if (!is.na(p$next_action %||% NA))
      htmltools::div(class = "th-next", htmltools::strong("\u4e0b\u4e00\u6b65\uff1a"), p$next_action),
    if (length(probs))
      htmltools::div(class = "th-warn", htmltools::strong(sprintf("\u8981\u6ce8\u610f %d \u4ef6", length(probs))),
        htmltools::div(class = "th-firstprob", probs[1]))
  )))
}

# The menu in a card's corner: rename, open, relocate, remove from the list
card_menu <- function(nm) {
  item <- function(act, label, cls = NULL) htmltools::tags$button(type = "button",
    class = paste(c("th-cardmenu-item", cls), collapse = " "),
    onclick = sprintf("event.stopPropagation(); this.closest('details').open = false; thCardAct(%s, '%s');",
                      js_quote(nm), act), label)
  htmltools::tags$details(class = "th-cardmenu",
    onclick = "event.stopPropagation();", onkeydown = "event.stopPropagation();",
    htmltools::tags$summary(title = "\u66f4\u591a", `aria-label` = "\u66f4\u591a\u52d5\u4f5c", "\u22ef"),
    htmltools::div(class = "th-cardmenu-list",
      item("open", "\u958b\u555f\u8cc7\u6599\u593e"),
      item("rename", "\u6539\u540d"),
      item("relocate", "\u6307\u5b9a\u65b0\u4f4d\u7f6e\u2026"),
      item("remove", "\u5f9e\u6e05\u55ae\u79fb\u9664", "th-danger")))
}

js_quote <- function(x) {
  paste0("\"", gsub("([\"\\\\])", "\\\\\\1", x), "\"")
}

# The log as a table; withdrawn lines stay visible but greyed and struck
# through, so the record is complete and nobody reads them as current.
log_dt <- function(lg, search, page_length) {
  d <- log_display(lg)
  d$withdrawn <- lg$withdrawn %||% rep(FALSE, nrow(lg))
  shown <- names(d)[1:6]
  t <- kitDesign::kit_dt(d, search = search, page_length = page_length,
    wrap_cols = shown[4:5],
    options = list(columnDefs = list(list(targets = 6L, visible = FALSE))))
  DT::formatStyle(t, shown, valueColumns = "withdrawn",
                  color = DT::styleEqual(TRUE, "#6272a4"),
                  textDecoration = DT::styleEqual(TRUE, "line-through"))
}

log_display <- function(lg) {
  out <- data.frame(format(lg$date), lg$type, lg$part, lg$what, lg$why, lg$who,
                    stringsAsFactors = FALSE)
  names(out) <- c("\u65e5\u671f", "\u985e\u5225", "\u90e8\u5206",
                  "\u5167\u5bb9", "\u7406\u7531\u6216\u8b49\u64da", "\u8ab0")
  out
}

figure_block <- function(path, row, card = NULL, paper = NULL, place = NULL) {
  imgs <- strsplit(row$image, ", ")[[1]]
  png <- imgs[grepl("\\.(png|jpe?g|svg)$", imgs, ignore.case = TRUE)][1]
  img <- NULL
  if (!is.na(png)) {
    f <- file.path(path, png)
    mime <- switch(tolower(tools::file_ext(f)), png = "image/png",
                   svg = "image/svg+xml", "image/jpeg")
    img <- htmltools::tags$img(src = paste0("data:", mime, ";base64,", base64enc_file(f)),
                               class = "th-fig", alt = row$stem)
  }
  chk <- function(has, title, what) kitDesign::kit_check(if (has) "ok" else "todo",
    if (has) title else sub("^\u6709", "\u7f3a", title), why = if (has) what else "")
  # the card wins; else what the draft says
  pick <- function(k) {
    v <- if (!is.null(card) && nzchar(card[[k]] %||% "")) card[[k]] else paper[[k]] %||% NA
    if (is.na(v) || !nzchar(trimws(v))) NA else v
  }
  htmltools::div(
    object_title(row$stem, pick("caption"),
                 if (!row$ok) " \u00b7 \u627e\u4e0d\u5230\u4f86\u6e90\u6a94",
                 if (!is.null(card) && nzchar(card$leaf)) htmltools::span(class = "th-obj-leaf", paste("\u8449\u5b50", card$leaf))),
    place,
    htmltools::div(class = "th-figrow",
      if (!is.null(img)) img else htmltools::p(class = "kit-hint", "\u9084\u6c92\u6709\u5716\u6a94\u3002"),
      # a figure with an editable source is a diagram; otherwise a data figure
      if (nzchar(row$source)) kitDesign::kit_checklist(
        chk(nzchar(row$image), "\u6709\u5716\u6a94", row$image),
        chk(TRUE, "\u6709\u53ef\u7de8\u8f2f\u7684\u539f\u59cb\u6a94", row$source)
      ) else kitDesign::kit_checklist(
        chk(nzchar(row$image), "\u6709\u5716\u6a94", row$image),
        chk(nzchar(row$data), "\u6709\u8cc7\u6599\u6a94\uff08report/figdata/\uff09", row$data),
        chk(nzchar(row$script), "\u6709\u756b\u5716\u7a0b\u5f0f", row$script)
      )),
    object_note(pick("note"), missing = TRUE)
  )
}

# an object's label and its caption; a hint when there is no caption
object_title <- function(label, caption, ...) {
  caption <- as.character(caption %||% NA)[1]
  has <- !is.na(caption) && nzchar(trimws(caption))
  htmltools::tagList(
    htmltools::h5(label, if (has) paste0("\uff1a", caption), ...),
    if (!has) htmltools::p(class = "kit-hint th-obj-miss",
      "\u9084\u6c92\u6709\u6a19\u984c\uff08\u5361\u7247\u7684 caption\uff0c\u6216\u7a3f\u5b50\u88e1\u7684\u5716\u8868\u6a19\u984c\uff09\u3002"))
}

# what each symbol of a formula means
object_symbols_ui <- function(sym) {
  if (!length(sym)) return(NULL)
  htmltools::div(class = "th-obj-sym", htmltools::span("\u5176\u4e2d"),
    htmltools::tags$ul(lapply(seq_along(sym), function(i) htmltools::tags$li(
      htmltools::span(class = "th-math", paste0("\\(", names(sym)[i], "\\)")),
      " \uff1a", sym[[i]]))))
}

# a formula of the draft that has no card
equation_block <- function(eq, place = NULL) {
  lab <- if (nzchar(eq$label)) eq$label else if (nzchar(eq$tag)) paste0("(", eq$tag, ")") else "\u672a\u547d\u540d"
  htmltools::div(class = "th-obj",
    htmltools::h5(lab, htmltools::span(class = "th-obj-leaf", paste0("paper/", eq$file))),
    place,
    htmltools::div(class = "th-obj-math", kitDesign::kit_safe_markdown(paste0("$$", eq$tex, "$$"))),
    htmltools::p(class = "kit-hint th-obj-miss",
      "\u7f3a\u7b26\u865f\u8aaa\u660e\uff1a\u5beb\u4e00\u5f35\u5361\u7247 ",
      htmltools::code(paste0("report/objects/", if (nzchar(eq$label)) eq$label else "eq-<\u540d\u7a31>", ".md")),
      "\uff0c\u5728 symbols: \u5217\u51fa\u6bcf\u500b\u7b26\u865f\u7684\u610f\u601d", if (!nzchar(eq$label)) "\uff1b\u7a3f\u5b50\u88e1\u7684\u516c\u5f0f\u4e5f\u8981\u52a0 {#eq-\u540d\u7a31}", "\u3002"))
}

# code or an algorithm the draft shows, with no card of its own
code_block_ui <- function(b, place = NULL) {
  htmltools::div(class = "th-obj",
    htmltools::h5(if (nzchar(b$label)) b$label else "\u672a\u547d\u540d",
      htmltools::span(class = "th-obj-leaf", sprintf("paper/%s \u7b2c %d \u884c", b$file, b$line))),
    place,
    # no whitespace between pre and code, or the first line is indented
    htmltools::tags$pre(class = "th-obj-pre", htmltools::HTML(paste0("<code>",
      htmltools::htmlEscape(b$text), "</code>"))))
}

# what to write so an object can be placed
no_label_ui <- function(kind) {
  how <- switch(kind,
    table = "\u5728\u8868\u7684\u5916\u9762\u5305 ::: {#tbl-\u540d\u7a31}\uff0c\u6216\u8868\u984c\u884c\u5beb : \u8868\u984c {#tbl-\u540d\u7a31}\uff1b\u7dca\u63a5\u5728\u53e6\u4e00\u5f35\u8868\u5f8c\u9762\u7684\uff0c\u5728\u8868\u524d\u4e00\u884c\u5beb []{#\u540d\u7a31}",
    algorithm = "\u5728\u5916\u9762\u5305 ::: {#alg-\u540d\u7a31}",
    "\u5728\u5916\u9762\u5305 ::: {#lst-\u540d\u7a31}")
  htmltools::p(class = "kit-hint th-obj-miss",
    "\u6c92\u6709\u6a19\u7c64\uff0c\u9078\u4e0d\u4e86\u653e\u54ea\u88e1\uff1a", htmltools::code(how), "\u3002")
}

# the note under an object, as APA prints it
object_note <- function(note, missing = FALSE) {
  note <- as.character(note %||% NA)[1]
  if (is.na(note) || !nzchar(trimws(note))) return(if (missing) htmltools::p(class = "kit-hint th-obj-miss",
    "\u9084\u6c92\u6709 note\uff08\u5361\u7247\u7684 note\uff0c\u6216\u7a3f\u5b50\u88e1\u7684 apa-note\uff09\u3002"))
  htmltools::p(class = "th-obj-note", htmltools::em("Note."), " ", sub("^NoNote\\s*", "", note))
}

# one object card: table, equation, algorithm or code
object_block <- function(path, card, place = NULL) {
  chk <- function(k) kitDesign::kit_check(if (k$has) "ok" else "todo",
    if (k$has) k$title else paste0("\u7f3a\uff1a", k$title), why = k$what)
  shown <- switch(card$kind,
    equation = htmltools::div(class = "th-obj-math", kitDesign::kit_safe_markdown(card$body)),
    algorithm = htmltools::tags$pre(class = "th-obj-pre", card$body),
    # no whitespace between pre and code, or the first line is indented
    code = htmltools::tags$pre(class = "th-obj-pre", htmltools::HTML(paste0("<code>",
      htmltools::htmlEscape(object_code(path, card)), "</code>"))),
    table = {
      src <- strsplit(card$source, ",\\s*")[[1]][1]
      if (!is.na(src) && grepl("\\.csv$", src) && file.exists(file.path(path, src)))
        htmltools::div(class = "th-csv", csv_table(file.path(path, src)))
      else if (nzchar(card$body)) kitDesign::kit_safe_markdown(card$body)
    },
    NULL)
  htmltools::div(class = "th-obj",
    object_title(card$label, card$caption,
      if (!card$ok) " \u00b7 \u627e\u4e0d\u5230\u4f86\u6e90\u6a94",
      if (nzchar(card$leaf)) htmltools::span(class = "th-obj-leaf", paste("\u8449\u5b50", card$leaf))),
    place,
    shown,
    if (card$kind == "equation") object_symbols_ui(card$symbols),
    object_note(card$note, missing = card$kind %in% c("table", "figure")),
    kitDesign::kit_checklist(lapply(card$checks, chk)),
    htmltools::p(class = "kit-hint", htmltools::code(card$file)))
}

base64enc_file <- function(f) {
  if (!file.exists(f) || is.na(file.size(f)) || file.size(f) > 5e6) return("")
  base64enc::base64encode(f)
}
