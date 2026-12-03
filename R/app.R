#' Run treehouse
#'
#' Opens the local dashboard. It reads the registered project folders and
#' refreshes when their files change. It never writes into a project
#' itself; in the chat tab, Claude Code does.
#' @param poll_ms How often to check the files, in milliseconds.
#' @param launch.browser Passed to [shiny::runApp()].
#' @param port Port, or NULL for a random one.
#' @export
run_app <- function(poll_ms = 2000, launch.browser = interactive(),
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
treehouse_app <- function(poll_ms = 2000) {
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

# a project is "being written" while one of its files changed in the last
# quiet_secs seconds: Claude is in the middle of a turn
quiet_secs <- 15

poll_signature <- function() {
  # with no browser open, check every 30 seconds instead of every interval
  if (th_state$sessions == 0L &&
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
    p$busy <- project_busy(path)
    p
  })
  names(ps) <- reg$name
  ps
}

project_tabs <- c(tree = "\u5047\u8a2d\u6a39",
                  log = "\u7d00\u9304", report = "\u5831\u544a\u8207\u5716",
                  paper = "\u7a3f\u5b50", export = "\u6253\u5305\u532f\u51fa",
                  plan = "plan.md")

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
    htmltools::tags$style(htmltools::HTML(flow_css)),
    kitDesign::kit_navgroups(list(
      kitDesign::kit_navgroup("\u7e3d\u89bd", c(home = "\u6240\u6709\u5c08\u6848")),
      kitDesign::kit_navgroup("\u9019\u500b\u5c08\u6848", project_tabs)
    ), tabset = "tabs"),
    shiny::conditionalPanel(
      "input.tabs != 'home'",
      kitDesign::kit_scope_bar(
        shiny::selectInput("proj", "\u5c08\u6848", choices = NULL, width = "320px"),
        line = shiny::uiOutput("scope_line", inline = TRUE),
        actions = kitDesign::kit_button("open_folder", "\u958b\u555f\u8cc7\u6599\u593e")
      ),
      manage_ui()
    ),
    shiny::tabsetPanel(
      id = "tabs", type = "hidden",
      shiny::tabPanel("\u6240\u6709\u5c08\u6848", value = "home", home_ui()),
      shiny::tabPanel("\u5047\u8a2d\u6a39", value = "tree",
        shiny::uiOutput("flow"),
        shiny::uiOutput("next_step"),
        shiny::uiOutput("changes"),
        shiny::uiOutput("overview"),
        htmltools::h4("\u5047\u8a2d\u6a39"),
        shiny::uiOutput("legend"),
        htmltools::div(class = "th-tree",
          visNetwork::visNetworkOutput("tree", height = "520px")),
        shiny::uiOutput("leaf_detail")),
      shiny::tabPanel("\u7d00\u9304", value = "log",
        htmltools::h4("\u7d00\u9304\uff08log.md\uff09"),
        htmltools::p(class = "kit-hint", "\u65b0\u7684\u5728\u4e0a\u9762\u3002\u53ef\u4ee5\u641c\u5c0b\u3002"),
        DT::DTOutput("log_table")),
      shiny::tabPanel("\u5831\u544a\u8207\u5716", value = "report", shiny::uiOutput("report")),
      shiny::tabPanel("\u7a3f\u5b50", value = "paper", shiny::uiOutput("paper")),
      shiny::tabPanel("\u6253\u5305\u532f\u51fa", value = "export", export_ui()),
      shiny::tabPanel("plan.md", value = "plan", shiny::uiOutput("plan_raw"))
    ),
    # Claude stays at the side of every page
    chat_ui()
  )
}

home_ui <- function() {
  shiny::tagList(
    htmltools::h4("\u6240\u6709\u5c08\u6848"),
    shiny::uiOutput("cards"),
    kitDesign::kit_details_row(
      kitDesign::kit_detail(
        "\u7d81\u5b9a\u4e00\u500b\u5c08\u6848\u8cc7\u6599\u593e",
        htmltools::p(class = "kit-hint",
          "\u4e00\u500b\u5c08\u6848\u5c0d\u61c9\u4e00\u500b\u8cc7\u6599\u593e\uff0c\u5c31\u662f Claude Code \u5de5\u4f5c\u7684\u90a3\u500b\u8cc7\u6599\u593e\u3002",
          "treehouse \u53ea\u8b80\uff0c\u4e0d\u6703\u5728\u8cc7\u6599\u593e\u88e1\u52a0\u4efb\u4f55\u6771\u897f\u3002"),
        path_input("new_path", "\u8cc7\u6599\u593e\u8def\u5f91", "/path/to/paper-folder",
                   "\u9078\u8981\u7d81\u5b9a\u7684\u5c08\u6848\u8cc7\u6599\u593e"),
        shiny::textInput("new_name", "\u986f\u793a\u540d\u7a31\uff08\u53ef\u4e0d\u586b\uff09", width = "320px"),
        kitDesign::kit_button("add", "\u7d81\u5b9a\u9019\u500b\u8cc7\u6599\u593e")
      ),
      kitDesign::kit_detail(
        "\u958b\u4e00\u500b\u65b0\u5c08\u6848",
        htmltools::p(class = "kit-hint",
          "\u5728\u4e0a\u5c64\u8cc7\u6599\u593e\u88e1\u5efa\u4e00\u500b\u7a7a\u7684\u65b0\u8cc7\u6599\u593e\uff0c\u4e26\u7d81\u5b9a\u5b83\u3002",
          "\u63a5\u8457\u5728\u9019\u500b\u8cc7\u6599\u593e\u958b Claude Code\uff0c\u7528 mentor \u958b\u59cb\uff1aplan.md \u7b49\u6a94\u6848\u7531 Claude \u5beb\u3002"),
        path_input("create_parent", "\u4e0a\u5c64\u8cc7\u6599\u593e", "~/papers",
                   "\u65b0\u5c08\u6848\u8981\u653e\u5728\u54ea\u500b\u8cc7\u6599\u593e\u88e1"),
        shiny::textInput("create_name", "\u65b0\u8cc7\u6599\u593e\u540d\u7a31", width = "320px"),
        kitDesign::kit_button("create", "\u5efa\u7acb\u4e26\u7d81\u5b9a")
      )
    )
  )
}

manage_ui <- function() {
  kitDesign::kit_details_row(
    kitDesign::kit_detail(
      "\u7ba1\u7406\u9019\u500b\u5c08\u6848",
      htmltools::p(class = "kit-hint",
        "\u9019\u88e1\u7684\u52d5\u4f5c\u53ea\u6539 treehouse \u7684\u5c08\u6848\u6e05\u55ae\uff0c\u4e0d\u6703\u52d5\u8cc7\u6599\u593e\u88e1\u7684\u6a94\u6848\u3002"),
      shiny::textInput("rename_to", "\u65b0\u540d\u7a31", width = "320px"),
      kitDesign::kit_button("rename", "\u6539\u540d"),
      path_input("relocate_to", "\u8cc7\u6599\u593e\u642c\u5230\u54ea\u88e1\u4e86", "/new/path/to/paper-folder",
                 "\u9019\u500b\u5c08\u6848\u7684\u8cc7\u6599\u593e\u642c\u5230\u54ea\u88e1\u4e86"),
      kitDesign::kit_button("relocate", "\u6307\u5b9a\u65b0\u4f4d\u7f6e"),
      htmltools::hr(),
      kitDesign::kit_button("unbind", "\u5f9e treehouse \u79fb\u9664", kind = "danger")
    )
  )
}

# When the connection drops and Shiny cannot resume the old session (the
# server restarted, say after a reboot), wait until the server answers again
# and reload the page; the address keeps the project and tab.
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
    session$onSessionEnded(function() {
      th_state$sessions <- max(0L, th_state$sessions - 1L)
      if (!is.null(viewing$name)) mark_seen(viewing$name, viewing$project)
    })
    unbind_name <- shiny::reactiveVal(NULL)

    # the address bar keeps the project and tab (?p=...&t=...), so a reload
    # or a bookmark comes back to the same place
    shiny::observe({
      q <- shiny::parseQueryString(shiny::isolate(session$clientData$url_search))
      if (!is.null(q$t) && q$t %in% c("home", names(project_tabs)))
        shiny::updateTabsetPanel(session, "tabs", selected = q$t)
      # the chat used to be a tab; an old address opens the side panel
      if (identical(q$t, "chat")) {
        shiny::updateTabsetPanel(session, "tabs", selected = "tree")
        session$sendCustomMessage("chat_open", TRUE)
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

    shiny::observeEvent(input$card_click, {
      shiny::updateSelectInput(session, "proj", selected = input$card_click)
      shiny::updateTabsetPanel(session, "tabs", selected = "tree")
    })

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
      shiny::updateTextInput(session, "create_name", value = "")
      reg_version(reg_version() + 1)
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

    shiny::observeEvent(input$rename, {
      if (do_rename(input$proj, input$rename_to))
        shiny::updateTextInput(session, "rename_to", value = "")
    })

    # the menu on a project card
    card_target <- shiny::reactiveVal(NULL)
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

    shiny::observeEvent(input$relocate, {
      if (do_relocate(input$proj, input$relocate_to))
        shiny::updateTextInput(session, "relocate_to", value = "")
    })

    cur <- shiny::reactive({
      ps <- all_projects()
      shiny::req(input$proj, input$proj %in% names(ps))
      ps[[input$proj]]
    })
    ok_cur <- shiny::reactive({ p <- cur(); shiny::req(p$state == "ok"); p })
    chat_server(input, output, session, cur)
    export_server(input, output, session, cur)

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

    shiny::observeEvent(input$unbind, ask_unbind(input$proj))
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
        return(kitDesign::kit_status("warning", project_state_text(p)))
      }
      project_overview(p)
    })

    # the three phases, each step with a button that asks Claude to do it
    output$flow <- shiny::renderUI({
      p <- cur(); shiny::req(p$state == "ok")
      htmltools::tagList(htmltools::h4("\u6d41\u7a0b"), flow_ui(p))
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

    output$tree <- visNetwork::renderVisNetwork({
      p <- ok_cur()
      g <- tree_graph(p)
      visNetwork::visNetwork(g$nodes, g$edges) |>
        visNetwork::visHierarchicalLayout(direction = "UD", levelSeparation = 110,
                                          nodeSpacing = 190, sortMethod = "directed") |>
        visNetwork::visEdges(arrows = "to", color = dracula[["comment"]]) |>
        visNetwork::visNodes(font = list(size = 14, face = "'TH DM Sans', 'TH Noto Sans TC', 'PingFang TC', 'Microsoft JhengHei', sans-serif"),
                             margin = 8, widthConstraint = list(maximum = 230),
                             shapeProperties = list(borderRadius = 6)) |>
        visNetwork::visInteraction(dragNodes = FALSE, hover = TRUE, zoomView = FALSE,
                                   navigationButtons = FALSE) |>
        visNetwork::visEvents(click = "function(e){ Shiny.setInputValue('tree_click', e.nodes.length ? e.nodes[0] : null, {priority:'event'}); }")
    })

    output$leaf_detail <- shiny::renderUI({
      p <- ok_cur(); id <- input$tree_click
      if (is.null(id) || !startsWith(id, "l")) {
        return(htmltools::p(class = "kit-hint", "\u9ede\u4e00\u7247\u8449\u5b50\uff0c\u770b\u5b83\u7684\u6aa2\u5b9a\u548c\u76f8\u95dc\u7d00\u9304\u3002"))
      }
      lid <- substring(id, 2)
      lf <- p$leaves[p$leaves$id == lid, ]
      if (!nrow(lf)) return(NULL)
      lg <- leaf_log(p$log, lid)
      st <- if (lf$state %in% names(leaf_state_label)) lf$state else "unknown"
      htmltools::div(class = "mt-3",
        htmltools::h5(paste0("\u8449\u5b50 ", lid, if (lf$kill) "\uff08kill leaf\uff09", "\uff1a", leaf_state_label[[st]])),
        htmltools::p(htmltools::strong("\u6aa2\u5b9a\uff1a"), lf$test),
        htmltools::p(htmltools::strong("\u7522\u51fa\uff1a"), lf$object %||% ""),
        if (nrow(lg)) log_dt(lg, search = FALSE, page_length = 0L)
        else htmltools::p(class = "kit-hint", "\u7d00\u9304\u88e1\u6c92\u6709\u63d0\u5230\u9019\u7247\u8449\u5b50\u3002"))
    })

    output$log_table <- DT::renderDT({
      p <- ok_cur()
      # log.md is appended in time order, so within a day the later line is newer
      lg <- p$log[order(p$log$date, seq_len(nrow(p$log)), decreasing = TRUE), , drop = FALSE]
      log_dt(lg, search = TRUE, page_length = 25L)
    })

    output$report <- shiny::renderUI({
      p <- ok_cur()
      fig <- p$figures %||% trace_figures(p$path)
      files <- list.files(file.path(p$path, "report"), recursive = TRUE)
      htmltools::tagList(
        htmltools::h4("\u5716"),
        htmltools::p(class = "kit-hint",
          "\u8cc7\u6599\u5716\u8981\u6709\u8cc7\u6599\u6a94\u548c\u756b\u5716\u7a0b\u5f0f\uff1b\u6d41\u7a0b\u5716\u8981\u6709\u53ef\u7de8\u8f2f\u7684\u539f\u59cb\u6a94\uff08.pptx\u3001Mermaid \u6216 DiagrammeR\uff09\u3002"),
        if (!nrow(fig)) htmltools::p(class = "kit-hint", "\u9084\u6c92\u6709\u5716\u3002") else
          # figures that cannot be traced come first
          lapply(order(fig$ok), function(i) figure_block(p$path, fig[i, ])),
        kitDesign::kit_details_row(
          kitDesign::kit_detail(sprintf("report/ \u88e1\u7684\u6a94\u6848\uff08%d \u500b\uff09", length(files)),
            if (!length(files)) htmltools::p("\u7a7a\u7684\u3002") else
              htmltools::tags$ul(lapply(files, htmltools::tags$li))))
      )
    })

    output$paper <- shiny::renderUI({
      p <- ok_cur()
      d <- file.path(p$path, "paper")
      files <- if (dir.exists(d)) list.files(d, recursive = TRUE) else character()
      reps <- c(adversarial = "\u5c0d\u6297\u5831\u544a", coldread = "\u51b7\u8b80\u5831\u544a", gates = "\u95dc\u5361\u5831\u544a")
      paths <- file.path(d, paste0(names(reps), "-report.md"))
      htmltools::tagList(
        htmltools::h4("\u7a3f\u5b50"),
        if (!length(files))
          htmltools::p(class = "kit-hint", "paper/ \u662f\u7a7a\u7684\uff1a\u7b2c 2 \u671f\u9084\u6c92\u958b\u59cb\u3002")
        else htmltools::tags$ul(lapply(files, htmltools::tags$li)),
        kitDesign::kit_details_row(lapply(which(file.exists(paths)), function(i)
          kitDesign::kit_detail(paste0(reps[[i]], "\uff08", basename(paths[i]), "\uff09"),
            # files written by Claude are shown as text: raw HTML is escaped
            # outside code (inside code, markdown escapes it itself)
            safe_markdown(paste(read_lines_utf8(paths[i]), collapse = "\n")),
            # a failed gate opens its report
            open = names(reps)[i] == "gates" &&
              any(vapply(p$plan$gates$state, gate_kind, "") == "fail"))))
      )
    })

    output$plan_raw <- shiny::renderUI({
      p <- ok_cur()
      htmltools::tagList(
        htmltools::h4("plan.md \u539f\u6587"),
        htmltools::pre(class = "th-raw", paste(p$plan$raw, collapse = "\n")))
    })
  }
}

project_state_text <- function(p) {
  switch(p$state,
    missing = "\u8cc7\u6599\u593e\u4e0d\u898b\u4e86\uff1a\u53ef\u80fd\u642c\u8d70\u4e86\uff0c\u6216\u5916\u63a5\u786c\u789f\u3001\u96f2\u7aef\u786c\u789f\u9084\u6c92\u9023\u4e0a\u3002\u642c\u8d70\u7684\u8a71\uff0c\u5728\u9996\u9801\u5361\u7247\u53f3\u4e0a\u89d2\u7684\u300c\u22ef\u300d\u9078\u300c\u6307\u5b9a\u65b0\u4f4d\u7f6e\u300d\u3002",
    `not started` = "\u9084\u6c92\u958b\u59cb\uff1a\u8cc7\u6599\u593e\u88e1\u6c92\u6709 plan.md\u3002\u5728\u9019\u500b\u8cc7\u6599\u593e\u958b Claude Code\uff0c\u7528 mentor \u958b\u59cb\u3002",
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

figure_block <- function(path, row) {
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
  htmltools::div(
    htmltools::h5(row$stem, if (!row$ok) " \u00b7 \u627e\u4e0d\u5230\u4f86\u6e90\u6a94"),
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
      ))
  )
}

base64enc_file <- function(f) {
  if (!file.exists(f) || is.na(file.size(f)) || file.size(f) > 5e6) return("")
  base64enc::base64encode(f)
}
