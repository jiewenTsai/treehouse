# The chat tab's page and server part. The work is in chat.R.

# The chat is a side panel, open on every page, so Claude can work while
# the tree, the log and the paper stay in view. A round button opens it;
# the panel remembers in this browser whether it was open and how wide.
chat_ui <- function() {
  htmltools::tagList(
    htmltools::tags$script(htmltools::HTML(chat_js)),
    htmltools::tags$button(type = "button", id = "chat_fab", class = "th-chat-fab",
      onclick = "thChatToggle(true)", `aria-controls` = "th-chat-panel",
      "\U0001f4ac \u548c Claude \u5c0d\u8a71", shiny::uiOutput("chat_fab_state", inline = TRUE)),
    htmltools::div(id = "th-chat-panel", class = "th-chat-panel", role = "complementary",
      `aria-label` = "\u548c Claude \u5c0d\u8a71",
      htmltools::div(class = "th-chat-top",
        htmltools::strong("\u548c Claude \u5c0d\u8a71"),
        shiny::uiOutput("chat_project", inline = TRUE, class = "th-chat-proj"),
        htmltools::tags$button(type = "button", class = "btn btn-sm th-chat-iconbtn",
          onclick = "thChatWide()", title = "\u52a0\u5bec\u6216\u7e2e\u7a84", "\u2194"),
        htmltools::tags$button(type = "button", class = "btn btn-sm th-chat-iconbtn",
          onclick = "thChatToggle(false)", title = "\u6536\u8d77\u4f86", `aria-label` = "\u6536\u8d77\u4f86", "\u2715")),
      # the class sits on a wrapper: Shiny gives an output display: contents,
      # which drops its padding and border
      htmltools::div(class = "th-chat-meta", shiny::uiOutput("chat_meta")),
      htmltools::div(id = "th-chat-scroll", class = "th-chat-scroll",
        shiny::uiOutput("chat_head"),
        shiny::uiOutput("chat_history"),
        shiny::uiOutput("chat_live"),
        shiny::uiOutput("chat_jobs")),
      htmltools::div(class = "th-chat-input",
        shiny::uiOutput("chat_remote"),
        htmltools::tags$textarea(id = "chat_text", rows = "3", class = "form-control",
          placeholder = "\u8ddf Claude \u8aaa\u2026\uff0c\u4e5f\u53ef\u4ee5\u7528 /mentor \u9019\u6a23\u53eb skill\uff08Ctrl \u6216 \u2318 + Enter \u9001\u51fa\uff09"),
        htmltools::div(class = "th-chat-buttons mt-2",
          htmltools::tags$button(type = "button", id = "chat_send_btn",
                                 class = "btn btn-sm btn-primary", "\u9001\u51fa"),
          kitDesign::kit_button("chat_stop", "\u505c\u6b62"),
          kitDesign::kit_button("chat_new", "\u958b\u65b0\u5c0d\u8a71"),
          kitDesign::kit_button("chat_terminal", "\u5728\u7d42\u7aef\u6a5f\u63a5\u8457\u505a"),
          kitDesign::kit_button("chat_remote_start", "\U0001f310 \u958b\u653e\u9060\u7aef\u64cd\u4f5c"),
          shiny::uiOutput("chat_cost", inline = TRUE)))))
}

# The message goes to the server with the click, so a value still being typed
# is never lost.
chat_js <- "
(function(){
  function store(k, v){ try { localStorage.setItem(k, v); } catch (e) {} }
  function load(k){ try { return localStorage.getItem(k); } catch (e) { return null; } }
  function relayout(){ setTimeout(function(){ window.dispatchEvent(new Event('resize')); }, 60); }
  window.thChatToggle = function(open){
    var b = document.body;
    if (open === undefined) open = !b.classList.contains('th-chat-open');
    b.classList.toggle('th-chat-open', !!open);
    store('thChatOpen', open ? '1' : '0');
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('chat_open', !!open);
    if (open) setTimeout(function(){ var t = document.getElementById('chat_text'); if (t) t.focus(); toEnd(); }, 120);
    else { var f = document.getElementById('chat_fab'); if (f) f.focus(); }
    relayout();
  };
  window.thChatWide = function(){
    var w = !document.body.classList.contains('th-chat-wide');
    document.body.classList.toggle('th-chat-wide', w);
    store('thChatWide', w ? '1' : '0');
    relayout();
  };
  function toEnd(){ var s = document.getElementById('th-chat-scroll'); if (s) s.scrollTop = s.scrollHeight; }
  $(document).on('shiny:connected', function(){
    document.body.classList.toggle('th-chat-wide', load('thChatWide') === '1');
    thChatToggle(load('thChatOpen') === '1');
  });
  Shiny.addCustomMessageHandler('chat_open', function(x){ thChatToggle(!!x); });
  function send(){
    var t = document.getElementById('chat_text');
    if (!t || !t.value.trim()) return;
    Shiny.setInputValue('chat_submit', {text: t.value, n: Math.random()}, {priority: 'event'});
  }
  $(document).on('click', '#chat_send_btn', send);
  $(document).on('keydown', '#chat_text', function(e){
    if ((e.ctrlKey || e.metaKey) && e.key === 'Enter') { e.preventDefault(); send(); }
  });
  Shiny.addCustomMessageHandler('chat_clear', function(x){
    var t = document.getElementById('chat_text'); if (t) t.value = '';
  });
  // keep the newest part in view while Claude writes, unless the user scrolled up
  var nearEnd = true;
  $(document).on('shiny:value', function(e){
    if (e.name !== 'chat_live' && e.name !== 'chat_history') return;
    var s = document.getElementById('th-chat-scroll'); if (!s) return;
    nearEnd = s.scrollTop + s.clientHeight > s.scrollHeight - 300;
    if (nearEnd) setTimeout(toEnd, 50);
  });
})();
"

chat_server <- function(input, output, session, cur) {
  chat_ok <- local_request(session$request)
  cfg_version <- shiny::reactiveVal(0)
  hist_key <- shiny::reactiveVal("")
  live_key <- shiny::reactiveVal("")
  pending <- shiny::reactiveVal(NULL)   # a message waiting for "send anyway"
  bump <- shiny::reactiveVal(0)         # look again now

  cfg <- shiny::reactive({ cfg_version(); chat_config() })

  # what is going on: checked every second while Claude works, and every
  # five seconds otherwise (a turn may start in another browser tab)
  state_now <- shiny::reactive({
    shiny::req(isTRUE(input$chat_open))
    bump()
    p <- cur()
    dir <- chat_dir(p$path)
    running <- chat_check(p$path)
    shiny::invalidateLater(tick_ms(input, if (running) 1000 else 5000))
    turns <- chat_turns(dir)
    list(path = p$path, dir = dir, running = running, turns = turns,
         chat = chat_state(dir), jobs = job_list(dir))
  })
  # what depends on it is drawn again only when something changed: a
  # redraw makes the page send the state of every output back
  state_kept <- keep_if_changed(state_now)
  state <- shiny::reactive({ s <- state_kept(); shiny::req(s); s })
  shiny::observe({
    s <- state()
    done <- if (s$running) utils::head(s$turns, -1) else s$turns
    last_meta <- if (length(done)) turn_files(s$dir, done[length(done)])$meta else ""
    hist_key(paste(s$dir, length(done), if (nzchar(last_meta)) file.mtime(last_meta)))
    live_key(if (s$running) {
      out <- turn_files(s$dir, s$turns[length(s$turns)])$out
      paste(s$dir, s$turns[length(s$turns)], if (file.exists(out)) file.size(out) else 0)
    } else "")
  })

  output$chat_head <- shiny::renderUI({
    if (!chat_ok) return(kitDesign::kit_callout(warn = TRUE,
      "\u9019\u500b\u9023\u7dda\u4e0d\u662f\u5f9e\u9019\u53f0\u96fb\u8166\u672c\u6a5f\u958b\u7684\uff08\u7db2\u5740\u8981\u662f 127.0.0.1 \u6216 localhost\uff09\uff0c\u6240\u4ee5\u5c0d\u8a71\u95dc\u9589\u3002"))
    p <- cur()
    if (identical(p$state, "missing")) return(kitDesign::kit_callout(warn = TRUE, project_state_text(p)))
    c <- cfg()
    claude <- find_claude(c)
    htmltools::div(class = "th-chat-head",
      if (!nzchar(claude)) kitDesign::kit_callout(warn = TRUE,
        "\u627e\u4e0d\u5230 claude \u7a0b\u5f0f\u3002\u6253\u958b\u4e0b\u9762\u300cClaude \u80fd\u505a\u4ec0\u9ebc\u3001\u5c0d\u8a71\u8a2d\u5b9a\u300d\uff0c\u586b\u5b83\u7684\u8def\u5f91\u3002"),
      htmltools::tags$details(class = "th-chat-perm",
        htmltools::tags$summary("Claude \u80fd\u505a\u4ec0\u9ebc\u3001\u5c0d\u8a71\u8a2d\u5b9a"),
        htmltools::div(htmltools::tags$b("Claude \u53ef\u4ee5\uff1a"),
          "\u8b80\u548c\u6539\u9019\u500b\u8cc7\u6599\u593e\u88e1\u7684\u6a94\u3001\u7528 skill\u3001\u958b\u5b50\u4ee3\u7406\uff08\u6b0a\u9650\u4e00\u6a23\uff09\u3001\u5728\u8cc7\u6599\u593e\u88e1\u8dd1\u53ea\u8b80\u7684\u6307\u4ee4\uff08ls\u3001find\u3001cat\uff09",
          if (c$run_r) "\u3001\u57f7\u884c R \u548c quarto",
          if (c$web) "\u3001\u4e0a\u7db2\u641c\u5c0b", "\u3002"),
        htmltools::div(htmltools::tags$b("\u8981\u4f60\u5141\u8a31\uff1a"),
          "\u57f7\u884c\u6307\u4ee4", if (!c$run_r) "\uff08\u5305\u62ec R\uff09", if (!c$web) "\u3001\u4e0a\u7db2",
          "\u3002\u88ab\u64cb\u4e0b\u6642\u6703\u5217\u51fa\u4f86\uff0c\u53ef\u4ee5\u300c\u5141\u8a31\u4e00\u6b21\u518d\u8a66\u300d\u3002"),
        htmltools::div(htmltools::tags$b("\u4e0d\u80fd\uff1a"),
          "\u78b0\u9019\u500b\u8cc7\u6599\u593e\u4ee5\u5916\u7684\u6a94\u3001\u7528\u9023\u63a5\u5668\uff08Gmail\u3001\u884c\u4e8b\u66c6\u3001Notion \u90fd\u95dc\u6389\uff09\u3002"),
        mentor_note_ui(mentor_found(c)),
        if (length(st_skills <- unlist(chat_state(chat_dir(p$path))$skills)))
          htmltools::div(htmltools::tags$b("\u4e0a\u4e00\u8f2a\u80fd\u7528\u7684 skill\uff1a"),
            htmltools::span(class = "th-chat-skills", paste0("/", st_skills, collapse = "  "))),
        htmltools::div(class = "kit-hint", "skill \u7528\u8aaa\u7684\u6216\u6253 /\u540d\u7a31 \u90fd\u53ef\u4ee5\u3002/clear\u3001/model\u3001/compact \u9019\u985e Claude Code \u81ea\u5df1\u7684\u6307\u4ee4\u5728\u9019\u88e1\u6c92\u6709\uff1a\u958b\u65b0\u5c0d\u8a71\u3001\u6a21\u578b\u548c\u601d\u8003\u529b\u9053\u5728\u4e0b\u9762\u7684\u8a2d\u5b9a\uff1b\u8981\u5b8c\u6574\u7684 Claude Code\uff0c\u6309\u300c\u5728\u7d42\u7aef\u6a5f\u63a5\u8457\u505a\u300d\u3002"),
        htmltools::hr(),
        shiny::uiOutput("chat_settings")))
  })

  # which project the panel talks about
  output$chat_project <- shiny::renderUI({
    p <- cur()
    htmltools::span(title = p$path, "\u00b7 ", p$name,
      if (identical(input$tabs, "home")) htmltools::span(class = "kit-hint", "\uff08\u9ede\u5361\u7247\u63db\u5c08\u6848\uff09"))
  })

  # the round button says when Claude is working or has answered
  answered <- shiny::reactiveVal(FALSE)
  was_running <- shiny::reactiveVal(FALSE)
  output$chat_fab_state <- shiny::renderUI({
    p <- cur()
    run <- chat_running(chat_dir(p$path))
    shiny::invalidateLater(tick_ms(input, if (run) 1500 else 4000))
    if (shiny::isolate(was_running()) && !run && !isTRUE(shiny::isolate(input$chat_open))) answered(TRUE)
    was_running(run)
    if (run) htmltools::span(class = "th-fab-busy", " \u00b7 \u505a\u4e2d\u2026")
    else if (answered()) htmltools::span(class = "th-fab-done",
      if (latest_needs_author(chat_dir(p$path))) " \u00b7 \u7b49\u4f60\u6c7a\u5b9a" else " \u00b7 \u505a\u5b8c\u4e86")
  })
  shiny::observeEvent(input$chat_open, if (isTRUE(input$chat_open)) answered(FALSE))

  output$chat_cost <- shiny::renderUI({
    s <- state(); st <- s$chat
    long <- long_chat(st)
    htmltools::span(class = "kit-hint",
      if (!is.null(st$session_id)) paste0(
        "\u9019\u6bb5\u5c0d\u8a71 ", st$turns %||% 0, " \u8f2a \u00b7 \u7d2f\u8a08 ", fmt_usd(st$cost_total %||% 0),
        NULL)
      else "\u65b0\u5c0d\u8a71",
      if (long) htmltools::span(class = "th-firstprob",
        " \u00b7 \u5c0d\u8a71\u5f88\u9577\u4e86\uff0c\u4e0b\u4e00\u53e5\u6703\u81ea\u52d5\u958b\u65b0\u5c0d\u8a71"))
  })

  # model, effort and how full the context is
  output$chat_meta <- shiny::renderUI({
    shiny::invalidateLater(60000)   # a usage window may reset while nothing is sent
    s <- state(); st <- s$chat; c <- cfg()
    model <- if (!is.null(st$session_id) && nzchar(st$model %||% "")) model_label(st$model)
             else if (nzchar(c$model)) c$model else "\u9810\u8a2d"
    effort <- if (!is.null(st$session_id) && !is.null(st$effort)) st$effort else c$effort
    if (!nzchar(effort %||% "")) effort <- "\u9810\u8a2d"
    win <- as.numeric(st$window %||% 0); used <- as.numeric(st$context %||% 0)
    pct <- if (win > 0 && !is.null(st$session_id)) min(100, round(100 * used / win)) else NA
    htmltools::tagList(
      htmltools::div("\u6a21\u578b ", htmltools::tags$b(model), " \u00b7 \u601d\u8003\u529b\u9053 ", htmltools::tags$b(effort),
        if (!is.null(st$session_id) && (!identical(c$effort, st$effort %||% c$effort) ||
            (nzchar(c$model) && !grepl(c$model, st$model %||% c$model, fixed = TRUE))))
          htmltools::span(class = "kit-hint", "\uff08\u8a2d\u5b9a\u6539\u904e\uff0c\u4e0b\u4e00\u53e5\u751f\u6548\uff09")),
      if (is.na(pct)) htmltools::div(class = "th-ctx", "\u5167\u5bb9\uff1a\u9001\u51fa\u7b2c\u4e00\u53e5\u5f8c\u624d\u77e5\u9053\u7528\u4e86\u591a\u5c11")
      else htmltools::div(class = "th-ctx",
        htmltools::span(sprintf("\u5167\u5bb9 %sk / %sk", round(used / 1000), round(win / 1000))),
        htmltools::div(class = paste("th-ctx-bar", if (pct >= 80) "th-ctx-high" else if (pct >= 50) "th-ctx-mid"),
          htmltools::span(style = sprintf("width:%d%%", pct))),
        htmltools::span(sprintf("%d%%", pct))),
      usage_line(read_usage()))
  })

  # the last few turns are drawn; older ones on request (each turn can be
  # tens of KB, and the whole history is drawn again when a turn ends)
  hist_n <- shiny::reactiveVal(10L)
  shiny::observeEvent(input$chat_more, hist_n(hist_n() + 20L))
  output$chat_history <- shiny::renderUI({
    hist_key()
    n <- hist_n()
    s <- shiny::isolate(state())
    done <- if (s$running) utils::head(s$turns, -1) else s$turns
    if (!length(done)) return(htmltools::p(class = "kit-hint",
      "\u9084\u6c92\u6709\u5c0d\u8a71\u3002Claude \u5728\u9019\u500b\u5c08\u6848\u7684\u8cc7\u6599\u593e\u88e1\u5de5\u4f5c\uff0c\u7528\u7684\u662f mentor\u3002"))
    shown <- utils::tail(done, n)
    htmltools::tagList(
      if (length(done) > length(shown)) htmltools::p(class = "kit-hint",
        sprintf("\u986f\u793a\u6700\u8fd1 %d \u8f2a\uff0c\u5171 %d \u8f2a\u3002", length(shown), length(done)), " ",
        htmltools::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary",
          onclick = "Shiny.setInputValue('chat_more', Math.random(), {priority: 'event'})",
          "\u518d\u986f\u793a\u66f4\u65e9\u7684 20 \u8f2a")),
      lapply(shown, function(t) turn_ui(s$path, s$dir, t,
        latest = !s$running && identical(t, s$turns[length(s$turns)]))))
  })

  output$chat_live <- shiny::renderUI({
    k <- live_key()
    if (!nzchar(k)) return(NULL)
    s <- shiny::isolate(state())
    turn_ui(s$path, s$dir, s$turns[length(s$turns)])
  })

  send <- function(text, extra = character(), step = NULL) {
    if (!chat_ok) return(notify("\u5c0d\u8a71\u53ea\u80fd\u5f9e\u672c\u6a5f\u958b\u3002", "error"))
    p <- cur()
    res <- tryCatch(chat_send(p$path, text, extra = extra, cfg = cfg(), step = step),
                    error = function(e) structure(conditionMessage(e), class = "th_err"))
    if (inherits(res, "th_err")) return(notify(unclass(res), "error"))
    session$sendCustomMessage("chat_clear", TRUE)
    bump(bump() + 1)
  }

  shiny::observeEvent(input$chat_submit, {
    text <- input$chat_submit$text %||% ""
    if (!nzchar(trimws(text))) return()
    step <- input$chat_submit$step
    step <- if (length(step) && nzchar(step)) step
    p <- cur()
    # the folder changed a moment ago and not by this chat: Claude in a
    # terminal may be writing to it
    if (isTRUE(project_busy(p$path)) && !recent_turn(chat_dir(p$path))) {
      pending(list(text = text, step = step))
      return(shiny::showModal(shiny::modalDialog(
        title = "\u8cc7\u6599\u593e\u525b\u525b\u6709\u6539\u52d5",
        "\u9019\u500b\u8cc7\u6599\u593e 15 \u79d2\u5167\u6709\u6a94\u6848\u6539\u904e\uff0c\u53ef\u80fd\u7d42\u7aef\u6a5f\u88e1\u7684 Claude \u6b63\u5728\u5beb\u3002\u5169\u908a\u540c\u6642\u6539\uff0c\u53ef\u80fd\u4e92\u76f8\u84cb\u6389\u3002",
        footer = htmltools::tagList(shiny::modalButton("\u7b49\u4e00\u4e0b"),
          kitDesign::kit_button("chat_send_anyway", "\u9084\u662f\u9001\u51fa")))))
    }
    send(text, step = step)
  })
  shiny::observeEvent(input$chat_send_anyway, {
    shiny::removeModal()
    if (!is.null(pending())) send(pending()$text, step = pending()$step)
    pending(NULL)
  })

  shiny::observeEvent(input$chat_allow, {
    if (!chat_ok) return(notify("\u5c0d\u8a71\u53ea\u80fd\u5f9e\u672c\u6a5f\u958b\u3002", "error"))
    a <- input$chat_allow
    s <- state()
    meta <- read_json_file(turn_files(s$dir, a$turn)$meta)
    d <- meta$denials[[as.integer(a$i)]]
    if (is.null(d)) return()
    if (!identical(a$turn, s$turns[length(s$turns)]))
      return(notify("\u9019\u662f\u820a\u7684\u4e00\u8f2a\uff0c\u53ea\u80fd\u5141\u8a31\u6700\u65b0\u4e00\u8f2a\u88ab\u64cb\u4e0b\u7684\u52d5\u4f5c\u3002", "warning"))
    if (isTRUE(a$always_r)) {
      set_chat_config(run_r = TRUE)
      cfg_version(cfg_version() + 1)
      notify("\u5df2\u6253\u958b\u300c\u5141\u8a31\u57f7\u884c R \u548c quarto\u300d\uff0c\u53ef\u4ee5\u5728\u5c0d\u8a71\u8a2d\u5b9a\u88e1\u95dc\u6389\u3002")
    }
    send(paste0("\u525b\u624d\u88ab\u64cb\u4e0b\u7684\u300c", d$what,
                "\u300d\u9019\u4e00\u6b21\u5141\u8a31\u4e86\u3002\u8acb\u628a\u540c\u4e00\u6bb5\u6307\u4ee4\u539f\u6a23\u518d\u9001\u4e00\u6b21\uff0c\u63a5\u8457\u505a\u525b\u624d\u7684\u4e8b\uff1b\u5982\u679c\u9084\u662f\u88ab\u64cb\uff0c\u6539\u7528 Edit\u3001Write \u6216 R \u8173\u672c\uff0c\u4e0d\u8981\u8acb\u6211\u81ea\u5df1\u5728\u7d42\u7aef\u6a5f\u8dd1\u3002"),
         extra = unlist(d$rule))
  })

  # put a file back as it was before a turn
  restore_req <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$chat_restore, {
    if (!chat_ok) return(notify("\u5c0d\u8a71\u53ea\u80fd\u5f9e\u672c\u6a5f\u958b\u3002", "error"))
    if (state()$running) return(notify("Claude \u9084\u5728\u505a\uff0c\u7b49\u9019\u4e00\u8f2a\u7d50\u675f\u518d\u9084\u539f\u3002", "warning"))
    a <- input$chat_restore
    restore_req(a)
    shiny::showModal(shiny::modalDialog(
      title = "\u9084\u539f\u6a94\u6848",
      htmltools::p("\u628a ", htmltools::code(a$file), " \u9084\u539f\u6210\u7b2c ",
                   as.integer(a$turn), " \u8f2a\u4e4b\u524d\u7684\u5167\u5bb9\uff1f"),
      htmltools::p(class = "kit-hint", "\u73fe\u5728\u7684\u5167\u5bb9\u6703\u5148\u53e6\u5b58\u4e00\u4efd\uff0c\u9084\u539f\u932f\u4e86\u4e5f\u80fd\u6551\u56de\u4f86\u3002"),
      footer = htmltools::tagList(shiny::modalButton("\u53d6\u6d88"),
        shiny::actionButton("chat_restore_ok", "\u9084\u539f", class = "btn-warning")),
      easyClose = TRUE))
  })
  shiny::observeEvent(input$chat_restore_ok, {
    shiny::removeModal()
    a <- restore_req(); s <- state()
    if (is.null(a)) return()
    r <- tryCatch(restore_file(s$path, s$dir, a$turn, a$file), error = function(e) e)
    if (inherits(r, "error")) notify(conditionMessage(r), "error")
    else notify(paste0(a$file, " \u5df2\u9084\u539f\u6210\u7b2c ", as.integer(a$turn), " \u8f2a\u4e4b\u524d\u7684\u5167\u5bb9\u3002"))
    restore_req(NULL)
  })

  # long runs handed to treehouse
  output$chat_jobs <- shiny::renderUI({
    s <- state()
    jobs_ui(s$dir)
  })
  shiny::observeEvent(input$chat_job, {
    if (!chat_ok) return(notify("\u5c0d\u8a71\u53ea\u80fd\u5f9e\u672c\u6a5f\u958b\u3002", "error"))
    a <- input$chat_job
    s <- state()
    f <- turn_files(s$dir, a$turn)$meta
    meta <- read_json_file(f)
    i <- as.integer(a$i)
    j <- meta$jobs[[i]]
    if (is.null(j) || !identical(j$state, "ask")) return()
    id <- tryCatch(job_start(s$path, j$cmd, a$turn), error = function(e) e)
    if (inherits(id, "error")) return(notify(conditionMessage(id), "error"))
    meta$jobs[[i]]$state <- "started"; meta$jobs[[i]]$id <- id
    write_json_file(meta, f)
    bump(bump() + 1)
  })
  shiny::observeEvent(input$chat_job_stop, {
    if (!chat_ok) return(notify("\u5c0d\u8a71\u53ea\u80fd\u5f9e\u672c\u6a5f\u958b\u3002", "error"))
    if (job_stop(cur()$path, input$chat_job_stop$id)) notify("\u5df2\u505c\u6b62\u80cc\u666f\u57f7\u884c\u3002")
    bump(bump() + 1)
  })

  shiny::observeEvent(input$chat_stop, {
    if (!chat_ok) return(notify("\u5c0d\u8a71\u53ea\u80fd\u5f9e\u672c\u6a5f\u958b\u3002", "error"))
    if (chat_cancel(cur()$path)) notify("\u5df2\u505c\u6b62\u3002")
    bump(bump() + 1)
  })

  shiny::observeEvent(input$chat_new, {
    if (!chat_ok) return(notify("\u5c0d\u8a71\u53ea\u80fd\u5f9e\u672c\u6a5f\u958b\u3002", "error"))
    p <- cur()
    if (chat_running(chat_dir(p$path))) return(notify("Claude \u9084\u5728\u505a\uff0c\u5148\u505c\u6b62\u6216\u7b49\u5b83\u505a\u5b8c\u3002", "warning"))
    chat_new_session(p$path)
    bump(bump() + 1)
    notify("\u4e0b\u4e00\u53e5\u6703\u958b\u59cb\u65b0\u7684\u5c0d\u8a71\u3002\u4e4b\u524d\u7684\u5167\u5bb9\u9084\u7559\u5728\u9801\u9762\u4e0a\u3002")
  })

  output$chat_settings <- shiny::renderUI({
    c <- cfg()
    htmltools::tagList(
      htmltools::p(class = "kit-hint", "\u5b58\u5728 ", htmltools::code(norm_path(chat_config_path())),
                   "\u3002\u6bcf\u500b\u5c08\u6848\u5171\u7528\u3002"),
      shiny::textInput("cfg_mentor", "mentor \u5916\u639b\u7684\u8cc7\u6599\u593e\uff08\u6709 .claude-plugin/ \u7684\u90a3\u500b\uff09",
                       c$mentor_plugin, width = "100%"),
      shiny::textInput("cfg_skills", "\u500b\u4eba skill \u7684\u8cc7\u6599\u593e", c$skills_dir, width = "100%"),
      shiny::textInput("cfg_model", "\u6a21\u578b\uff08\u7a7a\u767d\uff1d\u9810\u8a2d\uff1b\u53ef\u586b opus\u3001sonnet\u3001haiku\uff09", c$model, width = "320px"),
      shiny::selectInput("cfg_effort", "\u601d\u8003\u529b\u9053\uff08effort\uff09", width = "320px",
        choices = stats::setNames(chat_efforts, c("\u9810\u8a2d", chat_efforts[-1])), selected = c$effort, selectize = FALSE),
      shiny::numericInput("cfg_budget", "\u6bcf\u4e00\u8f2a\u6700\u591a\u82b1\u591a\u5c11\u7f8e\u5143", c$budget_usd, min = 0, step = 0.5, width = "320px"),
      shiny::checkboxInput("cfg_run_r", "\u5141\u8a31\u57f7\u884c R \u548c quarto\uff08Rscript\u3001quarto render\uff09\uff0c\u4e0d\u7528\u6bcf\u6b21\u554f", c$run_r),
      shiny::checkboxInput("cfg_web", "\u5141\u8a31\u4e0a\u7db2\u641c\u5c0b\u548c\u8b80\u7db2\u9801\uff0c\u4e0d\u7528\u6bcf\u6b21\u554f", c$web),
      shiny::textInput("cfg_claude", "claude \u7a0b\u5f0f\u7684\u8def\u5f91\uff08\u7a7a\u767d\uff1d\u81ea\u5df1\u627e\uff09", c$claude, width = "100%"),
      kitDesign::kit_button("cfg_save", "\u5132\u5b58\u8a2d\u5b9a"))
  })

  shiny::observeEvent(input$cfg_save, {
    if (!chat_ok) return(notify("\u5c0d\u8a71\u53ea\u80fd\u5f9e\u672c\u6a5f\u958b\u3002", "error"))
    mp <- trimws(input$cfg_mentor %||% "")
    if (nzchar(mp) && !dir.exists(file.path(path.expand(mp), ".claude-plugin")))
      return(notify("\u9019\u500b\u8cc7\u6599\u593e\u88e1\u6c92\u6709 .claude-plugin/\uff0c\u4e0d\u662f\u5916\u639b\u3002", "error"))
    res <- tryCatch({
      set_chat_config(mentor_plugin = mp, skills_dir = trimws(input$cfg_skills %||% ""),
                      model = trimws(input$cfg_model %||% ""),
                      effort = input$cfg_effort %||% "",
                      budget_usd = as.numeric(input$cfg_budget %||% 3),
                      web = isTRUE(input$cfg_web), run_r = isTRUE(input$cfg_run_r), claude = trimws(input$cfg_claude %||% ""))
      "ok"
    }, error = function(e) conditionMessage(e))
    if (!identical(res, "ok")) return(notify(res, "error"))
    cfg_version(cfg_version() + 1)
    notify("\u5df2\u5132\u5b58\u3002\u4e0b\u4e00\u53e5\u958b\u59cb\u7528\u65b0\u7684\u8a2d\u5b9a\u3002")
  })

  shiny::observeEvent(input$chat_terminal, {
    if (!chat_ok) return(notify("\u5c0d\u8a71\u53ea\u80fd\u5f9e\u672c\u6a5f\u958b\u3002", "error"))
    p <- cur()
    if (identical(p$state, "missing")) return(notify(project_state_text(p), "warning"))
    dir <- chat_dir(p$path)
    if (chat_running(dir)) return(notify("Claude \u9084\u5728\u9019\u88e1\u505a\uff0c\u5148\u505c\u6b62\u6216\u7b49\u5b83\u505a\u5b8c\uff0c\u518d\u5230\u7d42\u7aef\u6a5f\u63a5\u8457\u505a\u3002", "warning"))
    sid <- chat_state(dir)$session_id
    err <- open_terminal(p$path, sid, find_claude(cfg()))
    if (nzchar(err)) return(notify(paste0("\u958b\u4e0d\u4e86\u7d42\u7aef\u6a5f\uff1a", err, "\u3002\u53ef\u4ee5\u81ea\u5df1\u958b\u7d42\u7aef\u6a5f\uff0c\u8cbc\u4e0a\uff1a",
                                          terminal_command(p$path, sid, "claude")), "error"))
    notify(if (is.null(sid)) "\u5df2\u958b\u7d42\u7aef\u6a5f\uff0c\u5728\u9019\u500b\u5c08\u6848\u8cc7\u6599\u593e\u958b\u4e86\u65b0\u7684 Claude Code\u3002"
           else "\u5df2\u958b\u7d42\u7aef\u6a5f\uff0c\u63a5\u8457\u9019\u6bb5\u5c0d\u8a71\u3002\u5728\u7d42\u7aef\u6a5f\u8aaa\u7684\u8a71\u4e0d\u6703\u51fa\u73fe\u5728\u5074\u6b04\uff0c\u4f46\u6539\u5230\u7684\u6a94\u6848\u9019\u88e1\u770b\u5f97\u5230\u3002")
  })

  # Remote Control: the chat opens remotely and this panel locks
  remote_bump <- shiny::reactiveVal(0)
  remote_now <- shiny::reactive({
    remote_bump(); shiny::invalidateLater(tick_ms(input, 5000))
    p <- cur(); shiny::req(!identical(p$state, "missing"))
    dir <- chat_dir(p$path)
    if (!remote_active(dir)) return("")
    if (!chat_ok) return(as.character(remote_ui(remote_get(dir), remote_get(dir)$url)))
    url <- tryCatch(remote_url(dir, cfg()), error = function(e) NULL)
    tryCatch(remote_alive(dir, cfg()), error = function(e) NA)
    as.character(remote_ui(remote_get(dir), url))
  })
  remote_kept <- keep_if_changed(remote_now)
  output$chat_remote <- shiny::renderUI({
    x <- remote_kept(); if (length(x) && nzchar(x)) htmltools::HTML(x)
  })
  shiny::observeEvent(input$chat_remote_start, {
    if (!chat_ok) return(notify("\u5c0d\u8a71\u53ea\u80fd\u5f9e\u672c\u6a5f\u958b\u3002", "error"))
    p <- cur()
    if (identical(p$state, "missing")) return(notify(project_state_text(p), "warning"))
    shiny::showNotification("\u6b63\u5728\u958b\u653e\u9060\u7aef\u64cd\u4f5c\u2026", id = "th-remote-wait", duration = NULL)
    on.exit(shiny::removeNotification("th-remote-wait"))
    r <- tryCatch(remote_start(p$path, paste0("th-", p$name %||% basename(p$path)), cfg()),
                  error = function(e) structure(conditionMessage(e), class = "th_err"))
    if (inherits(r, "th_err")) return(notify(unclass(r), "error"))
    remote_bump(remote_bump() + 1)
    notify(paste0("\u5df2\u958b\u653e\u9060\u7aef\u64cd\u4f5c\uff1a\u5728\u5176\u4ed6\u96fb\u8166\u6216\u624b\u6a5f\u7684 Claude \u627e\u300c", r$name, "\u300d\u3002"))
  })
  shiny::observeEvent(input$remote_stop, {
    if (!chat_ok) return(notify("\u5c0d\u8a71\u53ea\u80fd\u5f9e\u672c\u6a5f\u958b\u3002", "error"))
    p <- cur()
    got <- tryCatch(remote_stop(p$path, cfg()), error = function(e) FALSE)
    remote_bump(remote_bump() + 1); bump(bump() + 1)
    if (isTRUE(got)) notify("\u6536\u56de\u4f86\u4e86\u3002\u4e0b\u4e00\u53e5\u6703\u63a5\u8457\u9060\u7aef\u8b1b\u7684\u5167\u5bb9\u3002")
    else if (identical(got, FALSE)) notify(paste0("\u6536\u56de\u4f86\u4e86\uff0c\u4f46\u6c92\u62ff\u5230\u9060\u7aef\u90a3\u6bb5\u5c0d\u8a71\uff1a",
      "\u4e0b\u4e00\u53e5\u5f9e\u6536\u56de\u524d\u7684\u5c0d\u8a71\u63a5\u8457\u8b1b\uff0c\u9060\u7aef\u8b1b\u904e\u7684\u5167\u5bb9 Claude \u4e0d\u6703\u8a18\u5f97\u3002"), "warning")
  })

  # the panel is hidden until opened; its parts must still render
  for (o in c("chat_remote", "chat_head", "chat_history", "chat_live", "chat_project", "chat_cost", "chat_settings", "chat_meta"))
    shiny::outputOptions(output, o, suspendWhenHidden = FALSE)
}

# Did a turn of this chat end in the last quiet_secs seconds? Then the
# folder's recent changes are Claude's from here.
recent_turn <- function(dir) {
  t <- chat_turns(dir)
  if (!length(t)) return(FALSE)
  m <- read_json_file(turn_files(dir, t[length(t)])$meta)
  if (identical(m$status, "running")) return(TRUE)
  end <- suppressWarnings(as.POSIXct(m$ended %||% "", format = "%Y-%m-%d %H:%M:%S"))
  !is.na(end) && difftime(Sys.time(), end, units = "secs") < quiet_secs + 5
}

# The subscription's weekly (and five-hour) usage, as last reported by
# Claude Code. It belongs to the account, so it shows for every project.
usage_line <- function(u, now = Sys.time()) {
  w <- u$windows
  if (!length(w)) return(htmltools::div(class = "th-ctx",
    "\u672c\u9031\u7528\u91cf\uff1a\u9001\u51fa\u4e00\u53e5\u5f8c\u624d\u77e5\u9053"))
  lab <- c(seven_day = "\u672c\u9031", seven_day_opus = "\u672c\u9031 Opus",
           seven_day_sonnet = "\u672c\u9031 Sonnet", five_hour = "5 \u5c0f\u6642")
  keys <- intersect(names(lab), names(w))
  htmltools::tagList(lapply(keys, function(k) {
    pct <- min(100, round(100 * as.numeric(w[[k]]$used %||% 0)))
    rs <- suppressWarnings(as.numeric(w[[k]]$resets))
    when <- if (is.finite(rs)) format(as.POSIXct(rs, origin = "1970-01-01"),
                                      if (k == "five_hour") "%H:%M" else "%m/%d %H:%M") else ""
    # the window has reset since: the old share no longer holds
    if (is.finite(rs) && rs <= as.numeric(now))
      return(htmltools::div(class = "th-ctx",
        htmltools::span(paste0(lab[[k]], "\u7528\u91cf")),
        htmltools::span(class = "kit-hint", paste0("\u5df2\u5728 ", when,
          " \u91cd\u7f6e\uff0c\u9001\u51fa\u4e0b\u4e00\u53e5\u5f8c\u66f4\u65b0"))))
    htmltools::div(class = "th-ctx",
      htmltools::span(paste0(lab[[k]], "\u7528\u91cf")),
      htmltools::div(class = paste("th-ctx-bar", if (pct >= 80) "th-ctx-high" else if (pct >= 50) "th-ctx-mid"),
        htmltools::span(style = sprintf("width:%d%%", pct))),
      htmltools::span(sprintf("%d%%", pct)),
      if (nzchar(when)) htmltools::span(class = "kit-hint", paste0(when, " \u91cd\u7f6e")))
  }),
  htmltools::div(class = "kit-hint", paste0("\u7528\u91cf\u662f ", substr(u$seen %||% "", 6, 16),
    " \u90a3\u4e00\u53e5\u7684\u6578\u5b57\uff08\u4efb\u4e00\u5c08\u6848\uff09\uff0c\u53ea\u6709\u9001\u51fa\u4e00\u53e5\u624d\u6703\u66f4\u65b0\uff1b",
    "\u5728 Claude app \u6216\u7d42\u7aef\u6a5f\u7528\u6389\u7684\u4e0d\u6703\u7b97\u9032\u4f86\u3002\u5c0d\u8a71\u6eff\u4e86\u6703\u81ea\u52d5\u58d3\u7e2e\u3002")))
}

# Which mentor the chat uses, from the same rule as the chat itself
mentor_note_ui <- function(found) {
  if (!nzchar(found[["kind"]])) return(htmltools::div(class = "th-firstprob",
    "\u6c92\u627e\u5230 mentor\uff1a\u5728 R \u88e1\u57f7\u884c ",
    htmltools::code("treehouse::treehouse_install_mentor()"), " \u5b89\u88dd\u3002"))
  htmltools::div(htmltools::tags$b("mentor\uff1a"), htmltools::code(found[["path"]]),
    if (found[["kind"]] == "plugin") "\uff08\u5916\u639b\uff09" else "\uff08skill \u8cc7\u6599\u593e\uff09")
}

# A reactive value that follows r() but changes only when r()'s value
# does, so outputs that read it are not drawn again for nothing.
keep_if_changed <- function(r) {
  v <- shiny::reactiveVal(NULL)
  shiny::observe({
    x <- r()
    if (!identical(x, shiny::isolate(v()))) v(x)
  })
  v
}
