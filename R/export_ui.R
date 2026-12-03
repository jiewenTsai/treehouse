# The export tab's page and server part. The work is in export.R.

export_kind_labels <- c(
  review = "\u7d66\u81ea\u5df1\u548c\u6307\u5c0e\u6559\u6388\uff1a\u5168\u90e8\u6a94\u6848\uff0c\u52a0\u9a57\u6536\u6e05\u55ae",
  supplement = "\u6295\u7a3f\u88dc\u5145\u6750\u6599\uff1a\u53ea\u6709 report/ \u548c figures/\uff0c\u9644\u82f1\u6587 README"
)

export_ui <- function() {
  htmltools::tagList(
    htmltools::h4(id = "th-word", "\u7d44\u88dd Word"),
    htmltools::p(class = "kit-hint",
      "\u7528 Quarto \u628a paper/main.qmd \u548c\u5b83 include \u7684\u6a94\u6848\u7d44\u6210\u4e00\u4efd Word\u3002\u5728\u66ab\u5b58\u8cc7\u6599\u593e\u88e1\u505a\uff0c\u5c08\u6848\u8cc7\u6599\u593e\u4e0d\u6703\u88ab\u6539\u52d5\u3002"),
    shiny::uiOutput("word_info"),
    shiny::uiOutput("word_lang_ui"),
    shiny::uiOutput("word_floats_ui"),
    shiny::downloadButton("word_docx", "\u7d44\u88dd\u4e26\u4e0b\u8f09 Word", class = "btn btn-sm btn-primary"),
    shiny::uiOutput("word_result"),
    htmltools::hr(),
    htmltools::h4("\u6253\u5305\u532f\u51fa"),
    htmltools::p(class = "kit-hint",
      "\u628a\u5c08\u6848\u6253\u5305\u6210\u4e00\u500b zip\uff0c\u4e0b\u8f09\u5230\u4f60\u7684\u96fb\u8166\u3002\u5c08\u6848\u8cc7\u6599\u593e\u672c\u8eab\u4e0d\u6703\u88ab\u6539\u52d5\u3002"),
    shiny::radioButtons("export_kind", NULL, width = "100%",
      choiceNames = unname(export_kind_labels), choiceValues = names(export_kind_labels)),
    shiny::uiOutput("export_info"),
    shiny::downloadButton("export_zip", "\u4e0b\u8f09 zip", class = "btn btn-sm btn-primary"),
    htmltools::hr(),
    htmltools::p(class = "kit-hint",
      "\u300c\u7d66\u81ea\u5df1\u548c\u6307\u5c0e\u6559\u6388\u300d\u7684 zip \u88e1\u6703\u9644\u9019\u4efd\u6e05\u55ae\u3002\u6709 \u26a0\ufe0f \u7684\u662f\u7a0b\u5f0f\u627e\u5230\u7684\u554f\u984c\uff0c\u2610 \u8981\u4f60\u81ea\u5df1\u770b\u904e\u624d\u80fd\u6253\u52fe\u3002"),
    htmltools::div(class = "th-sheet", shiny::uiOutput("export_sheet"))
  )
}

export_server <- function(input, output, session, cur) {
  ok <- local_request(session$request)
  kind <- shiny::reactive(if (identical(input$export_kind, "supplement")) "supplement" else "review")

  output$export_info <- shiny::renderUI({
    p <- cur(); shiny::req(p$state == "ok")
    files <- export_files(p$path, kind())
    size <- sum(file.size(file.path(p$path, files)), na.rm = TRUE)
    warn <- export_warnings(p$path, kind())
    htmltools::tagList(
      htmltools::p(sprintf("\u6703\u6253\u5305 %d \u500b\u6a94\u6848\uff0c\u5171 %s\u3002", length(files), fmt_bytes(size))),
      if (length(warn)) htmltools::tags$ul(class = "th-warn",
        lapply(warn, function(w) htmltools::tags$li(paste("\u26a0\ufe0f", w)))),
      if (!ok) htmltools::p(class = "th-warn", "\u53ea\u80fd\u5f9e\u9019\u53f0\u96fb\u8166\u4e0b\u8f09\u3002"))
  })

  output$export_sheet <- shiny::renderUI({
    p <- cur(); shiny::req(p$state == "ok")
    safe_markdown(check_sheet(p$path))
  })

  word_done <- shiny::reactiveVal(NULL)
  apa_bump <- shiny::reactiveVal(0)
  # found once per session, outside the reactive graph: looking for quarto
  # starts a process per copy
  qcache <- new.env()
  quarto <- function() {
    if (is.null(qcache$q)) {
      b <- quarto_bin()
      qcache$q <- list(bin = b, version = if (nzchar(b)) quarto_version(b) else "")
    }
    qcache$q
  }
  bin <- function() quarto()$bin

  output$word_info <- shiny::renderUI({
    p <- cur(); shiny::req(p$state == "ok"); apa_bump()
    b <- bin()
    has_main <- file.exists(file.path(p$path, "paper", "main.qmd"))
    v <- apaquarto_version(p$path)
    fmt <- if (has_main) word_format(file.path(p$path, "paper", chosen_main())) else ""
    want_apa <- identical(fmt, "apaquarto")
    htmltools::tagList(
      htmltools::tags$ul(
        htmltools::tags$li(if (nzchar(b)) paste0("Quarto ", quarto()$version, "\uff1a", b)
                           else htmltools::span(class = "th-warn", "\u26a0\ufe0f \u627e\u4e0d\u5230 Quarto\u3002\u88dd\u4e86 Positron\u3001RStudio \u6216 Quarto \u5c31\u6709\u3002")),
        htmltools::tags$li(if (nzchar(v)) paste0("apaquarto ", v, "\uff08paper/_extensions\uff09")
                           else if (want_apa) htmltools::span(class = "th-warn", "\u26a0\ufe0f main.qmd \u8981\u7528 apaquarto\uff0c\u4f46\u9019\u500b\u5c08\u6848\u9084\u6c92\u6709\u3002")
                           else "apaquarto\uff1a\u9019\u4efd\u7a3f\u5b50\u7528\u4e0d\u5230"),
        if (has_main) htmltools::tags$li(paste0("\u683c\u5f0f\uff1a", word_format_labels[[fmt]], "\u3002")),
        lang_check_li(p, fmt),
        if (!has_main) htmltools::tags$li(class = "th-warn", "\u26a0\ufe0f \u9084\u6c92\u6709 paper/main.qmd\uff0c\u5f62\u6210\u671f\u7b2c 3 \u6b65\u624d\u6703\u5efa\u3002")),
      if (!nzchar(v) && nzchar(b) && ok && !identical(fmt, "bep-zh"))
        shiny::actionButton("apa_add", "\u4e0b\u8f09 apaquarto\uff08\u6700\u65b0\u7248\uff09", class = "btn btn-sm"))
  })

  # which language to assemble: the draft (main.qmd) or a translation;
  # a missing language gets a button that asks Claude for it
  vers <- shiny::reactive({ p <- cur(); shiny::req(p$state == "ok"); manuscript_versions(p$path) })
  output$word_lang_ui <- shiny::renderUI({
    p <- cur(); v <- vers(); shiny::req(nrow(v))
    missing <- setdiff(c("zh", "en"), v$code)
    htmltools::tagList(
      shiny::radioButtons("word_main", "\u8f38\u51fa\u8a9e\u8a00", width = "100%",
        choiceNames = paste0(vapply(v$code, lang_name, ""),
                             ifelse(v$original, "\uff08\u539f\u7a3f\uff09", "\uff08\u5c0d\u7167\u7a3f\uff0c"),
                             ifelse(v$original, "", paste0(v$file, "\uff09"))),
        choiceValues = v$file, selected = v$file[1]),
      lapply(missing, function(code) htmltools::div(class = "th-lang-missing",
        htmltools::span(class = "kit-hint", paste0("\u9084\u6c92\u6709", lang_name(code), "\u5c0d\u7167\u7a3f\u3002")),
        htmltools::tags$button(type = "button", class = "btn btn-sm th-step-btn",
          `data-prompt` = translate_prompt(code), title = translate_prompt(code),
          paste0("\u8acb Claude \u7ffb\u6210", lang_name(code))))))
  })
  chosen_main <- shiny::reactive({
    v <- vers()
    if (!is.null(input$word_main) && input$word_main %in% v$file) input$word_main else "main.qmd"
  })

  # where figures and tables go; starts from main.qmd (floatsintext)
  output$word_floats_ui <- shiny::renderUI({
    p <- cur(); shiny::req(p$state == "ok")
    main <- file.path(p$path, "paper", chosen_main())
    shiny::req(file.exists(main))
    fmt <- word_format(main)
    shiny::radioButtons("word_floats", "\u5716\u8868\u4f4d\u7f6e", width = "100%",
      choiceNames = c(word_floats_labels(fmt), "\u653e\u5728\u6587\u4e2d\uff1a\u7b2c\u4e00\u6b21\u63d0\u5230\u5b83\u7684\u6bb5\u843d\u5f8c\u9762"),
      choiceValues = c("pages", "text"), selected = word_floats(main))
  })

  shiny::observeEvent(input$apa_add, {
    if (!ok) return(notify("\u53ea\u80fd\u5f9e\u9019\u53f0\u96fb\u8166\u64cd\u4f5c\u3002", "error"))
    p <- cur(); shiny::req(p$state == "ok")
    r <- shiny::withProgress(message = "\u4e0b\u8f09 apaquarto\u2026", value = 0.5, add_apaquarto(p$path, bin()))
    notify(r$message, if (r$ok) "message" else "error")
    apa_bump(apa_bump() + 1)
  })

  output$word_result <- shiny::renderUI({
    d <- word_done(); shiny::req(d)
    if (!length(d$problems)) return(htmltools::p(paste0("\u2705 ", d$time, " \u7d44\u88dd\u5b8c\u6210\uff0cQuarto \u6c92\u6709\u56de\u5831\u554f\u984c\u3002")))
    htmltools::tagList(
      htmltools::p(paste0(d$time, " \u7d44\u88dd\u5b8c\u6210\uff0c\u4f46 Quarto \u56de\u5831\u4e86\u9019\u4e9b\u554f\u984c\uff0cWord \u88e1\u76f8\u95dc\u7684\u5730\u65b9\u53ef\u80fd\u4e0d\u5c0d\uff1a")),
      htmltools::tags$ul(class = "th-warn",
        lapply(d$problems, function(w) htmltools::tags$li(paste("\u26a0\ufe0f", w)))))
  })

  output$word_docx <- shiny::downloadHandler(
    filename = function() {
      p <- cur()
      v <- vers(); code <- v$code[match(chosen_main(), v$file)]
      paste0(basename(p$path), if (!is.na(code)) paste0("-", code), "-", format(Sys.Date(), "%Y%m%d"), ".docx")
    },
    content = function(file) {
      if (!ok) stop("only from this computer")
      p <- cur()
      fl <- if (identical(input$word_floats, "text")) "text" else if (identical(input$word_floats, "pages")) "pages" else NULL
      r <- tryCatch(assemble_word(p$path, file, bin(), floats = fl, main = chosen_main()),
                    error = function(e) e)
      if (inherits(r, "error")) {
        notify(conditionMessage(r), "error")
        stop(conditionMessage(r))
      }
      word_done(list(problems = r$problems, time = format(Sys.time(), "%H:%M")))
    },
    contentType = "application/vnd.openxmlformats-officedocument.wordprocessingml.document"
  )

  output$export_zip <- shiny::downloadHandler(
    filename = function() {
      p <- cur()
      paste0(basename(p$path), "-", kind(), "-", format(Sys.Date(), "%Y%m%d"), ".zip")
    },
    content = function(file) {
      if (!ok) stop("only from this computer")
      p <- cur()
      export_project(p$path, file, kind())
    },
    contentType = "application/zip"
  )
}

# the "one per page" choice, by format
word_floats_labels <- function(fmt) {
  switch(fmt,
    "bep-zh" = "\u4e00\u9801\u4e00\u500b\uff0c\u653e\u5728\u53c3\u8003\u6587\u737b\u524d",
    apaquarto = "\u4e00\u9801\u4e00\u500b\uff0c\u653e\u5728\u53c3\u8003\u6587\u737b\u5f8c",
    "\u4e00\u9801\u4e00\u500b")
}

fmt_bytes <- function(x) {
  if (x < 1024) return(paste(x, "B"))
  if (x < 1024^2) return(sprintf("%.0f KB", x / 1024))
  sprintf("%.1f MB", x / 1024^2)
}

# The writing language plan.md names against main.qmd's lang: a Chinese
# plan with an English main.qmd (or the reverse) is caught here, before the
# Word file is made. Translations are separate files, so they do not count.
lang_check_li <- function(p, fmt) {
  planned <- manuscript_lang(p)
  x <- grep("^(Writing|Manuscript) language:", p$plan$raw %||% character(), value = TRUE)[1]
  if (is.na(x) || grepl("^\\[", trimws(sub("^[^:]*:", "", x))))
    return(htmltools::tags$li(class = "th-warn",
      "\u26a0\ufe0f plan.md \u9084\u6c92\u5beb\u5beb\u4f5c\u8a9e\u8a00\uff08Writing language\uff09\uff1a\u683c\u5f0f\u53ea\u770b main.qmd \u7684 lang\u3002"))
  main <- file.path(p$path, "paper", "main.qmd")
  ml <- if (file.exists(main)) front_matter(main)$lang else NULL
  ml <- if (is.null(ml)) "en" else as.character(ml)[1]
  if (!file.exists(main) || identical(lang_code(planned), lang_code(ml)))
    return(htmltools::tags$li(paste0("\u5beb\u4f5c\u8a9e\u8a00\uff1a", lang_label(planned), "\uff08plan.md\uff09")))
  htmltools::tags$li(class = "th-warn", paste0("\u26a0\ufe0f plan.md \u8aaa\u7a3f\u5b50\u7528", lang_label(planned),
    "\u5beb\uff0c\u4f46 main.qmd \u7684 lang \u4e0d\u662f\u3002\u8acb Claude \u628a main.qmd \u7684 lang \u6539\u6210\u548c plan.md \u4e00\u6a23\u3002"))
}
