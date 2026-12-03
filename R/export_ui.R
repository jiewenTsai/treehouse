# The export tab's page and server part. The work is in export.R.

export_kind_labels <- c(
  review = "\u7d66\u81ea\u5df1\u548c\u6307\u5c0e\u6559\u6388\uff1a\u5168\u90e8\u6a94\u6848\uff0c\u52a0\u9a57\u6536\u6e05\u55ae",
  supplement = "\u6295\u7a3f\u88dc\u5145\u6750\u6599\uff1a\u53ea\u6709 report/ \u548c figures/\uff0c\u9644\u82f1\u6587 README"
)

export_ui <- function() {
  htmltools::tagList(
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

fmt_bytes <- function(x) {
  if (x < 1024) return(paste(x, "B"))
  if (x < 1024^2) return(sprintf("%.0f KB", x / 1024))
  sprintf("%.1f MB", x / 1024^2)
}
