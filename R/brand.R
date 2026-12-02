# Dracula palette (https://draculatheme.com): background #282a36, current
# line #44475a, foreground #f8f8f2, comment #6272a4, cyan #8be9fd, green
# #50fa7b, orange #ffb86c, pink #ff79c6, purple #bd93f9, red #ff5555,
# yellow #f1fa8c.
dracula <- c(bg = "#282a36", line = "#44475a", fg = "#f8f8f2",
             comment = "#6272a4", cyan = "#8be9fd", green = "#50fa7b",
             orange = "#ffb86c", pink = "#ff79c6", purple = "#bd93f9",
             red = "#ff5555", yellow = "#f1fa8c", darker = "#21222c",
             darkest = "#191a21")

#' The treehouse brand for kitDesign
#'
#' kitDesign supplies the components and layout; this sets treehouse's own
#' logo and the Dracula colours. kitDesign is light-only, so the dark parts
#' it cannot express (text on colour blocks, borders, shadows) are set in
#' `dracula_css`.
#' @keywords internal
treehouse_brand <- function() {
  f <- function(x) system.file("brand", x, package = "treehouse")
  d <- dracula
  kitDesign::kit_brand(
    "treehouse",
    logo = f("treehouse-logo.svg"),
    mark = f("treehouse-mark.svg"),
    logo_alt = "treehouse \u6a19\u8a8c",
    colors = list(ink = d[["fg"]], page = d[["bg"]], card = d[["darker"]],
                  accent = d[["cyan"]], accent_light = "#343746",
                  primary = d[["cyan"]], primary_hover = "#a4f0ff",
                  success = d[["green"]], warning = d[["yellow"]],
                  danger = d[["red"]], info = d[["cyan"]])
  )
}

# Fonts: Noto Sans TC for Chinese; DM Sans for Latin text (a clean
# geometric sans close to Claude's interface face); JetBrains Mono for code.
# They are bundled in inst/www/fonts (SIL OFL), so nothing is fetched from
# the internet; system fonts follow as a fallback on every platform.
font_link <- function() {
  htmltools::htmlDependency(
    "treehouse-fonts", as.character(utils::packageVersion("treehouse")),
    src = system.file("www", package = "treehouse"),
    stylesheet = "fonts.css", all_files = TRUE)
}

font_sans <- paste("'TH DM Sans'", "'TH Noto Sans TC'", "'PingFang TC'",
                   "'Microsoft JhengHei'", "'Noto Sans CJK TC'", "system-ui",
                   "sans-serif", sep = ", ")
font_mono <- paste("'TH JetBrains Mono'", "'TH Noto Sans TC'", "Menlo", "Consolas",
                   "'DejaVu Sans Mono'", "monospace", sep = ", ")

# Restrained dark: neutral surfaces, Dracula colours only as thin accents,
# text and state colours. No large saturated blocks.
dracula_css <- "
:root {
  --th-on: #282a36;
  --th-edge: #44475a;
  --th-raise: #343746;
  --th-muted: #a3a8c3;
  --nb-border: 1.5px solid var(--th-edge);
  --nb-shadow: 3px 3px 0 0 #191a21;
  --nb-shadow-sm: 2px 2px 0 0 #191a21;
  --bs-body-color: #f8f8f2;
  --bs-body-bg: #282a36;
  --bs-border-color: #44475a;
  --bs-font-sans-serif: FONT_SANS;
  --bs-body-font-family: FONT_SANS;
  --bs-font-monospace: FONT_MONO;
}
html, body, button, input, select, textarea, .selectize-input, .selectize-dropdown,
h1, h2, h3, h4, h5, h6, .btn, .nav-link {
  font-family: FONT_SANS !important;
}
code, pre, kbd, .kit-code, .kit-mono { font-family: FONT_MONO !important; }
code { color: #ff79c6; background: transparent; }
body { color: #f8f8f2; background: #282a36; }
h4, h5 { color: #f8f8f2; }
.kit-hint, .text-muted, .th-sub { color: var(--th-muted) !important; }

/* header: a dark bar with a thin cyan line, not a colour block */
.kit-header { background: #21222c !important; border: 1.5px solid var(--th-edge) !important;
  border-bottom: 3px solid #8be9fd !important; box-shadow: none !important; }
.kit-header, .kit-header * { color: #f8f8f2 !important; }
.kit-header .kit-subtitle, .kit-header small, .kit-header .kit-version { color: var(--th-muted) !important; }

/* tabs: dark, the current one raised with a cyan underline */
.nav-tabs .nav-link { background: #21222c !important; color: var(--th-muted) !important;
  border: 1.5px solid var(--th-edge) !important; box-shadow: none !important; }
.nav-tabs .nav-link:hover { color: #f8f8f2 !important; border-color: #6272a4 !important; }
.nav-tabs .nav-link.active, .nav-tabs .nav-link.active:hover {
  background: var(--th-raise) !important; color: #f8f8f2 !important;
  border-color: #6272a4 !important; box-shadow: inset 0 -3px 0 #8be9fd !important; }
.kit-navgroup-label { color: var(--th-muted) !important; }

/* buttons */
.btn { box-shadow: none !important; border: 1.5px solid var(--th-edge) !important; }
.btn-default, .btn-secondary, .btn-outline-secondary { background: var(--th-raise) !important; color: #f8f8f2 !important; }
.btn-default:hover, .btn-secondary:hover { border-color: #8be9fd !important; }
.btn-primary, .btn-success { background: #8be9fd !important; color: var(--th-on) !important; border-color: #8be9fd !important; }
.btn-danger { background: transparent !important; color: #ff5555 !important; border-color: #ff5555 !important; }

/* inputs */
.form-control, .selectize-input, .selectize-dropdown { background: #21222c !important; color: #f8f8f2 !important;
  border: 1.5px solid var(--th-edge) !important; box-shadow: none !important; }
.selectize-input input { color: #f8f8f2 !important; }
.selectize-dropdown .active { background: var(--th-raise) !important; color: #f8f8f2 !important; }
label, .control-label { color: #f8f8f2; }

/* callouts and status: a tinted dark card with a coloured left edge */
.alert, .kit-callout, .kit-status { background: #21222c !important; color: #f8f8f2 !important;
  border: 1.5px solid var(--th-edge) !important; border-left-width: 4px !important; box-shadow: none !important; }
.alert *, .kit-callout *, .kit-status * { color: inherit; }
.alert-info, .kit-callout:not(.kit-callout-warn) { border-left-color: #8be9fd !important; }
.alert-success { border-left-color: #50fa7b !important; }
.alert-warning, .kit-callout-warn, .alert.kit-callout-warn { border-left-color: #f1fa8c !important;
  background: rgba(241, 250, 140, 0.06) !important; }
.kit-callout-warn strong { color: #f1fa8c !important; }
.alert-danger { border-left-color: #ff5555 !important; }

/* tables */
.table, .table > :not(caption) > * > * { color: #f8f8f2; background-color: transparent; border-color: var(--th-edge); }
table.dataTable thead th, .table > thead > tr > th { background: var(--th-raise) !important; color: #f8f8f2 !important;
  border-color: var(--th-edge) !important; }
table.dataTable tbody tr > * { background-color: #21222c !important; box-shadow: none !important; color: #f8f8f2 !important;
  border-color: var(--th-edge) !important; }
table.dataTable tbody tr:nth-child(odd) > * { background-color: #282a36 !important; }
table.dataTable tbody tr:hover > * { background-color: var(--th-raise) !important; }
.dataTables_wrapper, .dataTables_wrapper * { color: #f8f8f2; }
.dataTables_wrapper .dt-paging-button.current, .dataTables_wrapper .kit-dt-foot .dt-paging-button.current {
  background: var(--th-raise) !important; border-color: #8be9fd !important; }

/* checklists */
.kit-checklist, .kit-checklist * { color: #f8f8f2; }
.kit-check-text span { color: var(--th-muted) !important; }
.kit-check { border-color: var(--th-edge) !important; }

/* the project path is information, not code to copy: keep it quiet */
.kit-scopebar code { color: var(--th-muted); }

/* places where kitDesign's light theme still showed through */
:root { color-scheme: dark; }
.table { --bs-table-bg: transparent; --bs-table-color: #f8f8f2;
  --bs-table-striped-bg: #2c2e3b; --bs-table-striped-color: #f8f8f2;
  --bs-table-hover-bg: #343746; --bs-table-hover-color: #f8f8f2; }
.dataTables_wrapper .paginate_button, .dataTables_wrapper .dataTables_paginate .paginate_button {
  background: #21222c !important; color: #f8f8f2 !important; border: 1.5px solid var(--th-edge) !important; box-shadow: none !important; }
.dataTables_wrapper .paginate_button.current, .dataTables_wrapper .dataTables_paginate .paginate_button.current {
  background: var(--th-raise) !important; border-color: #8be9fd !important; color: #f8f8f2 !important; }
.dataTables_wrapper .paginate_button.disabled { opacity: .4; }
pre.th-raw { background: #21222c !important; color: #f8f8f2 !important; border: 1.5px solid var(--th-edge);
  border-radius: 8px; padding: 16px; font-size: .85rem; line-height: 1.6; }
.kit-details summary, details > summary { color: var(--th-muted) !important; }
.kit-scopebar, .kit-scopebar * { color: var(--th-muted); }
.kit-scopebar strong { color: #f8f8f2; }
:focus-visible { outline: 2px solid #f8f8f2 !important; outline-offset: 2px; }

/* the next step is the line to see first */
.th-nextstep { font-size: 1rem; color: #f8f8f2; border-left: 4px solid #8be9fd;
  background: #21222c; padding: 10px 14px; border-radius: 6px; margin: 4px 0 12px 0; }
.th-nextstep b { color: #8be9fd; margin-right: 6px; }
.th-busy { color: #8be9fd; font-size: .85rem; }
.th-new { display: inline-block; font-size: .75rem; padding: 0 8px; border-radius: 999px;
  border: 1.5px solid #8be9fd; color: #8be9fd; margin-left: 6px; }
.th-firstprob { color: #f1fa8c; font-size: .85rem; margin-top: 4px; }

/* report checklist: a pass is green, a gap is yellow */
.kit-check.ok .kit-check-mark { color: #50fa7b !important; }
.kit-check.todo .kit-check-mark { color: #f1fa8c !important; }

@media (max-width: 768px) {
  .kit-header img { width: 40px; height: auto; }
  .kit-header .kit-version { display: none; }
  .kit-navgroups, .kit-navgroups ul { flex-wrap: wrap; }
}
table.dataTable td, table.dataTable.nowrap td { white-space: normal !important; max-width: 48ch; overflow-wrap: break-word; }
/* date, type, part and who stay on one line; what and why wrap */
table.dataTable td:nth-child(-n+3), table.dataTable td:nth-child(6) { white-space: nowrap !important; }

.modal-content { background: #282a36; color: #f8f8f2; border: 1.5px solid #6272a4; }
.kit-scopebar { border-bottom-color: var(--th-edge) !important; }
.shiny-notification { background: var(--th-raise); color: #f8f8f2; border: 1.5px solid #6272a4; }
details > summary { color: #f8f8f2; }

/* treehouse parts */
.th-card { background: #21222c; border: 1.5px solid var(--th-edge); box-shadow: none; }
.th-card:hover { border-color: #8be9fd; transform: none; box-shadow: none; }
.th-tree, .th-fig { border: 1.5px solid var(--th-edge); background: #21222c; }
.th-phase { background: var(--th-raise); border: none; color: #f8f8f2; }
.th-chip { background: transparent; border: 1.5px solid var(--th-edge); color: var(--th-muted); }
.th-chip-ok { border-color: #50fa7b; color: #50fa7b; background: transparent; }
.th-chip-fail { border-color: #ff5555; color: #ff5555; background: transparent; }
.th-chip-other { border-color: #f1fa8c; color: #f1fa8c; background: transparent; }
.th-chip-none { border-style: dashed; color: var(--th-muted); }
.th-cd-track { background: var(--th-raise); border: none; }
.th-cd-fill { background: #a3a8c3; }
.th-cd-late .th-cd-fill { background: #f1fa8c; }
.th-cd-over .th-cd-fill { background: #ff5555; }
.th-cd-mark { background: #282a36; opacity: 1; }
.th-cd-msg { color: #f1fa8c; }
.th-warn { color: #f1fa8c; }
.th-legend i { border-width: 2px; }
"

theme_css <- function() {
  gsub("FONT_MONO", font_mono, gsub("FONT_SANS", font_sans, dracula_css, fixed = TRUE), fixed = TRUE)
}
