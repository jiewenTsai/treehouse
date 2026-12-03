# Run treehouse on the four fixture projects, with a throwaway registry.
# Rscript dev/demo.R [port]
args <- commandArgs(trailingOnly = TRUE)
port <- if (length(args)) as.integer(args[1]) else as.integer(Sys.getenv("PORT", "8791"))
reg <- file.path(tempdir(), "treehouse-demo.yaml")
options(treehouse.registry = reg)
library(treehouse)
fx <- system.file("fixtures", package = "treehouse")
if (!nzchar(fx)) fx <- normalizePath("inst/fixtures")
for (n in c("p1-explore", "p2-decided", "p3-form", "p4-zh")) add_project(file.path(fx, n))
run_app(port = port, launch.browser = FALSE)
