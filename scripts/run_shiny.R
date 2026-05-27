#!/usr/bin/env Rscript
args <- commandArgs(trailingOnly = TRUE)
port <- as.integer(args[1])
host <- args[2]
if (length(port) == 0 || is.na(port)) port <- 3842L
if (length(host) == 0 || host == "") host <- "127.0.0.1"

app_dir <- dirname(dirname(normalizePath("scripts/run_shiny.R")))
setwd(app_dir)

if (!requireNamespace("shiny", quietly = TRUE)) {
  stop("请先安装 shiny: install.packages('shiny')")
}

shiny::runApp(app_dir, host = host, port = port, launch.browser = FALSE)
