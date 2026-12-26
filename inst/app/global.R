suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(DT)
  library(ggplot2)
  library(igraph)
})

app_root <- normalizePath(file.path("..", ".."), mustWork = TRUE)
options(ggnetview.app_root = app_root)
# Deliberately resolve the installed package, never the 0.2.0 R files in this checkout.
if (!requireNamespace("ggNetView", quietly = TRUE) ||
    getNamespaceVersion("ggNetView") != "0.3.0") {
  stop("请在当前 R 环境中安装 ggNetView 0.3.0，并重启 R。请勿从 Shiny 目录安装旧版包。", call. = FALSE)
}
.ggnetview_backend <- asNamespace("ggNetView")
backend_version <- as.character(getNamespaceVersion(.ggnetview_backend))

app_limit_mb <- function(key, default) {
  value <- suppressWarnings(as.numeric(Sys.getenv(key)))
  if (is.finite(value) && value > 0) value else default
}
upload_limit_mb <- app_limit_mb("GGNETVIEW_SHINY_MAX_UPLOAD_MB", 500)
options(shiny.maxRequestSize = upload_limit_mb * 1024^2)
if (exists("mem.maxVSize", mode = "function") && nzchar(Sys.getenv("GGNETVIEW_SHINY_MAX_VSIZE_MB"))) {
  mem.maxVSize(app_limit_mb("GGNETVIEW_SHINY_MAX_VSIZE_MB", mem.maxVSize()))
}

manual_paths <- c(file.path(dirname(app_root), "ggNetView-manual", "docs"),
                  file.path(app_root, "package/ggNetView-manual/docs"))
manual_docs_dir <- manual_paths[file.exists(file.path(manual_paths, "index.html"))][1L]
manual_available <- !is.na(manual_docs_dir)
if (manual_available) shiny::addResourcePath("manual", manual_docs_dir)

# Load each adapter once, into the application's environment. Keep globalenv clean.
app_helper_files <- list.files(file.path(app_root, "R"), pattern = "^app_.*[.]R$", full.names = TRUE)
for (helper_file in app_helper_files) sys.source(helper_file, envir = environment())
options(spinner.color = app_brand$berry)
module_files <- list.files("modules", pattern = "^mod_.*[.]R$", full.names = TRUE)
for (module_file in module_files) sys.source(module_file, envir = environment())

workbench_demo <- readRDS(file.path(app_root, "inst", "extdata", "workbench_demo.rds"))
