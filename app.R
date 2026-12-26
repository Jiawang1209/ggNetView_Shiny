# Shiny loads app.R inside its own runner. Returning the app object there
# avoids nested runApp() calls. Direct Rscript launch still opens a browser.
app_dir <- file.path("inst", "app")
if (!dir.exists(app_dir)) stop("请从 ggNetView_Shiny 项目根目录启动。", call. = FALSE)
if (sys.nframe() == 0L) {
  shiny::runApp(app_dir, launch.browser = TRUE)
} else {
  shiny::shinyAppDir(app_dir)
}
