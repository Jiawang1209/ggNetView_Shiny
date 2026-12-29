# Build the Shiny source distribution separately from the legacy R package.
# Run at the checkout root, with the desired new ZIP file as the only argument.
main <- function() {
  args <- commandArgs(trailingOnly = TRUE)
  stopifnot(length(args) == 1L, grepl("[.]zip$", args, ignore.case = TRUE))
  out <- file.path(normalizePath(dirname(args), mustWork = TRUE), basename(args))
  if (file.exists(out)) stop("目标文件已存在，请通过 OUT 指定新路径。", call. = FALSE)
  stage <- tempfile("workbench-")
  folder <- "ggNetView-Shiny-0.5.0"
  target <- file.path(stage, folder)
  dir.create(target, recursive = TRUE)
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  catalog <- readRDS("inst/extdata/layout_atlas.rds")$catalog
  images <- unlist(lapply(catalog, function(entry) vapply(entry, `[[`, "", "image")), use.names = FALSE)
  stopifnot(length(catalog) == 68L, length(unique(images)) == 74L)
  files <- c(
    "app.R", "run_app.command", "WORKBENCH.md", "LICENSE", "LICENSE.md",
    "README.md", "README.Rmd",
    paste0("man/figures/README-", c("workbench", "editor", "atlas", "layouts-1", "stability", "compare"), ".png"),
    "R/_disable_autoload.R",
    setdiff(list.files("R", pattern = "^app_.*[.]R$", full.names = TRUE),
            c("R/app_release_evidence.R", "R/app_smoke_coverage.R")),
    "inst/app/report-template.docx", "tools/build_report_template.py",
    paste0("inst/app/", c("global", "server", "ui"), ".R"),
    list.files("inst/app/modules", pattern = "^mod_.*[.]R$", full.names = TRUE),
    paste0("inst/app/www/", c("icons.svg", "lucide.LICENSE.txt", "ggnetview-logo-192.png",
                              "ggnetview-icon-96.png", "styles.css", "workbench.js")),
    list.files("inst/app/www/gallery", pattern = "^[a-z0-9_]+[.]png$", full.names = TRUE),
    file.path("inst/app/www/atlas", images),
    "inst/extdata/layout_atlas.rds", "tools/build_layout_atlas.R",
    "inst/extdata/workbench_demo.rds", "inst/extdata/example_matrix.csv",
    list.files("inst/extdata", pattern = "^phase2_example_.*[.]csv$", full.names = TRUE),
    "tools/workbench_backend.R", "tools/build_workbench_demo.R", "tools/build_workbench_gallery.R",
    "tests/run_shiny_app_startup.R", "tests/run_workbench_browser.R", "tests/run_workbench_layouts.R"
  )
  for (d in setdiff(unique(dirname(files)), ".")) {
    dir.create(file.path(target, d), recursive = TRUE, showWarnings = FALSE)
  }
  paths <- file.path(target, files)
  stopifnot(all(file.copy(files, paths, copy.mode = FALSE)))
  Sys.chmod(paths, "0644")
  Sys.chmod(file.path(target, "run_app.command"), "0755")
  stopifnot(identical(unname(tools::md5sum(files)), unname(tools::md5sum(paths))))
  zip::zip(out, files = folder, root = stage, mode = "mirror", include_directories = FALSE)
  stopifnot(setequal(zip::zip_list(out)$filename, file.path(folder, files)))
  cat(length(files), "files in", out, "\n")
}
main()
