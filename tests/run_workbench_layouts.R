# Run from the checkout root. Exercise the same parameter adapter and plotting
# calls used by the drawing page, including the final graphics device.
setwd("inst/app")
source("global.R")
shiny::isolate({
  registry <- registry_new()
  register_gallery_examples(registry)
  cases <- visual_layout_smoke_cases()
  native <- sub("^create_layout_", "", grep("^create_layout_", ls(.ggnetview_backend), value = TRUE))
  stopifnot(nrow(cases) == 68L, setequal(cases$layout, native))
  failures <- character()
  for (i in seq_len(nrow(cases))) {
    case <- cases[i, ]
    tryCatch({
      graph <- gallery_registry_item_by_name(registry, case$graph_name)$data
      settings <- list(layout = case$layout, layout_module = case$module, node_size = "Degree",
                       border = TRUE, border_color = "#FFFFFF", plot_line = TRUE, scale = TRUE)
      for (variant in c("default", "adjusted")) {
        if (variant == "adjusted") {
          settings <- c(settings, list(module_strength = 0.25, shrink = 0.9, jitter = TRUE,
            jitter_sd = 0.01, prevent_overlap = TRUE, overlap_padding = 0.15, iterations = 100,
            linlog = TRUE, strong_gravity = TRUE, scaling_ratio = 3, gravity = 0.125))
        }
        params <- visual_lab_params(settings, graph)
        result <- safe_plot_ggnetview(graph, params)
        if (!result$ok) stop(result$trace %||% result$message)
        path <- tempfile(fileext = ".png")
        withCallingHandlers(
          write_plot_png(result$value, path, width = 9, height = 7, dpi = 96),
          warning = function(w) message(case$layout, " (", variant, ") ", conditionMessage(w)))
        stopifnot(file.size(path) > 100L)
        cat("PASS", case$layout, variant, "\n")
      }
    }, error = function(e) {
      failures <<- c(failures, case$layout)
      cat("FAIL", case$layout, conditionMessage(e), "\n")
    })
  }
  if (length(failures)) stop("Layout failures: ", paste(failures, collapse = ", "))
  cat(nrow(cases), "layouts rendered successfully.\n")
})
