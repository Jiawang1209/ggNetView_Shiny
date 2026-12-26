# Run in the checkout root after any updates to the example recipes.
setwd("inst/app")
source("global.R")
dir.create("www/gallery", showWarnings = FALSE)
shiny::isolate({
  reg <- registry_new()
  register_gallery_examples(reg)
  for (key in gallery_recipe_manifest()$recipe) {
    result <- run_gallery_recipe(reg, key)
    if (!result$ok) stop(key, ": ", result$trace %||% result$message)
    figures <- Filter(is_plot_item, result$value$items)
    if (length(figures)) {
      ggplot2::ggsave(file.path("www/gallery", paste0(key, ".png")), figures[[1]]$data,
                      device = "png", width = 9, height = 6, dpi = 60, bg = "white")
    }
  }
})
