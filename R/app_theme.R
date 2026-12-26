# Lettering, outline and background sampled from ggNetView's hex sticker.
app_brand <- list(berry = "#AE017E", plum = "#7A0177", blush = "#FFF0F3")

app_bs_theme <- function() {
  bslib::bs_theme(
    version = 5, primary = app_brand$berry, secondary = "#726270", success = "#197568",
    "link-color" = app_brand$berry, "link-hover-color" = app_brand$plum,
    "primary-bg-subtle" = app_brand$blush, "body-color" = "#302432",
    "border-color" = "#EADFE5", "input-border-color" = "#D9CCD5",
    "focus-ring-opacity" = 0.18,
    base_font = bslib::font_collection("-apple-system", "BlinkMacSystemFont",
      "Segoe UI", "PingFang SC", "Microsoft YaHei", "sans-serif")
  )
}

#' Categorical module color palette (from the ggNetView logo)
#'
#' @return A named character vector of 8 hex colors.
#' @keywords internal
app_module_palette <- function() {
  c(
    yellow = "#F2CB39",
    purple = "#B677B5",
    orange = "#FA9E48",
    blue   = "#72B0D8",
    red    = "#F78080",
    teal   = "#54BDAF",
    pink   = "#E692B9",
    green  = "#9BC858"
  )
}
