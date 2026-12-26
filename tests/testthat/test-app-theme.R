test_that("app_module_palette returns 8 named hex colors", {
  source(test_path("../../R/app_theme.R"))
  pal <- app_module_palette()
  expect_length(pal, 8)
  expect_true(!is.null(names(pal)))
  expect_true(all(grepl("^#[0-9A-Fa-f]{6}$", pal)))
  expect_true(all(c("red", "teal", "purple") %in% names(pal)))
})

test_that("Bootstrap uses the ggNetView hex sticker lettering, outline and background", {
  source(test_path("../../R/app_theme.R"))
  theme <- app_bs_theme()
  expect_s3_class(theme, "bs_theme")
  vars <- bslib::bs_get_variables(theme, c("primary", "link-hover-color", "primary-bg-subtle"))
  expect_equal(tolower(unname(vars)), c("#ae017e", "#7a0177", "#fff0f3"))
})
