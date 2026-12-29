# Do not use pkgload::load_all() here. This checkout also contains legacy R sources.
source("tools/workbench_backend.R")
invisible(workbench_backend())
args <- commandArgs(trailingOnly = TRUE)
pattern <- if (length(args)) args[[1]] else "^(app-|workbench-|shiny-|launch$)"
results <- testthat::test_dir("tests/testthat", filter = pattern,
  load_package = "none", reporter = "summary", stop_on_failure = FALSE)
totals <- colSums(as.data.frame(results)[, c("passed", "failed", "error", "skipped", "warning")])
print(totals)
if (any(totals[c("failed", "error")] > 0)) quit(status = 1L)
