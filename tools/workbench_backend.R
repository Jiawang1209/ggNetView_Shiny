# Shared by the app, fixture generators and test entry points. Prefer the
# user's matching installation. A checkout may have its own private R library.
workbench_backend <- function(root = ".") {
  version <- "0.5.0"
  lib <- file.path(root, ".workbench-library")
  if (!isNamespaceLoaded("ggNetView") && dir.exists(file.path(lib, "ggNetView")) &&
      !isTRUE(tryCatch(utils::packageVersion("ggNetView") == version, error = function(e) FALSE))) {
    .libPaths(c(lib, .libPaths()))
  }
  if (!requireNamespace("ggNetView", quietly = TRUE) || getNamespaceVersion("ggNetView") != version) {
    stop("请从独立的 ggNetView 源码安装 ", version,
         " 并重启 R。请勿安装 Shiny 目录的旧包。详见 WORKBENCH.md。", call. = FALSE)
  }
  asNamespace("ggNetView")
}
