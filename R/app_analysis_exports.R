# Give a restored object a separate export key when an earlier run used
# the same workspace ID. No matrix or graph is duplicated in the replay inputs.
analysis_snapshot <- function(registry, graph_id = NULL) {
  runs <- shiny::isolate(registry$runs)
  items <- list()
  index <- function(item) {
    key <- item$id
    i <- 1L
    while (length(items[[key]]) && !identical(item$created_at, items[[key]]$created_at)) {
      i <- i + 1L
      key <- paste0(item$id, "_v", i)
    }
    items[[key]] <<- item
    key
  }
  for (id in names(runs)) {
    run <- runs[[id]]
    run$input_keys <- unname(vapply(run$input_items, index, ""))
    run$output_keys <- stats::setNames(vapply(run$output_items, index, ""), names(run$outputs))
    runs[[id]] <- run
  }
  selected <- if (length(graph_id) && nzchar(graph_id)) shiny::isolate(registry$items[[graph_id]])
  graph_key <- if (identical(selected$type, "graph")) index(selected)
  outputs <- unique(unlist(lapply(runs, `[[`, "output_keys"), use.names = FALSE))
  list(runs = runs, items = items, graph_key = graph_key,
       input_keys = setdiff(names(items), outputs), output_keys = outputs,
       version = as.character(getNamespaceVersion("ggNetView")), created = Sys.time())
}

analysis_results <- function(snapshot) {
  items <- snapshot$items
  subset <- function(keys) lapply(items[keys], `[[`, "data")
  graphs <- names(Filter(function(x) identical(x$type, "graph"), items))
  # Preserve the complete original result objects. Keep report-only tables
  # and plots too, including curves that are not separate workspace objects.
  runs <- lapply(snapshot$runs, function(run) {
    run$input_items <- run$output_items <- NULL
    run
  })
  list(ggNetView = snapshot$version, created = snapshot$created,
       graph_obj = if (length(snapshot$graph_key)) items[[snapshot$graph_key]]$data,
       graph_id = snapshot$graph_key, graphs = subset(graphs), results = subset(snapshot$output_keys),
       inputs = subset(snapshot$input_keys), runs = runs,
       objects = lapply(items, function(it) it[setdiff(names(it), "data")]))
}

# Script text is generated only from app-owned code and literal data. Never
# splice filenames, object names or other user strings into executable syntax.
analysis_literal <- function(x) {
  needs_precision <- function(value) {
    if (is.list(value)) return(any(vapply(value, needs_precision, logical(1))))
    if (!is.double(value)) return(FALSE)
    v <- as.numeric(value[is.finite(value)])
    any(as.numeric(sprintf("%.15g", v)) != v)
  }
  flags <- c("keepInteger", "keepNA", "niceNames", "showAttributes", if (needs_precision(x)) "digits17")
  paste(deparse(x, width.cutoff = 94L, control = flags), collapse = "\n")
}

# A jitter SD derived from the layout span can land between two decimals
# that R reads back identically. Keep ordinary plot options short, falling
# back to a hexadecimal double only when decimal parsing loses precision.
analysis_plot_literal <- function(params) {
  if (is.null(params$node_jitter_sd)) return(analysis_literal(params))
  fields <- vapply(seq_along(params), function(i) {
    key <- names(params)[i]
    value <- params[[i]]
    text <- analysis_literal(value)
    if (key == "node_jitter_sd" && is.double(value) && length(value) == 1L && is.finite(value) &&
        !identical(as.numeric(text), value)) text <- sprintf("%a", value)
    paste0(deparse(as.name(key), backtick = TRUE), " = ", text)
  }, "")
  paste0("list(\n  ", paste(fields, collapse = ",\n  "), "\n)")
}

analysis_step_lines <- function(run) {
  if (run$kind == "network_test") return("outputs <- run_network_test(inputs, params)$outputs")
  if (run$kind %in% c("topology", "sample_topology", "centrality", "ivi", "zipi", "attack", "influence", "press"))
    return(metrics_replay_lines(run))
  if (run$kind %in% c("compare", "grouped", "standard", "adaptive", "module", "triple", "mantel"))
    return(compare_replay_lines(run))
  if (run$kind == "plot" && !is.null(run$params$grid_size)) return(c(
    "result <- do.call(ggNetView::ggnetview_density, c(list(graph_obj = inputs[[1L]], return_layout = TRUE), params), envir = baseenv())",
    "outputs <- list(figure = result$plot, density_grid = result$density_data)"))
  if (run$kind == "plot") return(c(
    "graph_obj <- inputs[[1L]]",
    "figure <- do.call(ggNetView::ggNetView, c(list(graph_obj = graph_obj), params), envir = baseenv())",
    "outputs <- list(figure = figure)",
    '# ggplot2::ggsave("network.png", figure, width = extras$width, height = extras$height, dpi = extras$dpi)'))
  if (run$kind == "gallery") return(gallery_replay_lines(run))
  if (run$kind == "rebuilt") {
    common <- c("workspace <- registry_new()", "for (i in seq_along(inputs)) {",
      "  registry_add_with_id(workspace, input_ids[i], names(inputs)[i], types[i], inputs[[i]])", "}")
    return(c(common, 'step <- list(type = "graph", name = "replayed", params = params)',
      'graph_obj <- shiny::isolate(checked(workflow_replay_graph_builder(workspace, step)))$data',
      "outputs <- list(graph_obj = graph_obj)"))
  }
  builders_replay_lines(run)
}

analysis_script <- function(snapshot) {
  lines <- c(
    "# ggNetView 分析记录。解压整个目录后在其中运行 Rscript --vanilla analysis.R。",
    "# 也可在 R 中执行 source('analysis.R', chdir = TRUE)。参数可在各步骤内修改。",
    "# inputs.rds 仅包含流程的起始输入。analysis_results.rds 不参与计算。",
    sprintf('stopifnot(as.character(getNamespaceVersion("ggNetView")) == "%s")', snapshot$version),
    'if (!interactive() && sys.nframe() == 0L) {',
    '  script <- grep("^--file=", commandArgs(FALSE), value = TRUE)',
    '  if (length(script)) setwd(dirname(normalizePath(sub("^--file=", "", script[1L]))))',
    '}',
    'if (!file.exists("inputs.rds")) stop("请在解压后的代码目录中运行本脚本。")',
    'for (path in list.files("R", pattern = "^app_.*[.]R$", full.names = TRUE)) sys.source(path, envir = environment())',
    '.ggnetview_backend <- asNamespace("ggNetView")',
    'checked <- function(result) {',
    '  if (!isTRUE(result$ok)) stop(paste(result$message, result$trace), call. = FALSE)',
    '  result$value', '}',
    'objects <- readRDS("inputs.rds")', 'results <- list()', 'figures <- list()')
  literal <- analysis_literal
  for (i in seq_along(snapshot$runs)) {
    run <- snapshot$runs[[i]]
    inputs <- run$input_items
    labels <- unname(vapply(inputs, `[[`, "", "name"))
    code <- analysis_step_lines(run)
    params_text <- if (run$kind == "plot") analysis_plot_literal(run$params) else literal(run$params)
    if (!length(code)) stop("缺少可重跑代码：", run$title)
    lines <- c(lines, "", paste0("# ", i, ". ", gsub("[\r\n]", " ", run$title)),
      paste0("input_ids <- ", literal(unname(run$inputs))),
      paste0("inputs <- setNames(objects[", literal(run$input_keys), "], ", literal(labels), ")"),
      paste0("types <- ", literal(unname(vapply(inputs, `[[`, "", "type")))),
      paste0("params <- ", params_text), paste0("extras <- ", literal(run$extras)),
      paste0("output_keys <- ", literal(run$output_keys)), "outputs <- list()",
      code,
      "stopifnot(all(names(output_keys) %in% names(outputs)))",
      "for (key in names(output_keys)) objects[[output_keys[[key]]]] <- outputs[[key]]",
      sprintf('results[["%s"]] <- outputs', run$id),
      sprintf('figures[["%s"]] <- Filter(function(x) inherits(x, c("ggplot", "patchwork", "grob")), outputs)', run$id),
      if (run$kind == "attack") sprintf('figures[["%s"]]$attack_plot <- attack_plot', run$id),
      if (run$kind == "rmt") sprintf('figures[["%s"]]$scan_plot <- scan_plot', run$id))
  }
  lines <- c(lines, "", "# 保留所有版本的网络。graph_obj 对应导出页面选定的网络。",
    'graphs <- Filter(function(x) inherits(x, "igraph"), objects)',
    if (length(snapshot$graph_key)) paste0("graph_obj <- graphs[[", literal(snapshot$graph_key), "]]") else "graph_obj <- NULL",
    'if (length(graphs) && !is.null(graph_obj)) print(c(nodes = igraph::vcount(graph_obj), edges = igraph::ecount(graph_obj)))',
    'message("已在当前 R 环境中生成 results、figures、graphs 和 graph_obj。")',
    'if (!interactive() && sys.nframe() == 0L) {',
    '  out <- tempfile("rerun-", tmpdir = ".")',
    '  stopifnot(dir.create(out))',
    '  saveRDS(list(results = results, figures = figures, graphs = graphs, graph_obj = graph_obj),',
    '          file.path(out, "rerun_results.rds"))',
    '  if (!is.null(graph_obj)) saveRDS(graph_obj, file.path(out, "graph_obj.rds"))',
    '  message("复算结果保存在 ", normalizePath(out))', '}')
  # Reject a broken script before offering a download.
  invisible(parse(text = lines))
  lines
}

analysis_file <- function(source, target) {
  if (!all(file.copy(source, target, overwrite = TRUE))) stop("无法写入导出文件，请检查磁盘空间。")
  invisible(target)
}

write_analysis_bundle <- function(snapshot, path, full = FALSE, title = NULL, table_rows = 10L,
                                  layout = "thematic") {
  stopifnot(length(snapshot$runs) > 0L)
  root <- getOption("ggnetview.app_root")
  stage <- tempfile("ggnv-export-")
  archive <- tempfile(fileext = ".zip")
  dir.create(file.path(stage, "R"), recursive = TRUE)
  on.exit(unlink(c(stage, archive), recursive = TRUE), add = TRUE)
  target <- function(name) file.path(stage, name)
  helpers <- list.files(file.path(root, "R"), pattern = "^app_.*[.]R$", full.names = TRUE)
  helpers <- helpers[!startsWith(basename(helpers), "app_report_")]
  helpers <- helpers[!basename(helpers) %in% c("app_analysis_exports.R", "app_analysis_word.R",
    "app_release_evidence.R", "app_smoke_coverage.R", "app_task_feedback.R", "app_input_examples.R")]
  analysis_file(helpers, target("R"))
  writeLines(enc2utf8(analysis_script(snapshot)), target("analysis.R"), useBytes = TRUE)
  saveRDS(lapply(snapshot$items[snapshot$input_keys], `[[`, "data"), target("inputs.rds"))
  writeLines(capture.output(utils::sessionInfo()), target("sessionInfo.txt"))
  writeLines(enc2utf8(c(
    "# ggNetView 分析复现", "",
    sprintf("本次共有 %d 个步骤，使用 ggNetView %s。依赖版本见 sessionInfo.txt。", length(snapshot$runs), snapshot$version),
    "请完整解压。在 RStudio 中将工作目录设为此目录，运行以下命令。", "",
    "```r", "source('analysis.R', chdir = TRUE, encoding = 'UTF-8')", "names(results)", "names(figures)",
    if (length(snapshot$graph_key)) "graph_obj", "```", "",
    "在终端运行 `Rscript --vanilla analysis.R` 会在本目录新增 rerun- 开头的文件夹，保留每次复算结果。",
    "analysis.R 按执行顺序列出参数与函数调用，R 目录提供与工作台一致的数据处理和计算函数。运行脚本无需打开网页。",
    "inputs.rds 包含实际使用的起始数据及所选网络（若非本流程生成）。请确认这些数据可分享后再转发。",
    "分析从导入后的 R 对象开始。随机算法可能随种子、平台及依赖版本变化。",
    if (full) c("", "analysis_report.docx 收录方法、结果和图表。analysis_results.rds 保存本次原始计算结果及解读。",
       if (length(snapshot$graph_key)) "执行 `graph_obj <- readRDS('graph_obj.rds')` 可直接使用所选网络。")
  )), target("README.md"), useBytes = TRUE)
  if (full) {
    write_analysis_word(snapshot, target("analysis_report.docx"), title, table_rows, layout)
    result <- analysis_results(snapshot)
    saveRDS(result, target("analysis_results.rds"))
    if (length(snapshot$graph_key)) saveRDS(result$graph_obj, target("graph_obj.rds"))
  }
  zip::zip(archive, files = list.files(stage), root = stage, mode = "mirror", include_directories = FALSE)
  analysis_file(archive, path)
}
