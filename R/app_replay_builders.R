rmt_score_plot <- function(value, metric = "auto_score") {
  points <- data.frame(threshold = value$scores$threshold, score = value$scores[[metric]])
  rmt_plot_points(points, value$chosen_threshold, metric)
}

# A ggplot stores its evaluation environment. Keep only the plotted values.
rmt_plot_points <- function(points, threshold, metric) {
  force(points)
  force(threshold)
  force(metric)
  chart <- ggplot2::ggplot(points, ggplot2::aes(x = threshold, y = score))
  if (nrow(points) > 1L) chart <- chart + ggplot2::geom_line(colour = "#147e79", linewidth = 0.7, na.rm = TRUE)
  chart +
    ggplot2::geom_point(colour = "#147e79", size = 1.7, na.rm = TRUE) +
    ggplot2::geom_vline(xintercept = threshold, colour = "#c06b3b", linetype = 2, linewidth = 0.75) +
    ggplot2::labs(x = "Threshold", y = metric) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank())
}

environment(rmt_plot_points) <- baseenv()

# Inputs are ordered as primary sources, optional module table, optional
# annotation. Keep labels and all user-provided values in data, never code.
builders_replay_lines <- function(run) {
  switch(run$kind,
    build = c(
      "sources <- lapply(seq_len(extras$source_count), function(i) {",
      "  list(name = names(inputs)[i], data = inputs[[i]])",
      "})",
      "data_args <- workflow_replay_graph_builder_inputs(extras$builder, sources)",
      if (isTRUE(run$extras$has_modules)) "data_args$module_table <- inputs[[extras$source_count + 1L]]",
      if (isTRUE(run$extras$has_annotation)) "data_args$annotation <- inputs[[length(inputs)]]",
      "graph_obj <- checked(safe_graph_builder(extras$builder, data_args, params))",
      "outputs <- list(graph_obj = graph_obj)"
    ),
    rmt = c(
      "scan_result <- checked(safe_rmt_threshold(inputs[[1L]], params))",
      "scan_plot <- rmt_score_plot(scan_result)",
      "outputs <- list(scan_result = scan_result)"
    ),
    rmt_build = c(
      "# 扫描推荐值仅供对照。构网使用提交时的参数，SPIEC-EASI 由 StARS 选边。",
      "recommendation <- inputs[[2L]]$chosen_threshold",
      'graph_obj <- checked(safe_graph_builder("matrix_rmt", list(matrix = inputs[[1L]]), params))',
      "outputs <- list(graph_obj = graph_obj)"
    ),
    graph_info = "outputs <- list(graph_info = checked(safe_graph_info(inputs[[1L]])))",
    module_graph = , sample_graph = c(
      if (run$kind == "sample_graph") c(
        "sources <- list(graph = inputs[[1L]], matrix = inputs[[2L]])",
        "subgraphs <- checked(do.call(safe_sample_subgraph, c(sources, params)))"
      ) else "subgraphs <- checked(safe_module_subgraph(inputs[[1L]], params$select_module))",
      "graph_obj <- subgraph_selected_graph(subgraphs)",
      'if (is.null(graph_obj)) stop("没有符合条件的子图。")',
      "outputs <- list(graph_obj = graph_obj)"
    ),
    edit_graph = c(
      "graph_obj <- checked(do.call(safe_module_edit, c(list(graph = inputs[[1L]]), params)))",
      "outputs <- list(graph_obj = graph_obj)"
    ),
    magnify = c(
      "graph <- normalize_graph_modularity_factor(coerce_tbl_graph(inputs[[1L]]))",
      "figure <- checked(safe_magnified_subgraph(graph, params$select_module, params = params))",
      "outputs <- list(plot = figure)"
    ),
    stop("无法匹配构网或子图分析类型。", call. = FALSE)
  )
}
