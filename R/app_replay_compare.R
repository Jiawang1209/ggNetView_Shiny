# ggNetView_multi returns a patchwork, in first-seen group order. Read its
# original data layers once, without re-fitting graphs or building the plot.
comparison_layer <- function(plot, columns) {
  for (layer in plot$layers) {
    if (is.data.frame(layer$data) && all(columns %in% names(layer$data))) return(layer$data)
  }
  NULL
}

grouped_network_summary <- function(result) {
  groups <- result$group_info
  out <- groups[!duplicated(groups$Group), c("Group", "sample_count", "included")]
  out$nodes <- out$edges <- NA_integer_
  for (i in which(out$included)) {
    plot <- result$plot[[i]]
    if (inherits(plot, "patchwork")) plot <- plot[[1L]]
    nodes <- comparison_layer(plot, c("name", "Degree"))
    edges <- comparison_layer(plot, c("from", "to"))
    if (!is.null(nodes)) out$nodes[i] <- nrow(nodes)
    if (!is.null(edges)) out$edges[i] <- nrow(edges)
  }
  out$density <- ifelse(out$nodes > 1, out$edges / choose(out$nodes, 2), NA_real_)
  out
}

# Each script starts with the saved input data in their original order. Only
# static expressions are emitted; user labels, block definitions and other
# values stay in inputs and params, never interpolated into executable code.
compare_replay_lines <- function(run) {
  kind <- run$kind
  if (kind == "compare") {
    lines <- c(
      "# 保留原网络名称，指定的网络对按名称匹配。",
      "result <- checked(safe_multi_network_compare(inputs, params = params))")
    values <- c(plot = "result$plot", stats = "result$link_table", summary = "result$link_summary",
                overlap = "result$info", topology = "result$topology_table", report = "result$link_report")
  } else if (kind == "grouped") {
    lines <- c(
      if (length(run$inputs) > 1L) "groups <- inputs[[2L]]" else
        "groups <- default_group_info_for_matrix(inputs[[1L]], split = params$split)",
      "graph_params <- params[!names(params) %in% c('split', 'group_metadata')]",
      "result <- checked(safe_multi_group_network(inputs[[1L]], group_info = groups, params = graph_params))")
    values <- c(plot = "result$plot", stats = "result$group_info", summary = "grouped_network_summary(result)")
  } else {
    lines <- c(
      "# 第一张表的列为样本，按样本 ID 对齐环境表。",
      "aligned <- align_environment_samples(inputs[[1L]], inputs[[2L]])")
    if (kind == "triple") {
      lines <- c(lines,
        "result <- checked(safe_environment_triple_heatmap(aligned$env, aligned$spec, inputs[[3L]], params = params))",
        "nodes <- result$nodes",
        "nodes$hub <- nodes$node %in% names(result$experiment)")
      values <- c(plot = "result$plot", stats = "nodes")
    } else {
      if (kind == "mantel") {
        lines <- c(lines, switch(run$params$mantel_scope,
          columns = "tests <- checked(safe_mantel_table(aligned$spec, aligned$env, params))",
          blocks = "tests <- checked(safe_mantel_blocks(aligned$spec, aligned$env, params))",
          partial = c(
            "# 第三张表只用于控制协变量，按同一组样本 ID 排序。",
            "control <- align_environment_samples(inputs[[1L]][1L, , drop = FALSE], inputs[[3L]])$env",
            "tests <- checked(safe_mantel_blocks(aligned$spec, aligned$env, params, control))"),
          stop("未知的 Mantel 检验范围。", call. = FALSE)),
          "if (nrow(tests) && !'method' %in% names(tests)) tests$method <- 'mantel'")
      } else {
        lines <- c(lines,
          "heatmap_params <- params[!names(params) %in% 'draw_curves']",
          switch(kind,
            standard = "result <- checked(safe_environment_heatmap(aligned$env, aligned$spec, params = heatmap_params))",
            adaptive = "result <- checked(safe_link_heatmap_adaptive(aligned$env, aligned$spec, params = heatmap_params))",
            module = "result <- checked(safe_module_environment_heatmap(inputs[[3L]], aligned$env, inputs[[1L]], params = heatmap_params))",
            stop("未知的环境关联类型。", call. = FALSE)),
          "tests <- result$stats",
          "figure <- if (isTRUE(params$draw_curves)) result$curved_plot else result$plot")
      }
      lines <- c(lines,
        "# 使用完整检验表计算 BH 校正值，图中的连线筛选不影响统计。",
        "links <- interpret_environment_links(tests)")
      values <- c(if (kind != "mantel") c(plot = "figure"),
                  stats = "links$details", summary = "links$summary", report = "links$report")
    }
  }

  # Empty result tables were not registered by the UI. Emit exactly the
  # fields that exist in this particular run, preserving their order.
  keys <- names(run$outputs)
  if (!length(run$outputs)) return(c(lines, "outputs <- list()"))
  if (is.null(keys) || any(!keys %in% names(values))) stop("未识别的比较或关联结果。", call. = FALSE)
  entries <- paste0("  ", keys, " = ", values[keys])
  c(lines, "outputs <- list(", paste0(entries, c(rep(",", length(entries) - 1L), "")), ")")
}
