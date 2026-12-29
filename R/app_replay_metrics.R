# Shared by the live plot and its offline reconstruction. The stored curve is
# never relabelled in place, including when comparing two runs of one strategy.
metrics_attack_overlay <- function(curve, curve_id, previous = NULL, previous_id = NULL) {
  if (is.null(previous)) return(curve)
  curve$strategy <- paste(curve$strategy, curve_id)
  previous$strategy <- paste(previous$strategy, previous_id)
  rbind(curve, previous)
}

metrics_attack_plot <- function(curve, metric) {
  result <- safe_perturbation_curve_plot(curve, metric)
  if (!result$ok) return(result)
  plot <- result$value
  # Deterministic strategies have no uncertainty band. Use a plain data
  # frame so an exported ribbon never captures a Shiny evaluation frame.
  for (layer in plot$layers) {
    if (inherits(layer$geom, "GeomRibbon")) {
      layer$data <- plot$data[is.finite(plot$data$value_se), , drop = FALSE]
    }
  }
  result$value <- plot + ggplot2::theme(legend.position = "bottom")
  result
}

# The export runner supplies inputs, params, extras and checked(). Never paste
# user-supplied column names, IDs or numeric values into executable R source.
metrics_replay_lines <- function(run) {
  kind <- run$kind
  code <- switch(kind,
    topology = c(
      "graph <- coerce_tbl_graph(inputs[[1L]])",
      if (length(run$inputs) > 1L) c(
        "# 按图中节点的顺序对齐丰度矩阵，保留样本列。",
        "abundance <- checked(topology_matrix(graph, inputs[[2L]]))",
        'node_ids <- igraph::vertex_attr(graph, "name")',
        "stopifnot(all(node_ids %in% rownames(abundance)))",
        "params$mat <- abundance[node_ids, , drop = FALSE]"
      ),
      "result <- checked(safe_topology(graph, params))"
    ),
    sample_topology = "result <- checked(safe_sample_topology(inputs[[1L]], inputs[[2L]], params))",
    centrality = , ivi = c(
      if (kind == "ivi") "computed <- do.call(safe_node_ivi, c(list(graph = inputs[[1L]]), params))" else
        "computed <- do.call(safe_node_centrality, c(list(graph = inputs[[1L]]), params))",
      "nodes <- checked(computed)",
      if (kind == "ivi") 'first <- c("name", "IVI")' else 'first <- c("name", params$measures)',
      "nodes <- nodes[union(intersect(first, names(nodes)), names(nodes))]"
    ),
    zipi = c(
      "computed <- do.call(safe_zipi, c(list(graph = inputs[[1L]]), params))",
      "roles <- checked(computed)"
    ),
    attack = c(
      "result <- checked(safe_network_perturbation(inputs[[1L]], params))",
      if (length(run$inputs) > 1L) c(
        "# 历史曲线仅用于叠加绘图，本次稳健性积分单独计算。",
        "display_curve <- metrics_attack_overlay(result$curve, extras$curve_id, inputs[[2L]], extras$comparison_id)"
      ) else "display_curve <- result$curve",
      "attack_plot <- checked(metrics_attack_plot(display_curve, extras$metric))"
    ),
    influence = c(
      "computed <- safe_node_influence(inputs[[1L]], params$source, params)",
      "influence <- checked(computed)"
    ),
    press = if (isTRUE(run$extras$is_graph)) {
      "result <- checked(safe_press_perturbation(graph = inputs[[1L]], params = params))"
    } else {
      "result <- checked(safe_press_perturbation(cor_mat = inputs[[1L]], params = params))"
    },
    stop("无法重放未知的分析类型。", call. = FALSE)
  )
  fields <- switch(kind,
    topology = c(topology = "result$topology", robustness = "result$Robustness"),
    sample_topology = c(sample_topology = "result$topology", sample_robustness = "result$Robustness",
                        sample_stats = "result$sample_stat"),
    centrality = , ivi = c(node_metrics = "nodes", graph = "computed$graph"),
    zipi = c(zipi = "roles", plot = "computed$plot"),
    attack = c(curve = "result$curve", robustness = "result$robustness_index", critical = "result$critical"),
    influence = c(influence = "influence", graph = "computed$graph"),
    press = c(net_effect = "result$net_effect", response = "result$response")
  )
  keys <- names(run$outputs)
  if (!length(keys) || !all(keys %in% names(fields))) stop("无法匹配分析输出。", call. = FALSE)
  entries <- paste(keys, fields[keys], sep = " = ", collapse = ", ")
  c(code, paste0("outputs <- list(", entries, ")"))
}
