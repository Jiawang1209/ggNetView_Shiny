node_table_from_graph <- function(graph) {
  if (!inherits(graph, "igraph")) {
    return(data.frame())
  }

  fn <- resolve_ggnetview_function("get_graph_nodes")
  if (!is.null(fn)) {
    result <- tryCatch(
      as.data.frame(fn(graph), check.names = FALSE),
      error = function(e) NULL
    )
    if (!is.null(result)) {
      return(result)
    }
  }

  igraph::as_data_frame(graph, what = "vertices")
}

adjacency_from_graph <- function(graph) {
  fn <- resolve_ggnetview_function("get_graph_adjacency")
  if (!is.null(fn)) {
    result <- tryCatch(fn(graph), error = function(e) NULL)
    if (!is.null(result)) {
      return(result)
    }
  }
  attr <- if ("weight" %in% igraph::edge_attr_names(graph)) "weight" else NULL
  as.matrix(igraph::as_adjacency_matrix(graph, attr = attr, sparse = FALSE))
}

safe_node_centrality <- function(graph, measures = "all", weighted = FALSE) {
  if (!inherits(graph, "igraph")) {
    return(app_failure("请选择网络对象。"))
  }

  fn <- resolve_ggnetview_function("get_node_centrality")
  if (is.null(fn)) {
    return(app_failure("Cannot find ggNetView function: get_node_centrality"))
  }

  if (isTRUE(weighted)) {
    w <- igraph::edge_attr(graph, "weight")
    if (!is.numeric(w) || any(!is.finite(w) | w <= 0)) {
      return(app_failure("加权计算需要有限的正边权。请检查 weight 或改用无权计算。"))
    }
  }
  result <- safe_call(
    fn(tidygraph::as_tbl_graph(graph), measures = measures, weighted = weighted),
    "节点中心性计算失败。"
  )
  if (!result$ok) {
    return(result)
  }

  out <- app_success(node_table_from_graph(result$value))
  out$graph <- result$value
  out
}

safe_sample_topology <- function(graph, matrix, params = list()) {
  if (!inherits(graph, "igraph")) {
    return(app_failure("请选择网络对象。"))
  }
  if (is.null(matrix)) {
    return(app_failure("请选择与网络匹配的样本丰度矩阵。"))
  }

  checked <- topology_matrix(graph, matrix)
  if (!checked$ok) return(checked)
  matrix <- checked$value
  use_parallel_api <- isTRUE(params$parallel_api)
  fn_name <- if (use_parallel_api) {
    "get_sample_subgraph_topology_parallel"
  } else {
    "get_sample_subgraph_topology"
  }
  fn <- resolve_ggnetview_function(fn_name)
  if (is.null(fn)) {
    return(app_failure(paste("Cannot find ggNetView function:", fn_name)))
  }

  defaults <- list(
    graph_obj = tidygraph::as_tbl_graph(graph),
    mat = matrix,
    transfrom.method = "none",
    method = "cor",
    cor.method = "pearson",
    proc = "none",
    r.threshold = 0.2,
    p.threshold = 1,
    bootstrap = 0
  )
  if (identical(fn_name, "get_sample_subgraph_topology_parallel")) {
    defaults$parallel <- FALSE
    defaults$n_workers <- 1L
  }
  params$parallel_api <- NULL
  call_args <- utils::modifyList(defaults, params, keep.null = TRUE)
  allowed <- names(formals(fn))
  call_args <- call_args[names(call_args) %in% allowed]

  result <- safe_call(
    do.call(fn, call_args),
    "样本拓扑计算失败。"
  )
  if (!result$ok) {
    return(result)
  }

  value <- result$value
  if (is.list(value)) {
    value$topology <- if (is.data.frame(value$topology)) value$topology else data.frame()
    value$Robustness <- if (is.data.frame(value$Robustness)) value$Robustness else data.frame()
    value$sample_stat <- if (is.data.frame(value$sample_stat)) value$sample_stat else data.frame()
  }
  app_success(value)
}

safe_node_ivi <- function(graph, scale = "range", ncores = 1L, d = 3L, mode = "all", directed = FALSE, weights = NULL) {
  if (!inherits(graph, "igraph")) {
    return(app_failure("请选择网络对象。"))
  }

  fn <- resolve_ggnetview_function("get_node_ivi")
  if (is.null(fn)) {
    return(app_failure("Cannot find ggNetView function: get_node_ivi"))
  }

  result <- safe_call(
    fn(tidygraph::as_tbl_graph(graph), scale = scale, ncores = ncores, d = d, mode = mode, directed = directed, weights = weights),
    "节点 IVI 计算失败。"
  )
  if (!result$ok) {
    return(result)
  }

  out <- app_success(node_table_from_graph(result$value))
  out$graph <- result$value
  out
}

topology_matrix <- function(graph, matrix) {
  mat <- as.matrix(matrix)
  if (!is.numeric(mat) || any(!is.finite(mat))) {
    return(app_failure("丰度矩阵中存在非数值、缺失或无穷值。"))
  }
  valid_ids <- function(x) length(x) && !anyNA(x) && all(nzchar(x)) && !anyDuplicated(x)
  if (!valid_ids(rownames(mat)) || !valid_ids(colnames(mat))) {
    return(app_failure("请提供不重复的特征行名与样本列名。"))
  }
  ids <- intersect(igraph::vertex_attr(graph, "name"), rownames(mat))
  if (!length(ids)) return(app_failure("丰度矩阵行名与网络节点没有交集。"))
  app_success(mat)
}

# ggNetView 0.3 returns one row per statistic, not one row per network.
topology_metric_value <- function(tb, key) {
  i <- match(key, tb$Topology)
  if (is.na(i) || !is.finite(tb$Target_network[[i]])) return("—")
  signif(tb$Target_network[[i]], 5)
}

topology_has_simulations <- function(robustness) {
  is.data.frame(robustness) && any(is.finite(robustness$remain.mean))
}

safe_zipi <- function(graph, zi_threshold = 2.5, pi_threshold = 0.62, module_col = NULL,
                      label_size = 4, bg_alpha = 0.25, point_colors = NULL) {
  if (!inherits(graph, "igraph") || !igraph::vcount(graph)) return(app_failure("请选择一个非空网络。"))
  if (!isTRUE(is.finite(zi_threshold))) return(app_failure("请填写有效的 Zi 阈值。"))
  if (!isTRUE(is.finite(pi_threshold)) || pi_threshold < 0 || pi_threshold > 1) {
    return(app_failure("Pi 阈值必须在 0 与 1 之间。"))
  }
  if (!isTRUE(is.finite(label_size)) || label_size <= 0 || !isTRUE(is.finite(bg_alpha)) ||
      bg_alpha < 0 || bg_alpha > 1) return(app_failure("请检查标签大小与背景透明度。"))

  graph <- tidygraph::as_tbl_graph(graph)
  nodes <- node_table_from_graph(graph)
  if (!length(module_col) || !nzchar(module_col)) {
    module_col <- intersect(c("Modularity", "modularity3", "modularity2", "modularity", "module"), names(nodes))
  }
  if (!length(module_col) || !module_col[[1]] %in% names(nodes)) {
    return(app_failure("请先设置模块，或选择包含模块标签的节点属性。"))
  }
  if (anyNA(nodes[[module_col[[1]]]])) return(app_failure("分组属性中存在缺失值，请先补全。"))
  degree_col <- intersect(c("Degree", "degree"), names(nodes))
  if (!length(degree_col)) {
    nodes$Degree <- igraph::degree(graph)
    degree_col <- "Degree"
  }

  # Deliberately delayed until validation. The package allocates a dense N x N
  # matrix, so a missing module attribute must not trigger extraction.
  fn <- resolve_ggnetview_function("ggnetview_zipi")
  result <- safe_call(
    fn(nodes_bulk = nodes, z_bulk_mat = adjacency_from_graph(graph),
       modularity_col = module_col[[1]], degree_col = degree_col[[1]],
       zi_threshold = zi_threshold, pi_threshold = pi_threshold, label_size = label_size,
       bg_alpha = bg_alpha, point_colors = point_colors),
    "无法计算 Zi-Pi 节点角色。"
  )
  if (!result$ok) return(result)
  out <- app_success(result$value$data)
  out$plot <- result$value$plot
  out
}
