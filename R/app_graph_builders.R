`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

graph_builder_modes <- function() {
  c(
    "单矩阵关联网络" = "matrix",
    "RMT 阈值构网" = "matrix_rmt",
    "双矩阵关联网络" = "double_matrix",
    "多矩阵联合网络" = "multi_matrix",
    "边表构网" = "edge_table",
    "节点表与边表" = "node_edge",
    "饼图节点网络" = "pie",
    "GO 富集网络" = "enrich_go",
    "重建 igraph 网络" = "igraph",
    "STRING 蛋白互作" = "stringdb",
    "邻接矩阵" = "adjacency",
    "WGCNA / TOM" = "wgcna_tom",
    "共识网络" = "consensus"
  )
}

builder_consensus_matrix <- function(value) {
  if (!inherits(value, "igraph")) return(as.matrix(value))
  if (igraph::is_directed(value)) {
    stop("共识网络需要无向图，请先选择无向网络或对称邻接矩阵。", call. = FALSE)
  }
  attrs <- igraph::edge_attr_names(value)
  # ggNetView stores non-negative strengths in weight. Preserve signed associations.
  attr <- if ("correlation" %in% attrs) "correlation" else if ("weight" %in% attrs) "weight"
  as.matrix(igraph::as_adjacency_matrix(value, attr = attr, sparse = FALSE))
}

normalize_module_table <- function(module_table) {
  if (is.null(module_table)) {
    return(NULL)
  }

  module_table <- as.data.frame(module_table, stringsAsFactors = FALSE)
  names_lower <- tolower(names(module_table))
  node_col <- match(TRUE, names_lower %in% c("node", "name", "id"))
  module_col <- match(TRUE, names_lower %in% c("module", "modularity", "group", "class"))

  if (is.na(node_col) || is.na(module_col)) {
    stop("模块表应包含节点列（node、name 或 ID）和模块列（module、Modularity、group 或 class）。", call. = FALSE)
  }

  if (anyDuplicated(module_table[[node_col]]) || anyNA(module_table[[node_col]]) ||
      anyNA(module_table[[module_col]]) || any(!nzchar(trimws(module_table[[module_col]])))) {
    stop("模块表的节点 ID 应唯一，模块标签不可为空。", call. = FALSE)
  }
  data.frame(
    name = as.character(module_table[[node_col]]),
    Modularity = as.character(module_table[[module_col]]),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

normalize_wgcna_module_table <- function(module_table) {
  module_table <- normalize_module_table(module_table)
  if (is.null(module_table)) {
    return(NULL)
  }
  data.frame(
    ID = module_table$name,
    Module = module_table$Modularity,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
}

normalize_graph_builder_params <- function(mode, params = list()) {
  params <- params %||% list()
  mode <- as.character(mode)
  for (field in c("transfrom.method", "weights")) {
    if (is.list(params[[field]]) && length(params[[field]])) params[[field]] <- unlist(params[[field]])
  }

  if (mode %in% c("matrix", "matrix_rmt")) {
    defaults <- list(
      transfrom.method = "none",
      method = "cor",
      cor.method = "pearson",
      proc = "none",
      r.threshold = 0.1,
      p.threshold = 1,
      module.method = "Fast_greedy"
    )
    return(utils::modifyList(defaults, params, keep.null = TRUE))
  }

  if (mode %in% c("edge_table", "adjacency", "double_matrix", "multi_matrix", "wgcna_tom", "consensus")) {
    return(params)
  }

  if (identical(mode, "node_edge")) {
    defaults <- list(
      directed = FALSE,
      module.method = "Fast_greedy"
    )
    return(utils::modifyList(defaults, params, keep.null = TRUE))
  }

  if (identical(mode, "igraph")) {
    defaults <- list(
      use_existing_modules = TRUE,
      module.method = "Fast_greedy"
    )
    return(utils::modifyList(defaults, params, keep.null = TRUE))
  }

  if (identical(mode, "stringdb")) {
    defaults <- list(
      node1_col = "node1",
      node2_col = "node2",
      score_col = "combined_score",
      score_threshold = NULL,
      directed = FALSE,
      module.method = "Fast_greedy"
    )
    return(utils::modifyList(defaults, params, keep.null = TRUE))
  }

  params
}

required_builder_inputs <- function(mode) {
  switch(mode,
    matrix = c("matrix"),
    matrix_rmt = c("matrix"),
    edge_table = c("edge_table"),
    node_edge = c("edge_table", "node_table"),
    pie = "edge_table",
    enrich_go = "enrich_go",
    igraph = c("graph"),
    stringdb = c("stringdb"),
    adjacency = c("adjacency"),
    double_matrix = c("matrix_a", "matrix_b"),
    multi_matrix = c("matrices"),
    wgcna_tom = c("tom", "module_table"),
    consensus = c("graphs_or_adjacency"),
    character()
  )
}

validate_graph_builder_inputs <- function(mode, inputs) {
  missing <- setdiff(required_builder_inputs(mode), names(Filter(Negate(is.null), inputs)))
  if (length(missing) > 0) {
    return(app_failure(sprintf("缺少构网输入 %s，请先在数据页导入。", paste(missing, collapse = ", "))))
  }
  if (mode == "multi_matrix" && length(inputs$matrices) < 2L) {
    return(app_failure("多矩阵构网至少需要两个不同的矩阵。"))
  }
  if (mode == "consensus" && length(inputs$graphs_or_adjacency) < 2L) {
    return(app_failure("请至少选择两张网络或邻接矩阵。"))
  }
  app_success(TRUE)
}

graph_builder_function_name <- function(mode, inputs) {
  switch(mode,
    matrix = "build_graph_from_mat",
    matrix_rmt = "build_graph_from_mat",
    edge_table = if (!is.null(inputs$module_table)) "build_graph_from_module" else "build_graph_from_df",
    node_edge = "build_graph_from_node_edge",
    pie = "build_graph_from_pie",
    enrich_go = "build_graph_from_enrichGO",
    igraph = "build_graph_from_igraph",
    stringdb = "build_graph_from_stringdb",
    adjacency = if (!is.null(inputs$module_table)) "build_graph_from_adj_mat_module" else "build_graph_from_adj_mat",
    double_matrix = if (!is.null(inputs$module_table)) "build_graph_from_double_mat_with_module" else "build_graph_from_double_mat",
    multi_matrix = "build_graph_from_multi_mat",
    wgcna_tom = "build_graph_from_wgcna",
    consensus = "build_graph_from_consensus",
    NULL
  )
}

graph_builder_call_args <- function(mode, inputs, params) {
  module_annotation <- normalize_module_table(inputs$module_table)
  if (!is.null(module_annotation) && mode %in% c("double_matrix", "edge_table", "adjacency")) {
    # The supplied-module variants do not take a module.method argument.
    params$module.method <- NULL
  } else if (!is.null(inputs$annotation)) {
    params$node_annotation <- as.data.frame(inputs$annotation, check.names = FALSE)
  }

  if (identical(mode, "wgcna_tom")) {
    module <- normalize_wgcna_module_table(inputs$module_table)
    tom <- inputs$tom
    if (is.data.frame(tom)) {
      tom <- as.matrix(tom)
    }
    if (is.matrix(tom) && nrow(tom) == ncol(tom)) {
      trans_fn <- resolve_ggnetview_function("trans_TOM_in_WGCNA")
      if (is.null(trans_fn)) {
        stop("Cannot find ggNetView function: trans_TOM_in_WGCNA", call. = FALSE)
      }
      mat_for_names <- inputs$matrix
      if (is.null(mat_for_names)) {
        node_names <- rownames(tom) %||% colnames(tom) %||% paste0("node_", seq_len(ncol(tom)))
        mat_for_names <- matrix(0, nrow = 1, ncol = length(node_names), dimnames = list("sample_1", node_names))
      } else if (is.data.frame(mat_for_names) || is.matrix(mat_for_names)) {
        mat_for_names <- t(as.matrix(mat_for_names))
      }
      edge_df <- trans_fn(TOM = tom, mat = mat_for_names, threshold = params$threshold %||% NULL, top_k = params$top_k %||% NULL)
      params$threshold <- NULL
      params$top_k <- NULL
      return(c(list(edge_df, module = module), params))
    }
    return(c(list(tom, module = module), params))
  }

  switch(mode,
    matrix = c(list(inputs$matrix), params),
    matrix_rmt = c(list(inputs$matrix), params),
    edge_table = if (!is.null(module_annotation)) {
      c(list(inputs$edge_table, node_annotation = module_annotation), params)
    } else {
      c(list(inputs$edge_table), params)
    },
    node_edge = c(list(node = inputs$node_table, edge = inputs$edge_table), params),
    pie = c(list(df = inputs$edge_table, node_annotation = inputs$node_table), params),
    enrich_go = list(df = inputs$enrich_go),
    igraph = c(list(igraph = inputs$graph), params),
    stringdb = c(list(stringdb = inputs$stringdb), params),
    adjacency = if (!is.null(module_annotation)) {
      c(list(inputs$adjacency, node_annotation = module_annotation), params)
    } else {
      c(list(inputs$adjacency), params)
    },
    double_matrix = if (!is.null(module_annotation)) {
      c(list(inputs$matrix_a, inputs$matrix_b, node_annotation = module_annotation), params)
    } else {
      c(list(inputs$matrix_a, inputs$matrix_b), params)
    },
    multi_matrix = {
      matrices <- inputs$matrices
      if (length(matrices) > 2L && !is.null(names(matrices))) {
        reserved <- names(formals(resolve_ggnetview_function("build_graph_from_multi_mat")))
        extra <- names(matrices)[-c(1L, 2L)]
        # The first two arguments must bind by position. Avoid accidentally
        # matching a named extra matrix to a formal parameter such as method.
        labels <- make.unique(c(reserved, extra))
        names(matrices) <- c("", "", labels[-seq_along(reserved)])
      } else {
        names(matrices) <- NULL
      }
      c(matrices, params)
    },
    wgcna_tom = c(list(inputs$tom), params),
    consensus = c(list(inputs$graphs_or_adjacency), params)
  )
}

safe_graph_builder <- function(mode, inputs, params = list()) {
  mode <- as.character(mode)
  inputs <- inputs %||% list()
  params <- normalize_graph_builder_params(mode, params)

  validation <- validate_graph_builder_inputs(mode, inputs)
  if (!isTRUE(validation$ok)) {
    return(validation)
  }

  fn_name <- graph_builder_function_name(mode, inputs)
  if (is.null(fn_name)) {
    return(app_failure(paste("Unsupported graph builder mode:", mode)))
  }

  fn <- resolve_ggnetview_function(fn_name)
  if (is.null(fn)) {
    return(app_failure(paste("Cannot find ggNetView function:", fn_name)))
  }

  call_args <- tryCatch(
    graph_builder_call_args(mode, inputs, params),
    error = function(e) e
  )
  if (inherits(call_args, "error")) {
    return(app_failure("构网输入检查失败。", trace = conditionMessage(call_args)))
  }

  safe_call(
    {
      graph <- do.call(fn, call_args)
      if (identical(mode, "enrich_go")) {
        # enrichGO returns node in place of name. Keep its ontology and
        # hierarchy while adding the vertex metrics required by Visual Lab.
        graph <- igraph::set_vertex_attr(graph, "name", value = igraph::vertex_attr(graph, "node"))
        standardize <- resolve_ggnetview_function("build_graph_from_igraph")
        graph <- standardize(graph, module_attr = "type")
      }
      graph
    },
    paste("构网失败，请检查输入和参数。", fn_name)
  )
}

safe_rmt_threshold <- function(matrix, params = list()) {
  fn <- resolve_ggnetview_function("ggNetView_RMT")
  if (is.null(fn)) {
    return(app_failure("Cannot find ggNetView function: ggNetView_RMT"))
  }

  safe_call(
    do.call(fn, c(list(matrix), params)),
    "RMT 扫描失败，请检查数据维度与参数。"
  )
}
