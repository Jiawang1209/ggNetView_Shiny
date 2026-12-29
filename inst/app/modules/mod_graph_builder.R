builder_choices_for_type <- function(type) {
  modes <- graph_builder_modes()
  if (is.null(type) || length(type) != 1L || is.na(type) || !nzchar(type)) {
    return(modes)
  }
  allowed <- switch(type,
    matrix = c("matrix", "double_matrix", "multi_matrix"),
    adjacency = c("adjacency", "consensus"),
    edge_table = c("edge_table", "node_edge", "pie"),
    stringdb = "stringdb",
    enrich_go = "enrich_go",
    wgcna_tom = "wgcna_tom",
    graph = c("igraph", "consensus"),
    character()
  )
  modes[modes %in% allowed]
}

builder_matches_source_type <- function(builder, source_type) {
  length(builder) == 1L && !is.na(builder) && nzchar(builder) &&
    builder %in% unname(builder_choices_for_type(source_type))
}

graph_builder_params_json <- function(params) {
  jsonlite::toJSON(params, auto_unbox = TRUE, pretty = TRUE, digits = NA)
}

builder_transforms <- function() {
  c("不变换" = "none", "标准化" = "scale", "中心化" = "center",
    "log₂" = "log2", "log₁₀" = "log10", "ln" = "ln",
    "抽平" = "rrarefy", "抽平后转相对丰度" = "rrarefy_relative")
}

builder_modules <- function() c("Fast_greedy", "Walktrap", "Edge_betweenness", "Spinglass")

builder_fields <- function(...) {
  bslib::layout_columns(..., fill = FALSE, fillable = FALSE,
                        col_widths = bslib::breakpoints(sm = 6), gap = "0.75rem")
}

builder_number <- function(x, label, min = 0, max = .Machine$integer.max, integer = FALSE) {
  if (length(x) != 1L || !is.numeric(x) || !is.finite(x) || x < min || x > max ||
      (integer && x != floor(x))) {
    stop(sprintf("请检查%s，应为 %s 到 %s 之间的%s。", label, min, max,
                 if (integer) "整数" else "数值"), call. = FALSE)
  }
  if (integer) as.integer(x) else x
}

graph_builder_params <- function(
  builder, method = "cor", cor_method = "pearson", proc = "none",
  r_threshold = 0.1, p_threshold = 1, module_method = "Fast_greedy",
  transform_method = "none", string_score_col = "combined_score",
  string_score_threshold = 0.1, edge_scope = "cross", spiec_method = "mb",
  sparcc_R = 20
) {
  if (builder %in% c("wgcna_tom", "pie", "enrich_go")) return(list())
  params <- list(module.method = module_method)
  if (builder == "igraph") params$use_existing_modules <- TRUE
  if (builder == "stringdb") {
    params$node1_col <- "node1"
    params$node2_col <- "node2"
    params$score_col <- string_score_col
    if (isTRUE(string_score_threshold > 0)) params$score_threshold <- string_score_threshold
  }
  if (!builder %in% c("matrix", "double_matrix", "multi_matrix")) return(params)
  params$transfrom.method <- transform_method
  params$method <- method
  if (!identical(builder, "matrix")) params$edge_scope <- edge_scope
  if (identical(method, "SpiecEasi")) {
    params$SpiecEasi.method <- spiec_method
    return(params)
  }
  if (identical(method, "SPARCC")) {
    params$sparcc_R <- builder_number(sparcc_R, "SparCC 重采样次数", min = 1, integer = TRUE)
  } else {
    if (identical(method, "Hmisc") && identical(cor_method, "kendall")) {
      stop("Hmisc 只支持 Pearson 和 Spearman，请更换相关系数。", call. = FALSE)
    }
    params$cor.method <- cor_method
  }
  params$proc <- proc
  if (!is.null(r_threshold)) params$r.threshold <- builder_number(r_threshold, "|r| 下限", max = 1)
  if (!is.null(p_threshold)) params$p.threshold <- builder_number(p_threshold, "p 上限", max = 1)
  params
}

graph_builder_registry_params <- function(builder, params = list(), source_ids = character(),
                                          module_id = "", node_id = "", annotation_id = "") {
  result <- c(list(builder = builder, source_ids = unique(as.character(source_ids))), params %||% list())
  if (isTRUE(nzchar(module_id))) result$module_id <- module_id
  if (isTRUE(nzchar(node_id))) result$node_id <- node_id
  if (isTRUE(nzchar(annotation_id))) result$annotation_id <- annotation_id
  result
}

builder_consensus_params <- function(input, count) {
  method <- input$consensus_method
  params <- list(method = method, node_handling = input$node_handling,
                 threshold = builder_number(input$consensus_threshold, "共识权重下限"))
  if (method == "rank_fusion") {
    params$rank_fusion_algorithm <- input$rank_algorithm
    if (input$rank_algorithm == "rrf") params$rrf_k <- builder_number(input$rrf_k, "RRF 平滑常数", min = 1)
  } else if (method == "weighted_average") {
    if (nzchar(trimws(input$weights))) {
      weights <- suppressWarnings(as.numeric(strsplit(trimws(input$weights), "[,，[:space:]]+")[[1]]))
      if (length(weights) != count || any(!is.finite(weights)) || any(weights < 0) || sum(weights) <= 0) {
        stop("请按输入顺序填写每张网络的非负权重，总和须大于 0。", call. = FALSE)
      }
      params$weights <- weights
    }
  } else {
    params$binarize <- input$binarize
    if (input$binarize == "threshold") params$binarize_threshold <- builder_number(input$binarize_threshold, "投票权重下限")
    if (input$binarize == "topk") params$binarize_topk <- builder_number(input$binarize_topk, "Top K", min = 1, integer = TRUE)
    if (method == "majority_vote" && isTRUE(input$min_methods > 0)) {
      params$min_methods <- builder_number(input$min_methods, "最少支持数", 1, count, TRUE)
    }
  }
  params
}

builder_inference_ui <- function(ns) {
  show_if <- function(condition, ...) shiny::conditionalPanel(condition, ..., ns = ns)
  show_if("['matrix','double_matrix','multi_matrix'].includes(input.builder)",
    builder_fields(
      shiny::selectInput(ns("method"), "推断方法", c("cor", "Hmisc", "WGCNA", "SPARCC", "SpiecEasi")),
      shiny::selectInput(ns("transform_method"), "主矩阵变换", builder_transforms())
    ),
    shiny::checkboxInput(ns("keep_stats"), "保留构网统计量与参数", FALSE),
    show_if("input.keep_stats", shiny::tags$small("保留样本数和适用的原始及校正 P 值。SPIEC-EASI 不提供逐边 P 值。")),
    show_if("input.builder !== 'matrix'",
      shiny::selectInput(ns("edge_scope"), "候选边范围",
                         c("仅矩阵间" = "cross", "包含矩阵内" = "all")),
      shiny::uiOutput(ns("other_transforms"))
    ),
    show_if("input.method === 'SpiecEasi'",
      shiny::selectInput(ns("spiec_method"), "SPIEC-EASI 模型", c("mb", "glasso")),
      shiny::p(class = "text-body-secondary", "StARS 自动筛选非零关联。该方法不使用相关性、显著性阈值，也不提供成对 p 值。")
    ),
    show_if("['SPARCC','SpiecEasi'].includes(input.method)",
      shiny::p(class = "text-body-secondary", "需使用非负数据。合并多个矩阵时，请确认它们可作为同一组成数据进行推断。")
    ),
    show_if("input.method !== 'SpiecEasi'",
      builder_fields(
        shiny::div(
          show_if("input.method !== 'SPARCC'",
            shiny::selectInput(ns("cor_method"), "相关系数", c("pearson", "spearman", "kendall"))),
          show_if("input.method === 'SPARCC'",
            shiny::numericInput(ns("sparcc_R"), "SparCC 重采样次数", 20, min = 1, step = 1))
        ),
        shiny::selectInput(ns("proc"), "多重检验校正", c("none", "BH", "holm", "hochberg", "hommel", "bonferroni", "BY", "fdr"))
      ),
      builder_fields(
        shiny::div(
          show_if("input.builder !== 'matrix'", shiny::checkboxInput(ns("filter_r"), "启用相关性筛选", FALSE)),
          show_if("input.builder === 'matrix' || input.filter_r",
            shiny::numericInput(ns("r_threshold"), "保留 |r| ≥", 0.1, min = 0, max = 1, step = 0.01))
        ),
        shiny::div(
          show_if("input.builder !== 'matrix'", shiny::checkboxInput(ns("filter_p"), "启用显著性筛选", FALSE)),
          show_if("input.builder === 'matrix' || input.filter_p",
            shiny::numericInput(ns("p_threshold"), "保留 p <", 1, min = 0, max = 1, step = 0.01))
        )
      ),
      show_if("input.builder !== 'matrix'", shiny::tags$small(class = "text-body-secondary",
        "双矩阵和多矩阵默认保留全部有效关联。校正覆盖候选范围内的唯一特征对，先校正，再筛选。"))
    )
  )
}

builder_consensus_ui <- function(ns) {
  show_if <- function(condition, ...) shiny::conditionalPanel(condition, ..., ns = ns)
  show_if("input.builder === 'consensus'",
    builder_fields(
      shiny::selectInput(ns("consensus_method"), "共识算法", c("秩融合" = "rank_fusion", "交集" = "intersection",
        "加权平均" = "weighted_average", "多数投票" = "majority_vote")),
      shiny::selectInput(ns("node_handling"), "节点集合", c("交集" = "intersect", "并集" = "union")),
      shiny::numericInput(ns("consensus_threshold"), "共识 |权重| 下限", 0, min = 0, step = 0.01)
    ),
    show_if("input.consensus_method === 'rank_fusion'",
      builder_fields(
        shiny::selectInput(ns("rank_algorithm"), "秩融合算法", c("borda", "rra", "rrf")),
        show_if("input.rank_algorithm === 'rrf'", shiny::numericInput(ns("rrf_k"), "RRF 平滑常数", 60, min = 1))
      )
    ),
    show_if("input.consensus_method === 'weighted_average'",
      shiny::textInput(ns("weights"), "按主网络、其余网络顺序输入权重", placeholder = "以逗号分隔，留空为等权")),
    show_if("['intersection','majority_vote'].includes(input.consensus_method)",
      builder_fields(
        shiny::selectInput(ns("binarize"), "投票规则", c("非零" = "none", "权重下限" = "threshold", "前 K 条边" = "topk")),
        show_if("input.consensus_method === 'majority_vote'",
          shiny::numericInput(ns("min_methods"), "最少支持数，0 为严格多数", 0, min = 0, step = 1))
      ),
      show_if("input.binarize === 'threshold'", shiny::numericInput(ns("binarize_threshold"), "投票 |权重| 下限", 0, min = 0, step = 0.01)),
      show_if("input.binarize === 'topk'", shiny::numericInput(ns("binarize_topk"), "每张网络 Top K", 10, min = 1, step = 1))
    )
  )
}

mod_graph_builder_ui <- function(id) {
  ns <- shiny::NS(id)
  show_if <- function(condition, ...) shiny::conditionalPanel(condition, ..., ns = ns)
  module_mode <- "['edge_table','adjacency','double_matrix','wgcna_tom'].includes(input.builder)"
  use_modules <- paste0("(", module_mode, " && input.module_id)")
  bslib::layout_sidebar(
    fill = FALSE, fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 310, title = "构网输入", open = "always",
      shiny::selectInput(ns("source_id"), "主数据", character()),
      shiny::selectInput(ns("builder"), "构网方式", builder_choices_for_type("matrix")),
      show_if("input.builder === 'double_matrix'", shiny::selectInput(ns("source_id_b"), "第二个矩阵", character())),
      show_if("input.builder === 'multi_matrix'", shiny::selectizeInput(ns("multi_source_ids"), "其余矩阵", character(), multiple = TRUE)),
      show_if("input.builder === 'consensus'", shiny::selectizeInput(ns("consensus_source_ids"), "其余无向图或邻接矩阵", character(), multiple = TRUE)),
      show_if("['node_edge','pie'].includes(input.builder)", shiny::selectInput(ns("node_id"), "节点表", c("未选择" = ""))),
      show_if(module_mode, shiny::selectInput(ns("module_id"), "模块表（TOM 必选）", c("未选择" = ""))),
      show_if(paste0("!['enrich_go','node_edge','pie'].includes(input.builder) && (!", use_modules, " || input.builder === 'wgcna_tom')"),
              shiny::selectInput(ns("annotation_id"), "节点注释（可选）", c("不添加" = ""))),
      shiny::div(class = "graph-builder-actions",
        shiny::textInput(ns("graph_name"), "网络名称", value = "network_graph"),
        shiny::actionButton(ns("build"), "构建网络", class = "btn-primary w-100")
      ),
      workbench_link("Data Hub", "导入更多数据"),
      show_if("input.builder === 'matrix'", workbench_link("RMT Builder", "用 RMT 估计阈值"))
    ),
    shiny::uiOutput(ns("starter")),
    shiny::uiOutput(ns("result")),
    bslib::card(
      class = "graph-builder-card",
      bslib::card_header("构网参数"),
      shiny::uiOutput(ns("source_summary")),
      shiny::div(class = "graph-builder-params",
        builder_inference_ui(ns),
        builder_consensus_ui(ns),
        show_if("input.builder === 'stringdb'",
          builder_fields(
            shiny::textInput(ns("string_node1"), "蛋白 A 列", "node1"),
            shiny::textInput(ns("string_node2"), "蛋白 B 列", "node2"),
            shiny::textInput(ns("string_score_col"), "评分列", "combined_score"),
            shiny::numericInput(ns("string_score_threshold"), "最低评分，0 关闭筛选", 0.1, min = 0, step = 0.01)
          )
        ),
        show_if("input.builder === 'wgcna_tom'",
          builder_fields(
            shiny::numericInput(ns("tom_threshold"), "保留 |TOM| >", 0, min = 0, max = 1, step = 0.01),
            shiny::numericInput(ns("tom_top_k"), "每节点近邻数，0 不限", 0, min = 0, step = 1)
          )
        ),
        show_if("input.builder === 'igraph'",
          shiny::checkboxInput(ns("reuse_modules"), "优先复用原网络的模块归属", TRUE),
          show_if("input.reuse_modules", shiny::selectInput(ns("module_attr"), "模块属性", c("自动识别" = "")))
        ),
        show_if("input.builder !== 'enrich_go'",
          builder_fields(
            show_if(paste0("!['wgcna_tom','pie'].includes(input.builder) && !", use_modules),
                    shiny::selectInput(ns("module_method"), "模块识别算法", builder_modules())),
            show_if("!['wgcna_tom','pie'].includes(input.builder)",
                    shiny::numericInput(ns("top_modules"), "保留的最大模块数", 15, min = 1, step = 1)),
            shiny::numericInput(ns("seed"), "随机种子", 1115, min = 0, step = 1),
            show_if("['double_matrix','multi_matrix','edge_table','node_edge','stringdb','wgcna_tom','pie'].includes(input.builder) || (input.builder === 'adjacency' && input.module_id)",
                    shiny::checkboxInput(ns("directed"), "构建有向网络", FALSE))
          )
        )
      )
    ),
    shiny::textOutput(ns("status"))
  )
}

builder_matrix_ids <- function(input) {
  other <- switch(input$builder, double_matrix = input$source_id_b, multi_matrix = input$multi_source_ids, NULL)
  ids <- c(input$source_id, other)
  unique(ids[nzchar(ids)])
}

builder_matrix_summary <- function(items, scope = "cross") {
  counts <- vapply(items, function(item) as.double(nrow(item$data)), numeric(1))
  shared <- Reduce(intersect, lapply(items, function(item) colnames(item$data)))
  pairs <- choose(sum(counts), 2)
  if (length(items) > 1L && scope == "cross") pairs <- pairs - sum(choose(counts, 2))
  list(features = sum(counts), samples = length(shared), pairs = pairs)
}

builder_request <- function(input, registry) {
  mode <- input$builder
  lookup <- function(id, label = "输入数据") {
    if (length(id) != 1L || !nzchar(id) || is.null(registry$items[[id]])) {
      stop(paste0("请选择", label, "。"), call. = FALSE)
    }
    registry$items[[id]]
  }
  source <- lookup(input$source_id, "主数据")
  if (!builder_matches_source_type(mode, source$type)) stop("请按主数据类型选择构网方式。", call. = FALSE)
  ids <- source$id
  module_id <- node_id <- annotation_id <- ""
  transform <- input$transform_method
  if (mode %in% c("double_matrix", "multi_matrix")) {
    ids <- builder_matrix_ids(input)
    if (length(ids) < 2L) stop("请选择至少两个不同的矩阵。", call. = FALSE)
    items <- lapply(ids, lookup)
    matrices <- lapply(items, `[[`, "data")
    names(matrices) <- vapply(items, `[[`, character(1), "name")
    if (mode == "double_matrix" && !setequal(colnames(matrices[[1]]), colnames(matrices[[2]]))) {
      stop("双矩阵的样本 ID 集合必须相同。仅分析共有样本时请选择多矩阵。", call. = FALSE)
    }
    features <- unlist(lapply(matrices, rownames), use.names = FALSE)
    duplicate <- anyDuplicated(features)
    if (duplicate) stop(paste0("跨矩阵特征 ID 重复：", features[duplicate], "。请为不同矩阵及对应注释添加不同前缀。"), call. = FALSE)
    transform <- c(transform, vapply(ids[-1], function(id) {
      input[[paste0("transform_", id)]] %||% "none"
    }, character(1), USE.NAMES = FALSE))
  }
  inputs <- switch(mode,
    matrix = list(matrix = source$data),
    edge_table = list(edge_table = source$data),
    node_edge = , pie = {
      node_id <- input$node_id %||% ""
      nodes <- lookup(node_id, "节点表")$data
      if (mode == "pie") {
        components <- vapply(nodes[-1], function(x) is.numeric(x) || is.logical(x), logical(1))
        if (!any(components)) stop("饼图节点表的 ID 列后需要至少一列数值型组成数据。", call. = FALSE)
        values <- as.matrix(nodes[-1][components])
        if (any(!is.finite(values)) || any(values < 0) || any(rowSums(values) <= 0)) {
          stop("饼图的组成值必须非负且每行总量大于 0。", call. = FALSE)
        }
      }
      ids <- c(ids, node_id)
      list(edge_table = source$data, node_table = nodes)
    },
    enrich_go = list(enrich_go = source$data),
    igraph = list(graph = source$data),
    stringdb = list(stringdb = source$data),
    adjacency = list(adjacency = source$data),
    double_matrix = list(matrix_a = matrices[[1]], matrix_b = matrices[[2]]),
    multi_matrix = list(matrices = matrices),
    wgcna_tom = list(tom = source$data),
    consensus = {
      ids <- unique(c(ids, input$consensus_source_ids))
      if (length(ids) < 2L) stop("请再选择一个无向网络或邻接矩阵。", call. = FALSE)
      items <- lapply(ids, lookup)
      values <- lapply(items, function(item) builder_consensus_matrix(item$data))
      names(values) <- make.unique(vapply(items, `[[`, character(1), "name"))
      list(graphs_or_adjacency = values)
    }
  )
  if (mode %in% c("edge_table", "adjacency", "double_matrix", "wgcna_tom")) {
    module_id <- input$module_id %||% ""
    if (mode == "wgcna_tom" || nzchar(module_id)) inputs$module_table <- lookup(module_id, "模块表")$data
  }
  if (!mode %in% c("enrich_go", "node_edge", "pie") && (!nzchar(module_id) || mode == "wgcna_tom")) {
    annotation_id <- input$annotation_id %||% ""
    if (nzchar(annotation_id)) inputs$annotation <- lookup(annotation_id, "节点注释")$data
  }
  params <- graph_builder_params(
    mode, input$method, input$cor_method, input$proc,
    if (mode == "matrix" || isTRUE(input$filter_r)) input$r_threshold,
    if (mode == "matrix" || isTRUE(input$filter_p)) input$p_threshold,
    input$module_method, transform, input$string_score_col, input$string_score_threshold,
    input$edge_scope, input$spiec_method, input$sparcc_R
  )
  if (mode %in% c("matrix", "double_matrix", "multi_matrix") && isTRUE(input$keep_stats))
    params$keep_stats <- TRUE
  if (mode != "enrich_go") params$seed <- builder_number(input$seed, "随机种子", integer = TRUE)
  if (!mode %in% c("enrich_go", "pie", "wgcna_tom")) {
    params$top_modules <- builder_number(input$top_modules, "最大模块数", min = 1, integer = TRUE)
  }
  if (nzchar(module_id)) params$module.method <- NULL
  if (mode %in% c("double_matrix", "multi_matrix", "edge_table", "node_edge", "stringdb", "wgcna_tom", "pie") ||
      (mode == "adjacency" && nzchar(module_id))) params$directed <- isTRUE(input$directed)
  if (mode == "stringdb") {
    params$node1_col <- input$string_node1
    params$node2_col <- input$string_node2
    builder_number(input$string_score_threshold, "最低评分")
  }
  if (mode == "igraph") {
    params$use_existing_modules <- isTRUE(input$reuse_modules)
    if (params$use_existing_modules && isTRUE(nzchar(input$module_attr))) params$module_attr <- input$module_attr
  }
  if (mode == "wgcna_tom") {
    params$threshold <- builder_number(input$tom_threshold, "TOM 下限", max = 1)
    k <- builder_number(input$tom_top_k, "近邻数", integer = TRUE)
    if (k > 0L) params$top_k <- k
  }
  if (mode == "consensus") params <- c(params, builder_consensus_params(input, length(ids)))
  list(inputs = inputs, params = params, ids = ids,
       replay = graph_builder_registry_params(mode, params, ids, module_id, node_id, annotation_id))
}

builder_matrix_reading <- function(item, source) {
  p <- item$params
  if (!p$builder %in% c("matrix", "matrix_rmt")) return(NULL)
  rows <- nrow(source$data)
  correlation <- igraph::edge_attr(item$data, "correlation")
  lines <- c(sprintf("%s · %d 个特征 × %d 个样本", source$name, rows, ncol(source$data)),
             paste(c(p$method, p$cor.method, p$SpiecEasi.method), collapse = " / "),
             if (length(p$r.threshold)) paste0("|r| ≥ ", p$r.threshold),
             if (length(p$p.threshold)) paste0(if (!is.null(p$proc) && p$proc != "none")
               paste0(p$proc, " 校正后 ") else "未校正 ", "p < ", p$p.threshold))
  coverage <- if (rows > 0 && item$summary$nodes <= rows) {
    omitted <- rows - item$summary$nodes
    if (omitted) {
      sprintf("输入特征中有 %s 进入网络。另有 %d 个特征没有保留连边，构网时已移除这些孤立节点。",
              insight_pct(item$summary$nodes / rows), omitted)
    } else "每个输入特征都至少保留了一条连边。"
  }
  signs <- if (is.numeric(correlation) && length(correlation) && !identical(p$method, "SpiecEasi")) {
    positive <- sum(correlation > 0, na.rm = TRUE)
    negative <- sum(correlation < 0, na.rm = TRUE)
    rest <- length(correlation) - positive - negative
    c(sprintf("正相关 %d 条", positive), sprintf("负相关 %d 条", negative),
      if (rest) sprintf("零值或未分类 %d 条", rest))
  }
  list(lines = lines, coverage = coverage, signs = signs)
}

builder_record <- function(registry, item, params, scan_id = NULL) {
  spec <- item$params
  mode <- spec$builder
  inputs <- c(spec$source_ids, spec$module_id, spec$annotation_id, scan_id)
  reading <- builder_matrix_reading(item, registry_get(registry, inputs[[1L]]))
  labels <- as.character(igraph::vertex_attr(item$data, "Modularity"))
  groups <- sort(table(labels[!is.na(labels) & nzchar(labels)]), decreasing = TRUE)
  tables <- list()
  if (length(groups)) {
    tables[["模块标签分布"]] <- data.frame(模块标签 = names(groups), 节点数 = as.integer(groups),
      占全网节点比例 = insight_pct(as.integer(groups) / item$summary$nodes))
  }
  details <- character()
  if (!is.null(scan_id)) {
    chosen <- registry_get(registry, scan_id)$data$chosen_threshold
    details["扫描与构网"] <- sprintf("RMT 推荐阈值 %.6g，%s。", chosen,
      if (identical(params$method, "SpiecEasi")) "实际由 StARS 选边" else sprintf("实际使用 %.6g", params$r.threshold))
  }
  if (length(reading$lines)) details["输入与筛选"] <- paste(reading$lines, collapse = " · ")
  if (length(reading$coverage)) details["特征保留"] <- reading$coverage
  if (length(reading$signs)) details["相关方向"] <- paste(reading$signs, collapse = "，")
  if (mode %in% c("double_matrix", "multi_matrix")) {
    details["推断与筛选"] <- paste(c(paste(c(params$method, params$cor.method, params$SpiecEasi.method), collapse = " / "),
      if (identical(params$edge_scope, "cross")) "只保留跨矩阵关联" else "包括矩阵内和跨矩阵关联",
      if (length(params$r.threshold)) paste0("|r| ≥ ", params$r.threshold),
      if (length(params$p.threshold)) paste0(if (params$proc != "none") paste0(params$proc, " 校正后 "), "p < ", params$p.threshold)
    ), collapse = " · ")
  }
  title <- names(graph_builder_modes())[match(mode, graph_builder_modes())]
  fn <- graph_builder_function_name(mode, list(module_table = spec$module_id))
  insight <- list(title = "构网结果", context = item$name,
    lead = sprintf("构建的%s包含 %d 个节点、%d 条边%s。", if (item$summary$directed) "有向网络" else "无向网络",
      item$summary$nodes, item$summary$edges, if (length(groups)) sprintf("，共有 %d 个模块标签", length(groups)) else ""),
    details = details)
  analysis_record(registry, kind = if (is.null(scan_id)) "build" else "rmt_build", title = title,
    inputs = inputs, outputs = c(graph_obj = item$id), params = params,
    method = sprintf("使用 ggNetView::%s() 构建网络%s。", fn, if (!is.null(spec$module_id)) "，按输入模块表分组" else ""),
    insights = list(insight), tables = tables,
    extras = list(builder = mode, source_count = length(spec$source_ids),
                  has_modules = !is.null(spec$module_id), has_annotation = !is.null(spec$annotation_id)))
  reading
}

builder_matrix_result <- function(reading) {
  if (is.null(reading)) return(NULL)
  shiny::div(class = "build-reading",
    shiny::div(class = "text-body-secondary", paste(reading$lines, collapse = "　·　")),
    if (length(reading$coverage)) shiny::div(class = "mt-2", reading$coverage),
    if (length(reading$signs)) shiny::div(class = "build-signs", lapply(reading$signs, shiny::span)))
}

builder_result_card <- function(item, elapsed = NULL, reading = NULL) {
  if (is.null(item)) return(NULL)
  summary <- item$summary
  module <- igraph::vertex_attr(item$data, "Modularity")
  bslib::card(
    bslib::card_header(paste("已构建", item$name)),
    shiny::div(class = "d-flex flex-wrap align-items-center gap-3",
      shiny::tags$strong(sprintf("%d 个节点 · %d 条边", summary$nodes, summary$edges)),
      if (length(module)) sprintf("%d 组模块标签", length(unique(module[!is.na(module)]))),
      if (summary$directed) "有向图" else "无向图",
      if (!is.null(elapsed)) sprintf("耗时 %.2f 秒", elapsed)
    ),
    builder_matrix_result(reading),
    if (summary$nodes > 0L) shiny::div(class = "d-flex flex-wrap align-items-center gap-3",
      workbench_link("Introduction", "在工作台查看"), workbench_link("Visual Lab", "前往绘图"),
      workbench_link("Graph Explorer", "检查节点与边"), workbench_link("Topology", "查看拓扑分析")
    ) else shiny::p("筛选后没有保留节点，请放宽阈值再试。"),
    shiny::tags$details(shiny::tags$summary("查看本次参数"), shiny::tags$pre(as.character(graph_builder_params_json(item$params))))
  )
}

mod_graph_builder_server <- function(id, registry) {
  shiny::moduleServer(id, function(input, output, session) {
    selected <- function(key, choices, fallback = head(unname(choices), 1L)) {
      current <- shiny::isolate(input[[key]])
      if (length(current) && current %in% choices) current else fallback
    }
    output$starter <- shiny::renderUI({
      sources <- registry_choices_by_type(registry, c("matrix", "adjacency", "edge_table", "wgcna_tom", "stringdb", "enrich_go"))
      if (length(sources)) return(NULL)
      bslib::card(
        bslib::card_header("从矩阵或表格开始"),
        shiny::div("构网方式随主数据变化。载入示例即可尝试单矩阵、双矩阵、多矩阵推断，也能从边表、邻接矩阵、STRING 或 TOM 构网。"),
        shiny::div(class = "d-flex align-items-center gap-3 flex-wrap",
          shiny::actionButton(session$ns("examples"), "载入成套示例", class = "btn-primary"),
          workbench_link("Data Hub", "导入自己的数据"))
      )
    })
    shiny::observeEvent(input$examples, {
      tryCatch({
        items <- with_task_feedback(session, "加载示例", session$ns("examples"), register_gallery_examples(registry))
        registry$builder_source <- items$gallery_matrix$id
        notify("已载入示例，选择主数据可切换构网方式。")
      }, error = function(e) notify(conditionMessage(e), "error"))
    })
    # The demo is always available. Prefer newly imported primary data to it.
    shiny::observe({
      choices <- registry_choices_by_type(registry, c("matrix", "adjacency", "edge_table", "wgcna_tom",
                                                       "stringdb", "enrich_go", "graph"))
      demo <- registry$demo_id
      if (length(demo) && length(choices) > 1L) choices <- c(choices[choices != demo], choices[choices == demo])
      default <- selected("source_id", choices)
      imported <- registry$builder_source
      if (length(imported) && imported %in% choices) default <- imported
      shiny::updateSelectInput(session, "source_id", choices = choices, selected = default)
      for (key in c("node_id", "module_id", "annotation_id")) {
        types <- switch(key, module_id = "module_table", node_id = c("node_table", "annotation"),
                        annotation_id = c("annotation", "node_table"))
        items <- c("未选择" = "", registry_choices_by_type(registry, types))
        shiny::updateSelectInput(session, key, choices = items, selected = selected(key, items))
      }
    })
    shiny::observeEvent(input$source_id, {
      source <- registry_get(registry, input$source_id)
      shiny::req(source)
      for (key in c("module_id", "node_id", "annotation_id")) {
        if (isTRUE(nzchar(input[[key]]))) shiny::updateSelectInput(session, key, selected = "")
      }
      choices <- builder_choices_for_type(source$type)
      shiny::updateSelectInput(session, "builder", choices = choices, selected = selected("builder", choices))
      if (source$type == "graph") {
        attrs <- c("自动识别" = "", igraph::vertex_attr_names(source$data))
        shiny::updateSelectInput(session, "module_attr", choices = attrs, selected = "")
      }
      registry$builder_source <- NULL
    })
    shiny::observe({
      shiny::req(input$source_id)
      matrices <- registry_choices(registry, "matrix")
      matrices <- matrices[matrices != input$source_id]
      networks <- registry_choices_by_type(registry, c("graph", "adjacency"))
      networks <- networks[networks != input$source_id]
      shiny::updateSelectInput(session, "source_id_b", choices = matrices, selected = selected("source_id_b", matrices))
      shiny::updateSelectizeInput(session, "multi_source_ids", choices = matrices,
        selected = intersect(shiny::isolate(input$multi_source_ids), unname(matrices)), server = TRUE)
      shiny::updateSelectizeInput(session, "consensus_source_ids", choices = networks,
        selected = intersect(shiny::isolate(input$consensus_source_ids), unname(networks)), server = TRUE)
    })
    shiny::observe({
      directed <- isTRUE(input$directed) && isTRUE(input$builder %in% c("edge_table", "node_edge", "stringdb"))
      choices <- if (directed) c("Walktrap", "Edge_betweenness") else builder_modules()
      shiny::updateSelectInput(session, "module_method", choices = choices, selected = selected("module_method", choices))
    })
    output$other_transforms <- shiny::renderUI({
      shiny::req(input$builder %in% c("double_matrix", "multi_matrix"), input$source_id)
      ids <- builder_matrix_ids(input)[-1]
      if (!length(ids)) return(shiny::p("请在输入区选择其余矩阵。"))
      fields <- lapply(ids, function(id) {
        key <- paste0("transform_", id)
        label <- shiny::isolate(registry_get(registry, id)$name)
        shiny::selectInput(session$ns(key), paste("变换", label), builder_transforms(),
                           selected = selected(key, builder_transforms()))
      })
      do.call(builder_fields, fields)
    })
    output$source_summary <- shiny::renderUI({
      shiny::req(input$source_id, input$builder)
      item <- registry_get(registry, input$source_id)
      shiny::req(!is.null(item), builder_matches_source_type(input$builder, item$type))
      if (item$type == "matrix") {
        items <- lapply(builder_matrix_ids(input), function(id) registry_get(registry, id))
        shiny::req(all(vapply(items, function(x) identical(x$type, "matrix"), logical(1))))
        info <- builder_matrix_summary(items, input$edge_scope %||% "cross")
        return(shiny::tagList(
          shiny::div(class = "text-body-secondary", sprintf("%d 个特征 · %d 个共有样本 · %s 对候选关联",
            info$features, info$samples, format(info$pairs, big.mark = ",", scientific = FALSE, trim = TRUE))),
          if (info$features >= 200L && identical(input$method, "cor") && !identical(input$cor_method, "kendall"))
            shiny::p(class = "text-warning-emphasis", "较大矩阵使用 cor 可能耗时较长。对 Pearson 或 Spearman，可按分析需求选择 Hmisc。"),
          if (input$builder == "double_matrix") shiny::tags$small("按样本 ID 配对，两个矩阵的样本集合须相同。各矩阵的特征 ID 不可重复。"),
          if (input$builder == "multi_matrix") shiny::tags$small("按主矩阵的样本顺序取交集。各矩阵的特征 ID 不可重复。")
        ))
      }
      shiny::div(class = "text-body-secondary", switch(input$builder,
        edge_table = "从前两列读取起点与终点。提供模块表时使用指定归属，否则自动识别模块。",
        node_edge = "节点表决定网络的节点范围，保留没有连边的节点。",
        pie = "节点表首列为 ID，后续数值列作为饼图组成。绘图时请选择 pie 分组与 fr 布局。",
        enrich_go = "从 ONTOLOGY、ID、Count 构建 GO 层次网络，并保留本体分类作为模块。",
        igraph = "使用已有的网络重新计算节点指标。可复用原模块、改用其他节点属性或重新识别模块。",
        stringdb = "保留 STRING 证据列。请根据原始评分量纲设置阈值。",
        consensus = "汇总多张无向网络。优先使用有符号的 correlation，再使用 weight。保留输入顺序以匹配权重。",
        adjacency = "按节点 ID 对齐行列。提供模块表时可构建有向网络。",
        wgcna_tom = "使用预先指定的基因模块。先转换为 TOM 边表，再构建网络。"))
    })

    status <- shiny::reactiveVal("")
    last_result <- shiny::reactiveVal(NULL)
    output$status <- shiny::renderText(status())
    output$result <- shiny::renderUI({
      record <- last_result()
      if (is.null(record)) return(NULL)
      builder_result_card(registry_get(registry, record$id), record$elapsed, record$reading)
    })
    shiny::observeEvent(input$build, {
      status("")
      last_result(NULL)
      started <- proc.time()[["elapsed"]]
      tryCatch({
        result <- with_task_feedback(session, "构建网络", session$ns("build"), {
          request <- builder_request(input, registry)
          safe_graph_builder(input$builder, request$inputs, request$params)
        })
        if (!result$ok) stop(paste(result$message, result$trace), call. = FALSE)
        if (!inherits(result$value, "igraph")) stop("未得到有效的网络对象。", call. = FALSE)
        item <- registry_add(
          registry, name = unique_registry_name(registry, normalize_object_name(input$graph_name, "network_graph")),
          type = "graph", data = result$value, source = paste(request$ids, collapse = ","), params = request$replay
        )
        reading <- builder_record(registry, item, request$params)
        last_result(list(id = item$id, elapsed = proc.time()[["elapsed"]] - started, reading = reading))
        notify(sprintf("网络 %s 已构建，包含 %d 条边。", item$name, item$summary$edges))
      }, error = function(e) {
        status(conditionMessage(e))
        notify(conditionMessage(e), "error")
      })
    })
  })
}
