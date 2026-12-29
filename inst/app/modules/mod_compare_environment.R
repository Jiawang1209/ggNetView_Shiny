comparison_group_layout_choices <- function() {
  c(
    "环形" = "circle",
    "横向" = "row",
    "纵向" = "column",
    "正方形" = "square",
    "菱形" = "diamond",
    "三角形" = "triangle",
    "倒三角" = "triangle_down",
    "蛇形" = "snake",
    "竖向蛇形" = "snake_vertical",
    "竖向蛇形 sin" = "snake_vertical_sin",
    "竖向蛇形 cos" = "snake_vertical_cos",
    "竖向蛇形 -sin" = "snake_vertical_neg_sin",
    "竖向蛇形 -cos" = "snake_vertical_neg_cos",
    "Sin" = "sin",
    "Cos" = "cos",
    "-Sin" = "-sin",
    "-Cos" = "-cos",
    "中心配对" = "center_pairs"
  )
}

comparison_layout_params <- function(
  group_layout = "circle",
  scale_groups = TRUE,
  orientation = "up",
  angle = 0,
  anchor_dist = 6,
  layout_anchor_dist = NULL,
  nrow = NULL,
  ncol = NULL,
  sine_period = 4,
  label_offset = 0.2,
  label_size = 4
) {
  normalize_number <- function(value, default, min = NULL, max = NULL) {
    value <- suppressWarnings(as.numeric(value))
    if (length(value) != 1L || is.na(value) || !is.finite(value)) {
      value <- default
    }
    if (!is.null(min) && value < min) {
      value <- default
    }
    if (!is.null(max)) {
      value <- min(value, max)
    }
    value
  }
  normalize_optional_positive_number <- function(value) {
    value <- suppressWarnings(as.numeric(value))
    if (length(value) != 1L || is.na(value) || !is.finite(value) || value <= 0) {
      return(NULL)
    }
    value
  }
  normalize_optional_positive_integer <- function(value) {
    value <- normalize_optional_positive_number(value)
    if (is.null(value)) {
      return(NULL)
    }
    as.integer(round(value))
  }

  layouts <- unname(comparison_group_layout_choices())
  if (is.null(group_layout) || length(group_layout) != 1L || !group_layout %in% layouts) {
    group_layout <- "circle"
  }
  orientations <- c("up", "down", "left", "right")
  if (is.null(orientation) || length(orientation) != 1L || !orientation %in% orientations) {
    orientation <- "up"
  }

  list(
    group_layout = group_layout,
    scale_groups = isTRUE(scale_groups),
    orientation = orientation,
    angle = normalize_number(angle, default = 0),
    anchor_dist = normalize_number(anchor_dist, default = 6, min = 0.01),
    layout_anchor_dist = normalize_optional_positive_number(layout_anchor_dist),
    nrow = normalize_optional_positive_integer(nrow),
    ncol = normalize_optional_positive_integer(ncol),
    sine_period = normalize_number(sine_period, default = 4, min = 0.01),
    label_offset = normalize_number(label_offset, default = 0.2, min = 0),
    label_size = normalize_number(label_size, default = 4, min = 0.1)
  )
}

comparison_layout_params_for_multi_group <- function(params) {
  # ggNetView_multi builds a patchwork. Group layout, sine and link options
  # only apply to ggNetView_multi_link.
  list(scale = params$scale_groups, orientation = params$orientation,
       angle = params$angle, nrow = params$nrow, ncol = params$ncol)
}

mod_compare_environment_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::navset_tab(
    bslib::nav_panel("多网络比较", mod_network_compare_ui(ns("networks"))),
    bslib::nav_panel("环境关联", mod_environment_links_ui(ns("environment")))
  )
}

comparison_labels <- function(x) {
  if (length(x) <= 3L) return(paste(x, collapse = "、"))
  sprintf("%s 等 %d 个", paste(x[1:2], collapse = "、"), length(x))
}

comparison_density_text <- function(density, labels) {
  ok <- is.finite(density)
  values <- density[ok]
  labels <- labels[ok]
  if (!length(values)) return("没有可计算密度的网络。")
  if (length(values) == 1L) return(sprintf("仅 %s 可计算密度，为 %s。", labels, insight_pct(values)))
  lo <- min(values)
  hi <- max(values)
  if (hi == lo) return(sprintf("%d 个网络的密度均为 %s。", length(values), insight_pct(hi)))
  digits <- 1L
  while (digits < 8L && insight_pct(hi, digits) == insight_pct(lo, digits)) digits <- digits + 1L
  sprintf("%s 的密度最高（%s），%s 最低（%s），相差 %s 个百分点。",
    comparison_labels(labels[values == hi]), insight_pct(hi, digits),
    comparison_labels(labels[values == lo]), insight_pct(lo, digits), insight_num(100 * (hi - lo), digits))
}

# Compare the input graphs, not the connecting lines drawn between panels.
# Integer vertex indices make endpoint keys unambiguous even for names with separators.
network_comparison_insight <- function(graphs, result, params) {
  if (length(result$comparison_pairs)) {
    graphs <- graphs[unique(unlist(result$comparison_pairs, use.names = FALSE))]
  }
  ids <- lapply(graphs, function(g) as.character(igraph::vertex_attr(g, "name")))
  labels <- names(graphs)
  title <- "节点与连接重叠"
  context <- comparison_labels(labels)
  if (length(graphs) < 2L || any(vapply(ids, function(x) {
    !length(x) || anyNA(x) || any(!nzchar(x)) || anyDuplicated(x) > 0L
  }, logical(1)))) {
    return(list(title = title, context = context,
      lead = "比较重叠需要至少两个不同的网络，且每个网络内的节点名称必须完整、唯一。"))
  }
  pool <- unique(unlist(ids, use.names = FALSE))
  common <- length(Reduce(intersect, ids))
  lead <- if (common == length(pool)) {
    sprintf("%d 个网络的节点完全相同，共有 %d 个。", length(graphs), common)
  } else {
    sprintf("%d 个网络合计有 %d 个不同节点，其中 %d 个在所有网络中出现（%s）。",
            length(graphs), length(pool), common, insight_pct(common / length(pool)))
  }
  detail <- character()
  directed <- vapply(graphs, igraph::is_directed, logical(1))
  note <- "按完整输入网络的节点名和端点比较，忽略边权、自环和重复边。"
  if (length(unique(directed)) == 1L) {
    counts <- integer(length(graphs))
    for (i in seq_along(graphs)) {
      index <- match(ids[[i]], pool)
      endpoints <- igraph::as_edgelist(graphs[[i]], names = FALSE)
      a <- index[endpoints[, 1]]
      b <- index[endpoints[, 2]]
      keep <- a != b
      if (!directed[1]) {
        low <- pmin(a, b)
        b <- pmax(a, b)
        a <- low
      }
      # A double can represent every integer through 2^53. Keep only the
      # running intersection instead of materializing every network's edge set.
      keys <- if (length(pool) <= sqrt(2^53)) (a[keep] - 1) * length(pool) + b[keep] else
        paste(a[keep], b[keep])
      keys <- unique(keys)
      counts[i] <- length(keys)
      shared_keys <- if (i == 1L) keys else intersect(shared_keys, keys)
    }
    shared <- length(shared_keys)
    if (length(graphs) == 2L) {
      total <- sum(counts) - shared
      if (total > 0L) lead <- paste0(lead, sprintf("合并去重后有 %d 条连接，双方共有 %d 条（%s）。",
                                               total, shared, insight_pct(shared / total)))
      if (shared == min(counts) && min(counts) > 0L && diff(counts) != 0L) {
        detail["连接差异"] <- sprintf("%s 包含 %s 的全部连接，另有 %d 条独有连接。",
          labels[which.max(counts)], labels[which.min(counts)], abs(diff(counts)))
      } else if (shared < total) {
        detail["连接差异"] <- sprintf("%s 独有 %d 条，%s 独有 %d 条。",
          labels[1], counts[1] - shared, labels[2], counts[2] - shared)
      }
    } else {
      detail["网络内连接"] <- sprintf("所有网络共有 %d 条，各网络分别有 %d 至 %d 条。",
                                      shared, min(counts), max(counts))
    }
    possible <- choose(lengths(ids), 2) * if (directed[1]) 2 else 1
    detail["连接密度"] <- comparison_density_text(counts / possible, labels)
    if (directed[1]) note <- paste0(note, "有向边按方向区分。")
  } else {
    note <- "输入同时包含有向和无向网络，仅比较节点重叠，不合并统计边。"
  }
  if (!params$link_level %in% c("Node", "None")) {
    criterion <- if (identical(params$sig_by, "FDR")) "每个网络对内 BH 校正后 P" else "原始 P"
    detail["模块重叠"] <- sprintf("按%s < 0.05 筛选%s，保留 %d 个模块对。", criterion,
      if (isTRUE(params$drop_others)) "并排除 Others" else "", NROW(result$info))
  }
  list(title = title, lead = lead, details = detail, note = note, context = context)
}

grouped_network_insight <- function(summary, params) {
  used <- summary[summary$included, ]
  sizes <- range(used$sample_count)
  samples <- if (sizes[1] == sizes[2]) sprintf("每组 %d 个样本", sizes[1]) else
    sprintf("每组 %d 至 %d 个样本", sizes[1], sizes[2])
  detail <- c("构网样本" = sprintf("%d 组参与构网，%s。", nrow(used), samples))
  ok <- is.finite(used$density)
  if (any(ok)) {
    i <- which.max(used$density)
    detail["网络规模"] <- sprintf("%s 有 %d 个节点，%.0f 个可能的节点对中有 %d 对相连。",
      used$Group[i], used$nodes[i], choose(used$nodes[i], 2), used$edges[i])
  }
  if (params$method == "SpiecEasi") {
    detail["连接筛选"] <- paste("按 SpiecEasi", params$SpiecEasi.method, "估计的邻接关系构网。")
  } else {
    p <- if (params$proc == "none") "原始 P" else paste(params$proc, "校正 P")
    detail["连接筛选"] <- sprintf("|r| ≥ %s 且 %s < %s。", insight_num(params$r.threshold),
                                  p, insight_num(params$p.threshold))
  }
  note <- if (is.null(params$group_metadata)) "自动分组仅供演示，不能据此推断组间差异。" else
    "密度按各组图中实际保留的节点计算，未检验组间差异。"
  if (any(!summary$included)) note <- paste0(comparison_labels(summary$Group[!summary$included]),
    " 样本不足，未参与比较。", note)
  list(title = "分组网络密度", context = paste(c(params$method,
    if (params$method %in% c("cor", "WGCNA")) params$cor.method), collapse = " · "),
    lead = comparison_density_text(used$density, used$Group), details = detail, note = note)
}

environment_mantel_text <- function(params, adaptive) {
  columns <- adaptive || (identical(params$mantel_kind, "col_vs_col") &&
    identical(params$mantel_scope %||% "columns", "columns"))
  if (columns) {
    tail <- switch(params$mantel.alternative %||% "two.sided",
                   less = "左尾", greater = "右尾", "双侧")
    distance <- "逐列计算欧氏距离"
  } else {
    tail <- "右尾"
    distance <- sprintf("特征用 %s 距离，环境用 %s 距离", params$spec_dist_method, params$env_dist_method)
  }
  control <- if (identical(params$mantel_scope, "partial")) "，控制协变量的欧氏距离" else ""
  sprintf("%s%s，%s检验，置换次数设为 %d。", distance, control, tail,
          if (adaptive) 999L else params$permutations)
}

# Pvalue is raw for the cross-matrix tests in ggNetView 0.3.0. Triple
# heatmaps instead store the selected adjustment in the plotted link layer.
environment_association_insight <- function(stats, params, title, adaptive = FALSE) {
  mantel <- identical(params$relation_method, "mantel") || !is.null(params$mantel_scope)
  module <- !is.null(params$module_index)
  triple <- !is.null(params$link_p_adjust)
  method <- if (mantel) params$mantel.method2 %||% params$method else params$cor.method
  context <- paste(c(if (mantel && is.null(params$mantel_scope)) "Mantel", method), collapse = " · ")
  if (module) {
    index <- if (mantel && identical(params$mantel_kind, "block_vs_col")) "模块内特征整体" else
      if (params$module_index == "eigengene") "模块第一主成分" else
      if (params$abundance_type == "sum") "模块总丰度" else "模块平均丰度"
    context <- paste(index, context, sep = " · ")
  }
  if (!nrow(stats)) return(list(title = title, context = context,
    lead = "本次没有返回跨矩阵检验，请检查分块选择和可用样本数。"))

  r <- stats$Correlation
  p <- stats$Pvalue
  valid <- is.finite(r)
  tested <- is.finite(p)
  p_name <- if (triple && params$link_p_adjust != "none")
    paste(params$link_p_adjust, "校正 P") else "原始 P"
  if (!any(valid)) {
    lead <- "没有可用的相关系数。请检查是否有常数列或有效样本不足的配对。"
  } else if (all(r[valid] == 0)) {
    lead <- sprintf("%d 个可计算的相关系数均为 0。", sum(valid))
  } else {
    best <- max(abs(r[valid]))
    ties <- which(valid & abs(abs(r) - best) <= 8 * .Machine$double.eps * best)
    i <- ties[1]
    label <- function(x) if (is.na(x) || !nzchar(x)) "未命名" else as.character(x)
    pair <- paste0(if (module) "模块 ", label(stats$ID[i]), " 与 ", label(stats$Type[i]))
    direction <- if (r[i] > 0) "正" else "负"
    if (mantel) pair <- paste0(pair, " 的样本间距离")
    strongest <- if (length(ties) > 1L)
      sprintf("按系数绝对值，%d 对并列最强。其中，", length(ties)) else ""
    rank <- if (sum(valid) > 1L && length(ties) == 1L) " 的关联最强，" else " "
    p_text <- if (!tested[i]) "P 值缺失" else if (p[i] > 0.05 && round(p[i], 4L) == 0.05)
      paste(p_name, "> 0.05") else paste(p_name, "=", insight_num(p[i], 4L))
    lead <- sprintf("%s%s%s呈%s相关（系数 %s，%s）。",
                    strongest, pair, rank, direction, insight_num(r[i]), p_text)
  }
  checks <- if (!any(tested)) "没有可用的 P 值，无法判断是否达到检验阈值。" else {
    n <- sum(tested & p <= 0.05)
    bh <- sum(is.finite(stats$Pvalue_BH) & stats$Pvalue_BH <= 0.05)
    if (!n) {
      sprintf("%d 项有效检验的%s均大于 0.05。", sum(tested),
              if (triple) paste0(" ", p_name, " ") else "原始 P 和 BH 校正 P ")
    } else if (triple) {
      sprintf("%d 项检验中，%d 项的 %s ≤ 0.05。", sum(tested), n, p_name)
    } else {
      sprintf("%d 项检验中，%d 项原始 P ≤ 0.05，全部检验统一做 BH 校正后有 %d 项达到该阈值。",
              sum(tested), n, bh)
    }
  }
  detail <- c("检验结果" = checks)
  if (sum(valid) > 1L && any(r[valid] != 0)) {
    detail["关联方向"] <- sprintf("%d 对为正，%d 对为负%s。", sum(r[valid] > 0), sum(r[valid] < 0),
      if (any(r[valid] == 0)) sprintf("，%d 对为零", sum(r[valid] == 0)) else "")
  }
  if (any(!valid | !tested)) detail["缺失情况"] <- sprintf("%d 对缺少系数，%d 对缺少 P 值。",
                                                           sum(!valid), sum(!tested))
  if (mantel) detail["距离与置换"] <- environment_mantel_text(params, adaptive)
  note <- if (mantel) "方向描述两组样本间距离的关系，不能据此判断原始变量同向或反向变化。" else
    if (triple) "只统计中心特征与环境变量之间的连线。中心特征按节点顺序匹配，不按度数排名。" else
    if (isTRUE(params$drop_nonsig) || isTRUE(params$spec_collapse))
      "解读使用完整的跨矩阵明细，包括图中隐藏或合并的记录。" else
      "系数绝对值表示关联强弱，不能单凭关联推断因果。"
  list(title = title, context = context, lead = lead, details = detail, note = note)
}

triple_association_insight <- function(result, params) {
  links <- comparison_layer(result$plot, c("Sample", "Experiment", "Value", "Pvalue"))
  if (is.null(links)) return(list(title = "网络三联图",
    lead = sprintf("匹配到 %d 个中心特征，图中未提供可核对的跨矩阵检验。", ncol(result$experiment))))
  stats <- data.frame(ID = links$Experiment, Type = links$Sample, Correlation = links$Value,
                      Pvalue = links$Pvalue)
  environment_association_insight(stats, params, "中心特征与环境")
}

comparison_report_method <- function(kind, params) {
  coefficient <- function(x) switch(x, pearson = "Pearson", spearman = "Spearman", kendall = "Kendall", x)
  if (kind == "compare") {
    modules <- if (params$link_level %in% c("None", "Node")) "" else
      if (params$sig_by == "FDR") "，在每对网络内按 BH 校正 P < 0.05 筛选重叠模块" else
        "，按原始 P < 0.05 筛选重叠模块"
    return(paste0("按同名节点及连接端点比较网络", modules,
                  if (params$include_topology_summary) "，并比较静态拓扑指标", "。"))
  }
  if (kind == "grouped") {
    groups <- if (!is.null(params$group_metadata)) "按分组表划分样本" else
      if (params$split == "alternating") "按奇偶列分组演示" else "按前后两半分组演示"
    method <- switch(params$method,
      SpiecEasi = paste("SpiecEasi", params$SpiecEasi.method),
      SPARCC = sprintf("SparCC（%d 次置换）", as.integer(params$sparcc_R)),
      WGCNA = sprintf("WGCNA 的 %s 相关系数", coefficient(params$cor.method)),
      paste(coefficient(params$cor.method), "相关系数"))
    return(sprintf("%s，各组采用 %s，独立构网并按保留节点计算无向网络密度。", groups, method))
  }
  if (kind == "triple") {
    adjust <- function(x) if (x == "none") "不校正" else paste("用", x, "校正")
    return(sprintf("按节点顺序匹配中心特征，采用 %s 相关分析，跨矩阵 P 值%s，环境矩阵内 P 值%s。",
                   coefficient(params$cor.method), adjust(params$link_p_adjust), adjust(params$env_p_adjust)))
  }
  target <- if (kind == "module") "模块和环境变量" else "特征和环境变量"
  test <- if (kind == "mantel" || identical(params$relation_method, "mantel")) {
    scope <- switch(params$mantel_scope %||% "columns",
      partial = "分块偏 Mantel", blocks = "分块 Mantel", " Mantel")
    sprintf("采用 %s 系数对%s的样本间距离进行%s 检验", coefficient(params$mantel.method2), target, scope)
  } else sprintf("对%s做 %s 相关分析", target, coefficient(params$cor.method))
  paste0("按样本 ID 对齐，", test, "，对返回的跨矩阵检验统一做 BH 校正。")
}

# Compact views for Word. The registered results retain all rows and columns.
comparison_report_tables <- function(kind, tables, plot, params) {
  view <- function(table, ...) {
    if (!is.data.frame(table) || !nrow(table)) return(NULL)
    columns <- c(...)
    stats::setNames(table[unname(columns)], names(columns))
  }
  out <- switch(kind,
    compare = list(
      "跨网络连线" = view(tables$summary, "网络一" = "group_a", "网络二" = "group_b",
                            "层级" = "link_level", "连线数" = "link_count"),
      "模块重叠" = view(tables$overlap, "网络一" = "GroupA", "模块一" = "modA",
        "网络二" = "GroupB", "模块二" = "modB", "共有节点" = "overlap", "原始 P" = "pvalue", "BH 校正 P" = "FDR"),
      "静态拓扑指标" = view(tables$topology, "网络" = "graph", "指标" = "Topology", "数值" = "Value")),
    grouped = list(
      "各组网络规模与密度" = view(tables$summary, "分组" = "Group", "样本数" = "sample_count",
        "节点数" = "nodes", "边数" = "edges", "密度" = "density"),
      "样本分组" = view(tables$stats, "样本" = "Sample", "分组" = "Group")),
    triple = {
      links <- comparison_layer(plot, c("Sample", "Experiment", "Value", "Pvalue"))
      p <- if (params$link_p_adjust == "none") "原始 P" else paste(params$link_p_adjust, "校正 P")
      list("中心特征与环境变量" = view(links, "中心特征" = "Experiment", "环境变量" = "Sample",
            "系数" = "Value", stats::setNames("Pvalue", p)),
           "网络节点" = view(tables$stats, "节点" = "node", "分组" = "annotation", "中心特征" = "hub"))
    },
    {
      blocks <- kind == "mantel" && params$mantel_scope %in% c("blocks", "partial")
      feature <- if (kind == "module") "模块" else
        if (blocks || identical(params$mantel_kind, "block_vs_col")) "特征分块" else "特征"
      env <- if (blocks) "环境分块" else "环境变量"
      list(
        "跨矩阵检验" = view(tables$stats, stats::setNames(c("ID", "Type"), c(feature, env)),
          "系数" = "Correlation", "原始 P" = "Pvalue", "BH 校正 P" = "Pvalue_BH"),
        "分块汇总" = view(tables$summary, "特征分块" = "spec_block", "环境分块" = "env_block",
          "记录数" = "link_count", "原始 P ≤ 0.05" = "significant_count", "最强配对" = "strongest_link"))
    }
  )
  Filter(Negate(is.null), out)
}

# Only create the observers used by this subpage. No computation is bound
# to parameter edits, registry additions, tab switches or viewport changes.
mod_compare_environment_server <- function(id, registry, section = "both") {
  shiny::moduleServer(id, function(input, output, session) {
    if (section == "both") {
      mod_network_compare_server("networks", registry)
      mod_environment_links_server("environment", registry)
      return(invisible(NULL))
    }
    is_compare <- identical(section, "compare")
    if (is_compare) network_test_server(input, output, session, registry)
    latest <- shiny::reactiveVal(NULL)
    status <- shiny::reactiveVal("")
    previous_inputs <- NULL

    shiny::observe({
      items <- registry$items
      active <- registry$active_graph
      types <- vapply(items, function(x) x$type, character(1))
      items <- items[types %in% c("matrix", "env_matrix", "graph", "sample_metadata")]
      ids <- list(names(items), active)
      if (identical(ids, previous_inputs)) return()
      changed_graph <- !identical(previous_inputs[[2L]], active)
      previous_inputs <<- ids
      choices <- function(type) {
        selected <- Filter(function(x) identical(x$type, type), items)
        stats::setNames(vapply(selected, function(x) x$id, character(1)),
                        vapply(selected, function(x) x$name, character(1)))
      }
      update <- function(key, values, preferred = NULL) {
        old <- shiny::isolate(input[[key]])
        candidates <- c(preferred, old, unname(values))
        selected <- utils::head(candidates[candidates %in% values], 1L)
        shiny::updateSelectInput(session, key, choices = values, selected = selected)
      }
      graphs <- choices("graph")
      matrices <- choices("matrix")
      if (is_compare) {
        chosen <- intersect(shiny::isolate(input$compare_graph_ids), unname(graphs))
        if (!length(chosen) || identical(chosen, registry$demo_id)) {
          examples <- graphs[names(graphs) %in% c("gallery_matrix_graph", "gallery_edge_module_graph")]
          preferred <- if (identical(active, registry$demo_id)) examples else intersect(active, graphs)
          chosen <- utils::head(unique(c(unname(preferred), unname(graphs))), 2L)
        }
        shiny::updateSelectizeInput(session, "compare_graph_ids", choices = graphs, selected = chosen)
        metadata <- choices("sample_metadata")
        update("multi_matrix_id", matrices[order(names(matrices) != "gallery_grouped_matrix")])
        metadata <- metadata[order(names(metadata) != "gallery_grouped_metadata")]
        update("multi_group_id", c(metadata, "未选择" = ""),
               if (!shiny::isTruthy(shiny::isolate(input$multi_matrix_id))) utils::head(metadata, 1L))
      } else {
        env <- c(choices("env_matrix"), matrices)
        update("spec_id", matrices)
        update("env_id", env, if (!shiny::isTruthy(shiny::isolate(input$env_id))) setdiff(env, utils::head(matrices, 1L)))
        update("control_id", env)
        preferred <- if (changed_graph) active
        if (identical(active, registry$demo_id) &&
            (!shiny::isTruthy(shiny::isolate(input$module_graph_id)) ||
             identical(shiny::isolate(input$module_graph_id), registry$demo_id))) {
          preferred <- graphs[names(graphs) == "gallery_matrix_graph"]
        }
        update("module_graph_id", graphs, preferred)
        update("triple_graph_id", graphs, preferred)
      }
    })

    # Derive names from the monotone registry counter. Do not touch the
    # global random stream shared with stochastic methods.
    save_outputs <- function(kind, base, ids, params, plot, tables) {
      source <- paste(ids, collapse = ",")
      suffix <- switch(kind,
        compare = c(stats = "links", summary = "link_summary"),
        grouped = c(stats = "groups"), triple = c(stats = "summary"), character())
      values <- c(list(plot = plot), tables)
      outputs <- character()
      for (key in names(values)) {
        data <- values[[key]]
        if (is.null(data) || (is.data.frame(data) && !nrow(data))) next
        label <- if (key %in% names(suffix)) suffix[[key]] else key
        name <- sprintf("%s_%s_%04d", base, label, shiny::isolate(registry$counter) + 1L)
        type <- if (key == "plot") "plot" else "result"
        outputs[key] <- registry_add(registry, name, type, data, source = source, params = params)$id
      }
      outputs
    }
    get_item <- function(id, label) {
      if (!length(id) || !nzchar(id) || is.null(registry_get(registry, id))) {
        stop("请先选择", label, "。", call. = FALSE)
      }
      registry_get(registry, id)
    }
    checked <- function(result) {
      if (!isTRUE(result$ok)) {
        stop(paste(c(result$message, result$trace), collapse = " · "), call. = FALSE)
      }
      result$value
    }
    attempt <- function(expr) {
      tryCatch(force(expr), error = function(e) {
        latest(NULL)
        status(conditionMessage(e))
        shiny::showNotification(conditionMessage(e), type = "error", duration = 8)
        invisible(NULL)
      })
    }
    # Only analytical settings matter here. Changing tabs, sorting a table or
    # adding unrelated registry entries must not invalidate a completed result.
    insight_inputs <- function() {
      task <- input$task %||% if (is_compare) "compare" else "standard"
      fields <- switch(task,
        compare = c("compare_graph_ids", "link_level", "sig_by", "comparison_pairs", "drop_others", "include_topology"),
        grouped = c("multi_matrix_id", "multi_group_id", "multi_split", "multi_method", "multi_cor",
                    "multi_r", "multi_p", "multi_proc", "multi_spiec", "multi_sparcc", "seed"),
        triple = c("triple_graph_id", "triple_feature_count", "triple_link_adjust", "triple_env_adjust", "cor_method"),
        mantel = c("mantel_scope", if (identical(input$mantel_scope, "partial")) "control_id",
                   if (!identical(input$mantel_scope, "columns")) c("env_blocks", "spec_blocks")),
        c("cor_method", "relation_method", "env_blocks", "drop_nonsig",
          if (task == "module") c("module_graph_id", "module_index", "module_abundance_type")
          else c("spec_blocks", "env_spec_pairs", "spec_collapse")))
      if (task == "mantel" || (task != "triple" && identical(input$relation_method, "mantel"))) {
        fields <- c(fields, "mantel_method", "mantel_seed", "mantel_kind", "mantel_alternative",
                    "mantel_permutations", "env_dist_method", "spec_dist_method")
      }
      fields <- c("task", if (!is_compare) c("spec_id", "env_id"), fields)
      lapply(fields, function(key) input[[key]])
    }
    source_versions <- function(ids) {
      lapply(registry$items[ids], function(item) item$created_at)
    }
    publish <- function(title, metrics, tables, plot = NULL, adaptive = FALSE, notes = character(),
                        insight, kind, base, ids, params) {
      outputs <- save_outputs(kind, base, ids, params, plot, tables)
      tab <- if (is.null(plot)) "stats" else if (adaptive) "adaptive" else "plot"
      all_tabs <- if (is_compare) c("plot", "stats", "summary", "topology", "overlap", "report") else
        c("plot", "adaptive", "stats", "summary", "report")
      available <- names(Filter(function(x) is.data.frame(x) && nrow(x) > 0, tables))
      # Keep a useful empty-state explanation when no link met the cutoff.
      if (is_compare && "summary" %in% names(tables)) available <- c(available, "summary")
      if (is.null(plot)) available <- c(available, "stats")
      latest(list(metrics = metrics, tables = tables, plot = plot, tab = tab, insight = insight,
                  inputs = insight_inputs(), ids = ids, versions = source_versions(ids)))
      bslib::nav_show("results", tab, select = TRUE, session = session)
      for (key in setdiff(all_tabs, tab)) {
        if (key %in% available) bslib::nav_show("results", key, session = session)
        else bslib::nav_hide("results", key, session = session)
      }
      status(paste(c(paste0("最近结果 · ", title), notes), collapse = "  "))
      # Recording is independent of the completed calculation. A report
      # failure must leave the plot, tables and registered objects intact.
      tryCatch({
        analysis_record(registry, kind = kind, title = title, inputs = ids, outputs = outputs,
          params = params, method = comparison_report_method(kind, params),
          insights = list(insight), tables = comparison_report_tables(kind, tables, plot, params),
          plots = if (is.null(plot)) list() else stats::setNames(list(plot), title),
          extras = if (length(notes)) list(notes = notes) else list())
      }, error = function(e) {
        status(paste(status(), "本次结果未能加入报告。", conditionMessage(e)))
      })
    }

    if (is_compare) {
      layout_params <- function() comparison_layout_params(
        group_layout = input$compare_layout,
        scale_groups = input$scale_groups,
        orientation = input$compare_orientation,
        angle = input$compare_angle,
        anchor_dist = input$compare_anchor_dist,
        layout_anchor_dist = input$compare_layout_anchor_dist,
        nrow = input$compare_nrow,
        ncol = input$compare_ncol,
        sine_period = input$compare_sine_period,
        label_offset = input$compare_label_offset,
        label_size = input$compare_label_size
      )
      graphic_params <- function() {
        if (isTRUE(input$common_positions)) {
          if (is.null(input$reference_file)) stop("请上传覆盖所有网络节点的坐标表。")
          return(list(layout_reference = read_layout_reference(input$reference_file$datapath),
                      seed = input$seed %||% 1115L))
        }
        layout <- input$single_layout %||% "fr"
        c(list(layout = layout, layout_module = if (layout %in% c("forceatlas2", position_layouts)) position_mode(input, layout) else input$layout_module %||% "adjacent",
               seed = input$seed %||% 1115L, k_nn = 2L), network_layout_params(input, layout))
      }
      shiny::observeEvent(input$run_compare, attempt({
        if (length(unique(input$compare_graph_ids)) < 2L) stop("请选择至少两个网络。", call. = FALSE)
        items <- lapply(input$compare_graph_ids, get_item, label = "网络")
        graphs <- stats::setNames(lapply(items, "[[", "data"), vapply(items, "[[", "", "name"))
        params <- c(graphic_params(), comparison_current_args(layout_params()), list(
          link_level = input$link_level %||% "Module&Node",
          sig_by = input$sig_by %||% "pvalue",
          comparison_pairs = input$comparison_pairs,
          include_topology_summary = isTRUE(input$include_topology),
          link_curve = isTRUE(input$link_curve), link_curve_mode = input$link_curve_mode %||% "outward",
          link_curvature = input$link_curvature %||% 0.2, link_width_node = input$node_width %||% 1,
          link_width_module = input$module_width %||% 1, network_outline = isTRUE(input$network_outline),
          drop_others = isTRUE(input$drop_others)
        ))
        result <- checked(with_task_feedback(session, "网络比较", session$ns("run_compare"),
          safe_multi_network_compare(graphs, params = params)))
        tables <- list(stats = result$link_table, summary = result$link_summary,
                       overlap = result$info, topology = result$topology_table, report = result$link_report)
        matched <- if (params$link_level %in% c("Node", "None")) "未检验" else NROW(result$info)
        publish("多网络比较", c("网络" = length(graphs), "跨网络连线" = nrow(result$link_table),
          "匹配模块对" = matched), tables, result$plot, notes = result$comparison_warnings,
          insight = network_comparison_insight(graphs, result, params),
          kind = "compare", base = "multi_network_compare", ids = input$compare_graph_ids, params = params)
      }))

      shiny::observeEvent(input$run_multi_group, attempt({
        matrix <- get_item(input$multi_matrix_id, "特征矩阵")
        group_id <- input$multi_group_id %||% ""
        groups <- if (nzchar(group_id)) {
          get_item(group_id, "分组表")$data
        } else default_group_info_for_matrix(matrix$data, input$multi_split %||% "halves")
        params <- c(graphic_params(), comparison_layout_params_for_multi_group(layout_params()), list(
          method = input$multi_method %||% "cor", cor.method = input$multi_cor %||% "pearson",
          r.threshold = input$multi_r %||% 0.2, p.threshold = input$multi_p %||% 1,
          proc = input$multi_proc %||% "none", show_legends = isTRUE(input$multi_legend),
          SpiecEasi.method = input$multi_spiec %||% "mb", sparcc_R = input$multi_sparcc %||% 20L
        ))
        result <- checked(with_task_feedback(session, "分组构网", session$ns("run_multi_group"),
          safe_multi_group_network(matrix$data, group_info = groups, params = params)))
        if (nzchar(group_id)) params$group_metadata <- group_id else params$split <- input$multi_split %||% "halves"
        summary <- grouped_network_summary(result)
        counts <- table(result$group_info$Group)
        publish("分组网络", c("分组" = length(counts), "样本" = sum(counts),
          "最小组样本数" = min(counts)), list(stats = result$group_info, summary = summary), result$plot,
          insight = grouped_network_insight(summary, params), kind = "grouped", base = "multi_group_network",
          ids = c(matrix$id, if (nzchar(group_id)) group_id), params = params,
          notes = if (any(!result$group_info$included)) "少于 3 个样本的组无法检验相关性，未绘制连线。")
      }))
    } else {
      inputs <- function(graph_id = NULL) {
        if (identical(input$spec_id, input$env_id) && length(input$spec_id)) {
          stop("请选择不同的特征矩阵和环境矩阵。", call. = FALSE)
        }
        feature <- get_item(input$spec_id, "特征矩阵")
        environment <- get_item(input$env_id, "环境矩阵")
        aligned <- align_environment_samples(feature$data, environment$data)
        aligned$feature <- feature$data
        aligned$ids <- c(feature$id, environment$id)
        if (!is.null(graph_id)) {
          graph <- get_item(graph_id, "匹配特征矩阵的网络")
          aligned$graph <- graph$data
          aligned$ids <- c(aligned$ids, graph$id)
        }
        aligned
      }
      mantel_params <- function() {
        params <- environment_mantel_params(
          method = input$mantel_method, alternative = input$mantel_alternative,
          spec_dist_method = input$spec_dist_method, env_dist_method = input$env_dist_method,
          permutations = input$mantel_permutations
        )
        params$seed <- input$mantel_seed %||% 1115L
        params$mantel_kind <- input$mantel_kind %||% "block_vs_col"
        params
      }
      heatmap_params <- function(mode) {
        if (mode == "adaptive" && identical(input$env_group_layout, "arc")) {
          stop("自适应热图不支持 arc 排列，请选择其他布局或使用特征与环境热图。", call. = FALSE)
        }
        geometry <- environment_geometry_params(
          orientation_text = input$env_orientation,
          spec_layout_text = input$env_spec_layouts,
          group_layout = input$env_group_layout,
          group_angle = input$env_group_angle, group_arc_angle = input$env_group_arc_angle,
          anchor_dist = input$env_anchor_dist, distance = input$env_distance,
          nrow = input$env_nrow, ncol = input$env_ncol, scale_networks = input$env_scale_networks,
          core_point_size = input$env_core_point_size, heatmap_label_size = input$env_heatmap_label_size,
          heatmap_sig_size = input$env_heatmap_sig_size, heatmap_point_size = input$env_heatmap_point_size,
          sig_line_width_min = input$env_sig_line_width_min, sig_line_width_max = input$env_sig_line_width_max,
          sig_line_color_low = input$env_sig_line_color_low, sig_line_color_high = input$env_sig_line_color_high,
          sig_line_alpha = input$env_sig_line_alpha
        )
        if (!is.null(geometry$SigLineColor)) grDevices::col2rgb(geometry$SigLineColor)
        # Convert degrees explicitly so values up to 6 degrees are not treated as radians.
        for (key in intersect(c("group_angle", "group_arc_angle"), names(geometry))) {
          geometry[[key]] <- geometry[[key]] * pi / 180
        }
        params <- c(geometry, list(
          relation_method = input$relation_method %||% "correlation",
          cor.method = input$cor_method %||% "pearson", drop_nonsig = isTRUE(input$drop_nonsig),
          HeatmapLabelOrient = input$env_label_angle %||% 55,
          env_blocks = input$env_blocks
        ))
        if (params$relation_method == "mantel") {
          mantel <- mantel_params()
          params$mantel.method2 <- mantel$method
          params$mantel.seed <- mantel$seed
          if (mode != "adaptive") {
            params$mantel_kind <- mantel$mantel_kind
            params$permutations <- mantel$permutations
            params$spec_dist_method <- mantel$spec_dist_method
            params$env_dist_method <- mantel$env_dist_method
          }
        }
        if (mode == "module") {
          params$module_index <- input$module_index %||% "eigengene"
          params$abundance_type <- input$module_abundance_type %||% "sum"
          params$layout <- input$module_layout %||% "circle"
          params$layout_module <- if (params$layout %in% position_layouts) position_mode(input, params$layout) else "adjacent"
          params <- c(params, network_layout_params(input, params$layout))
          params <- params[!names(params) %in% c("group_layout", "spec_layout", "group_angle",
            "group_arc_angle", "anchor_dist", "nrow", "ncol", "scale_networks", "CorePointSize")]
        } else {
          params$spec_blocks <- input$spec_blocks
          params$env_spec_pairs <- input$env_spec_pairs
          if (mode == "standard") params$spec_collapse <- isTRUE(input$spec_collapse)
          else params$group_angle <- params$group_arc_angle <- NULL
        }
        params
      }
      save_associations <- function(data, result, params, base, title, kind) {
        adaptive <- kind == "adaptive"
        stats <- result$stats
        if (nrow(stats) && !"method" %in% names(stats)) stats$method <- "mantel"
        info <- interpret_environment_links(stats)
        tables <- list(stats = info$details, summary = info$summary, report = info$report)
        if (!is.null(result$plot)) {
          params$draw_curves <- isTRUE(input$draw_curves)
          if (params$draw_curves) result$plot <- result$curved_plot
        }
        publish(title, c("样本" = nrow(data$spec), "关联记录" = nrow(info$details),
          "原始 P ≤ 0.05" = sum(info$details$significant)), tables, result$plot, adaptive,
          insight = environment_association_insight(info$details, params, title, adaptive),
          kind = kind, base = base, ids = data$ids, params = params,
          notes = result$block_warnings)
      }

      shiny::observeEvent(input$run_environment, attempt({
        data <- inputs()
        params <- heatmap_params("standard")
        result <- checked(with_task_feedback(session, "关联热图", session$ns("run_environment"),
          safe_environment_heatmap(data$env, data$spec, params = params)))
        save_associations(data, result, params, "environment_link", "特征与环境热图", "standard")
      }))
      shiny::observeEvent(input$run_environment_manual, attempt({
        data <- inputs()
        params <- heatmap_params("adaptive")
        result <- checked(with_task_feedback(session, "自适应热图", session$ns("run_environment_manual"),
          safe_link_heatmap_adaptive(data$env, data$spec, params = params)))
        save_associations(data, result, params, "manual_environment_heatmap", "自适应热图", "adaptive")
      }))
      shiny::observeEvent(input$run_module_environment, attempt({
        data <- inputs(input$module_graph_id %||% "")
        params <- heatmap_params("module")
        if (is.null(params$orientation)) {
          blocks <- parse_table_blocks(params$env_blocks, names(data$env))
          if (length(blocks$blocks) > 4L) stop("热图最多支持 4 个环境分块。", call. = FALSE)
          params$orientation <- c("top_right", "bottom_right", "top_left", "bottom_left")[seq_along(blocks$blocks)]
        }
        result <- checked(with_task_feedback(session, "模块关联热图", session$ns("run_module_environment"),
          safe_module_environment_heatmap(data$graph, data$env, data$feature, params = params)))
        save_associations(data, result, params, "module_environment_heatmap", "模块与环境热图", "module")
      }))
      shiny::observeEvent(input$run_environment_triple, attempt({
        data <- inputs(input$triple_graph_id %||% "")
        params <- list(feature_count = input$triple_feature_count %||% 3L,
                       cor.method = input$cor_method %||% "pearson",
                       env_p_adjust = input$triple_env_adjust %||% "none",
                       link_p_adjust = input$triple_link_adjust %||% "none", r = input$triple_radius %||% 4)
        result <- checked(with_task_feedback(session, "三联图", session$ns("run_environment_triple"),
          safe_environment_triple_heatmap(data$env, data$spec, data$graph, params = params)))
        nodes <- result$nodes
        nodes$hub <- nodes$node %in% names(result$experiment)
        publish("网络三联图", c("中心特征" = sum(nodes$hub), "节点" = nrow(nodes),
          "边" = nrow(result$edges)), list(stats = nodes), result$plot,
          insight = triple_association_insight(result, params), kind = "triple",
          base = "triple_environment_heatmap", ids = data$ids, params = params)
      }))
      shiny::observeEvent(input$run_mantel, attempt({
        data <- inputs()
        params <- mantel_params()
        scope <- input$mantel_scope %||% "columns"
        params$mantel_scope <- scope
        control <- NULL
        if (scope == "partial") {
          ctrl <- get_item(input$control_id, "协变量矩阵")
          if (ctrl$id %in% data$ids) stop("协变量矩阵需独立于待检验的两个矩阵。", call. = FALSE)
          control <- align_environment_samples(data$feature[1, , drop = FALSE], ctrl$data)$env
          data$ids <- c(data$ids, ctrl$id)
        }
        if (scope != "columns") {
          params$env_blocks <- input$env_blocks
          params$spec_blocks <- input$spec_blocks
        }
        stats <- checked(with_task_feedback(session, "Mantel 检验", session$ns("run_mantel"), {
          if (scope == "columns") safe_mantel_table(data$spec, data$env, params)
          else safe_mantel_blocks(data$spec, data$env, params, control)
        }))
        save_associations(data, list(stats = stats), params,
          if (scope == "columns") "mantel_pairwise" else paste0("mantel_", scope),
          if (scope == "partial") "偏 Mantel 检验" else "Mantel 检验", "mantel")
      }))
    }

    output$result_ready <- shiny::renderText(if (is.null(latest())) "" else "ready")
    shiny::outputOptions(output, "result_ready", suspendWhenHidden = FALSE)
    output$status <- shiny::renderText(status())
    output$insight <- shiny::renderUI({
      result <- shiny::req(latest())
      if (!identical(result$inputs, insight_inputs()) || !identical(result$versions, source_versions(result$ids))) {
        return(analysis_insight("数据或设置已变更", "图表仍保留上次结果，请重新运行以更新解读。",
                                context = result$insight$title))
      }
      do.call(analysis_insight, result$insight)
    })
    output$compare_metrics <- shiny::renderUI({
      metrics <- shiny::req(latest())$metrics
      bslib::layout_columns(col_widths = c(4, 4, 4),
        ggnv_value_box(names(metrics)[1], metrics[[1]], icon = "diagram-3"),
        ggnv_value_box(names(metrics)[2], metrics[[2]], icon = "share"),
        ggnv_value_box(names(metrics)[3], metrics[[3]], icon = "grid-3x3"))
    })
    bind_plot <- function(name, tab) {
      force(name)
      force(tab)
      output[[name]] <- shiny::renderPlot({
        result <- shiny::req(latest())
        shiny::req(identical(result$tab, tab))
        result$plot
      }, execOnResize = TRUE)
    }
    bind_plot("plot", "plot")
    if (!is_compare) bind_plot("plot_adaptive", "adaptive")
    bind_table <- function(name, key) {
      force(name)
      force(key)
      output[[name]] <- DT::renderDT({
        table <- shiny::req(latest())$tables[[key]]
        shiny::validate(shiny::need(!is.null(table) && nrow(table) > 0,
          if (is_compare) "当前连线方式和筛选条件下没有匹配项。" else "当前检验没有可用结果。"))
        if (key == "report") {
          table <- data.frame(
            "分析方式" = if (is_compare) table$link_level else table$method,
            "结果摘要" = table$summary_zh,
            check.names = FALSE
          )
        }
        dt <- DT::datatable(table, rownames = FALSE, selection = "none",
          options = list(scrollX = TRUE, pageLength = 10L, deferRender = TRUE,
            language = list(search = "搜索", lengthMenu = "每页 _MENU_ 行",
              info = "第 _START_ 至 _END_ 行，共 _TOTAL_ 行",
              infoEmpty = "没有结果", zeroRecords = "没有匹配的记录",
              infoFiltered = "（筛选前共 _MAX_ 行）", processing = "正在加载…",
              paginate = list(previous = "上一页", "next" = "下一页"))))
        decimals <- names(table)[vapply(table, is.double, logical(1))]
        if (length(decimals)) DT::formatSignif(dt, decimals, digits = 5) else dt
      }, server = TRUE)
    }
    bind_table("stats", "stats")
    bind_table("compare_links", "summary")
    bind_table("report_presets", "report")
    if (is_compare) {
      bind_table("compare_topology", "topology")
      bind_table("overlap", "overlap")
    }
  })
}
