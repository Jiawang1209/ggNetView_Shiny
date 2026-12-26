# History is deliberately separate from the workspace: loading a matrix,
# opening a page or restoring a snapshot is not an analysis.
run_recorded_gallery <- function(registry, recipe) {
  res <- run_gallery_recipe(registry, recipe)
  if (!isTRUE(res$ok)) return(res)
  tryCatch(gallery_capture_run(registry, recipe, res$value$items), error = function(e) {
    message("示例已完成，报告记录失败。", conditionMessage(e))
  })
  res
}

# Resolve the v0.3.0 defaults used by the recipes as well as their explicit
# settings. The report uses the completed results, never a second computation.
gallery_capture_run <- function(registry, recipe, items) {
  recipes <- gallery_recipe_manifest()
  title <- recipes$label[match(recipe, recipes$recipe)]
  ids <- vapply(items, `[[`, "", "id")
  refs <- unlist(lapply(items, function(x) strsplit(x$source, ",", fixed = TRUE)[[1L]]))
  refs <- setdiff(refs, ids)
  inputs <- shiny::isolate(registry$items[refs])
  data <- lapply(inputs, `[[`, "data")
  values <- lapply(items, `[[`, "data")
  plots <- Filter(function(x) inherits(x, "ggplot"), values)
  if (length(plots)) names(plots) <- title
  tables <- extras <- list()
  if (recipe == "network_plot_circle") {
    names(ids) <- "plot"
    settings <- list(layout = "circle", seed = 1115)
    method <- "用环形布局展示矩阵网络，按节点的模块标签与度数描述网络结构。"
    g <- data[[1L]]
    modules <- as.character(igraph::vertex_attr(g, "Modularity"))
    degree <- igraph::degree(g)
    tables[["节点及所属模块"]] <- data.frame(节点 = igraph::vertex_attr(g, "name"),
      模块 = modules, 连接数 = unname(degree))
    insight <- list(title = "环形布局中的连接",
      lead = sprintf("网络含 %d 个节点和 %d 条边，节点分属 %d 个模块。",
        igraph::vcount(g), igraph::ecount(g), length(unique(modules))),
      details = c("连接分布" = if (min(degree) == max(degree))
        sprintf("各节点均连接 %d 个邻居，连接数无法区分中心节点。", degree[1L]) else
        sprintf("各节点连接 %d 至 %d 个邻居。", min(degree), max(degree))),
      note = "环上的相邻位置由布局决定，不能表示相关性强弱。")
  } else if (recipe == "grouped_network_plot") {
    names(ids) <- c("plot", "groups")
    settings <- list(method = "cor", cor.method = "pearson", proc = "holm", r.threshold = 0.2,
                     p.threshold = 1, layout = "circle", layout_module = "adjacent", seed = 1115)
    method <- "按样本分组独立计算 Pearson 相关，保留 |r| ≥ 0.2 且 Holm 校正 P < 1 的连接。"
    by_group <- grouped_network_summary(list(plot = values[[1L]], group_info = values[[2L]]))
    tables[["分组构网结果"]] <- stats::setNames(by_group[c("Group", "sample_count", "nodes", "edges", "density")],
                                              c("组别", "样本数", "节点数", "边数", "密度"))
    insight <- list(title = "各组连接密度",
      lead = topology_extremes(by_group$density, by_group$Group, "密度", unit = "组"),
      details = c("网络规模" = sprintf("各组实际保留 %d 至 %d 个节点，%d 至 %d 条边。",
        min(by_group$nodes), max(by_group$nodes), min(by_group$edges), max(by_group$edges))),
      note = "密度按各组实际保留的节点计算。示例未检验组间差异。")
  } else if (recipe == "graph_info_topology") {
    names(ids) <- c("info", "topology")
    settings <- list(bootstrap = formals(ggNetView::get_network_topology)$bootstrap, seed = 1115)
    method <- sprintf("提取节点和边属性，计算网络拓扑指标，并与 %d 个同规模随机网络比较。", settings$bootstrap)
    tb <- values[[2L]]$topology
    insight <- topology_structure_reading(inputs[[1L]], tb, settings, FALSE)
    tables[["整体拓扑"]] <- if (exists("topology_reading_table", mode = "function")) {
      topology_reading_table(tb, settings$bootstrap, FALSE)
    } else stats::setNames(tb, c("指标", "目标网络", "随机网络均值"))
  } else if (recipe == "multi_network_compare") {
    names(ids) <- c("plot", "links", "report")
    settings <- list(layout = "fr", layout_module = "adjacent", link_level = "Module",
                     sig_by = "pvalue", k_nn = 2, seed = 1115)
    method <- "按节点名称比较矩阵网络与边表网络，按原始 P < 0.05 筛选重叠模块并绘制模块连线。"
    nodes <- lapply(data, igraph::vertex_attr, name = "name")
    sizes <- lengths(nodes)
    edges <- vapply(data, igraph::ecount, numeric(1))
    tables[["网络规模与密度"]] <- data.frame(网络 = c("矩阵网络", "边表网络"),
      节点数 = unname(sizes), 边数 = unname(edges), 密度 = unname(edges / choose(sizes, 2)))
    insight <- list(title = "共同节点与模块重叠",
      lead = sprintf("两个网络共有 %d 个同名节点，图中有 %d 条跨网络模块连线。",
                     length(intersect(nodes[[1L]], nodes[[2L]])), nrow(values[[2L]])),
      details = c("网络内连接" = sprintf("矩阵网络有 %d 条边，边表网络有 %d 条边。", edges[1L], edges[2L])),
      note = "共享节点不代表所在模块一定通过重叠检验。")
  } else if (recipe %in% c("multi_omics_network", "multi_omics_double_matrix")) {
    names(ids) <- c("graph", "plot")
    settings <- list(method = "cor", cor.method = "pearson", proc = "holm", edge_scope = "cross",
                     module.method = "Fast_greedy", r.threshold = NULL, p.threshold = NULL,
                     layout = "circle", seed = 1115)
    method <- sprintf("调用 %s，计算两张矩阵间的 Pearson 相关，用快速贪心法识别模块。",
      if (recipe == "multi_omics_network") "build_graph_from_multi_mat()" else "build_graph_from_double_mat()")
    edges <- igraph::as_data_frame(values[[1L]], what = "edges")
    edges <- edges[order(-abs(edges$correlation)), , drop = FALSE]
    tables[["跨矩阵连接"]] <- stats::setNames(edges[c("from", "to", "correlation", "p_adjusted")],
                                            c("特征一", "特征二", "相关系数", "Holm 校正 P"))
    insight <- list(title = "跨组学关联",
      lead = sprintf("%d 个跨矩阵配对中，%d 对为正相关，%d 对为负相关。",
        nrow(edges), sum(edges$correlation > 0), sum(edges$correlation < 0)),
      details = c("校正结果" = sprintf("其中 %d 对的 Holm 校正 P ≤ 0.05。",
                                      sum(edges$p_adjusted <= 0.05, na.rm = TRUE))),
      note = "示例未按系数或 P 值筛边，图中的连接包括未达到检验阈值的配对。")
  } else {
    association <- gallery_association_record(recipe, data, values)
    names(ids) <- association$keys
    settings <- association$settings
    extras <- association$extras
    method <- association$method
    insight <- association$insight
    tables <- association$tables
  }
  analysis_record(registry, "gallery", paste("示例 ·", title), refs, ids,
    c(list(recipe = recipe), settings), method, list(insight), tables, plots, extras)
}

# These examples generate environmental columns internally. Preserve the
# actual fixture, never substitute a workspace object with a similar name.
gallery_association_record <- function(recipe, data, values) {
  multi <- recipe == "multi_omics_environment_blocks"
  fixture <- if (multi) gallery_multi_omics_environment_fixture(data[[1L]], data[[2L]]) else
    gallery_environment_fixture(data[[1L]])
  keys <- c("plot", "stats")
  settings <- list(relation_method = "correlation", cor.method = "pearson")
  method <- "按示例样本顺序计算特征与环境变量间的 Pearson 相关。"
  extras <- list(env = fixture$env)
  if (recipe == "mantel_pairwise") {
    keys <- "stats"
    settings <- list(spec_columns = 1:2, env_columns = 1:2, method = "pearson",
                     alternative = "two.sided", permutations = 9L, seed = 1115L)
    method <- "两表各取前两列，逐列计算样本间欧氏距离，用 Pearson 系数进行双侧 Mantel 检验，置换次数设为 9。"
    stats <- values[[1L]]
  } else if (recipe == "triple_environment_heatmap") {
    keys <- c("plot", "nodes")
    settings <- list(feature_count = 3L, r = 6, cor.method = "pearson",
                     env_p_adjust = "none", link_p_adjust = "none")
    method <- "按节点顺序匹配最多 3 个同名特征，计算与环境变量的 Pearson 相关，连线使用原始 P 值。"
    links <- comparison_layer(values[[1L]], c("Sample", "Experiment", "Value", "Pvalue"))
    stats <- data.frame(ID = links$Experiment, Type = links$Sample, Correlation = links$Value,
                        Pvalue = links$Pvalue)
  } else {
    stats <- values[[2L]]
    if (multi) {
      keys <- c("plot", "stats", "report")
      settings <- c(settings, list(env_spec_pairs = fixture$env_spec_pairs,
        orientation = c("top_right", "bottom_right"), group_layout = "row", r = 2))
      extras$env_select <- fixture$env_select
      extras$spec_select <- fixture$spec_select
      method <- "按 Soil 与 Microbiome、Water 与 Transcriptome 两个指定分块对计算 Pearson 相关。"
    } else if (recipe == "environment_heatmap") {
      extras$env_select <- list(Environment = seq_len(ncol(fixture$env)))
      extras$spec_select <- list(Species = seq_len(ncol(fixture$spec)))
    } else {
      arc <- recipe == "environment_arc_collapsed_core"
      extras$env$conductivity <- c(100, 105, 112, 119, 126)
      settings <- c(settings, list(env_blocks = "Climate: temperature,pH\nWater: moisture,conductivity",
        spec_blocks = "Early: OTU1,OTU2,OTU3\nLate: OTU4,OTU5,OTU6", env_spec_pairs = "Climate,Early\nWater,Late",
        spec_collapse = TRUE, orientation = c("top_right", "bottom_right"),
        group_layout = if (arc) "arc" else "row", anchor_dist = 4, distance = if (arc) -1 else 2,
        r = 0.1, CorePointSize = 10, HeatmapPointSize = 4))
      if (arc) settings <- c(settings, list(group_angle = 45, group_arc_angle = 120))
      method <- sprintf("计算 Climate 与 Early、Water 与 Late 两个分块对的 Pearson 相关，按%s布局合并显示各特征块。",
                        if (arc) "弧形" else "横向")
    }
  }

  table <- data.frame(特征 = stats$ID, 环境变量 = stats$Type, 系数 = stats$Correlation,
                      "原始 P" = stats$Pvalue, check.names = FALSE)
  if (multi) table[["BH 校正 P"]] <- stats$Pvalue_BH
  mantel <- recipe == "mantel_pairwise"
  valid <- is.finite(stats$Correlation)
  strongest <- if (any(valid)) {
    magnitude <- abs(stats$Correlation)
    best <- max(magnitude[valid])
    ties <- which(valid & abs(magnitude - best) <= 8 * .Machine$double.eps * best)
    i <- ties[1L]
    sprintf("%s%s 与 %s%s的相关系数为 %s，原始 P 为 %s。",
      if (length(ties) > 1L) sprintf("%d 对的系数绝对值并列最大，其中 ", length(ties)) else "",
      stats$ID[i], stats$Type[i], if (mantel) " 样本间距离" else " ",
      insight_num(stats$Correlation[i]), insight_num(stats$Pvalue[i], 4L))
  }
  passed <- sum(stats$Pvalue <= 0.05, na.rm = TRUE)
  adjusted <- if (multi) {
    keep <- which(stats$Pvalue_BH <= 0.05)
    blocks <- unique(paste(stats$spec_block[keep], stats$env_block[keep], sep = " 与 "))
    sprintf("全部检验统一做 BH 校正后，%d 对达到 0.05 阈值%s。", length(keep),
            if (length(blocks) == 1L) paste0("，集中在 ", blocks, " 分块") else "")
  }
  insight <- list(title = if (mantel) "样本间距离关联" else "特征与环境关联",
    lead = if (!passed && all(is.finite(stats$Pvalue))) sprintf("%d 个配对的原始 P 均大于 0.05。", nrow(stats)) else
      sprintf("%d 个配对中，%d 对的原始 P ≤ 0.05。", nrow(stats), passed),
    details = c("最强配对" = strongest, "多重检验" = adjusted),
    note = if (mantel) "9 次置换可得到的最小 P 值为 0.1，适合演示流程。" else
      if (isTRUE(settings$spec_collapse)) "图上按块聚合，统计表仍保留各特征与环境变量的配对。" else
        "环境变量由示例生成，仅用于演示计算方法。")
  # The Word preview may only show a few rows. Put the described pairs first
  # without reordering any of the original data frames saved to the registry.
  table <- table[order(-abs(stats$Correlation)), , drop = FALSE]
  list(keys = keys, settings = settings, extras = extras, method = method, insight = insight,
       tables = list("跨矩阵检验（按系数绝对值降序）" = table))
}

# Each example expands to the same adapter calls as run_gallery_recipe().
# The generated script uses the saved settings directly and needs no UI registry.
gallery_replay_lines <- function(run) {
  recipe <- run$params$recipe
  lines <- "settings <- params[names(params) != 'recipe']"
  if (recipe == "network_plot_circle") return(c(lines,
    "figure <- checked(safe_plot_ggnetview(inputs[[1L]], settings))",
    "outputs <- list(plot = figure)"))
  if (recipe == "grouped_network_plot") return(c(lines,
    "result <- checked(safe_multi_group_network(inputs[[1L]], inputs[[2L]], settings))",
    "outputs <- list(plot = result$plot, groups = result$group_info)"))
  if (recipe == "graph_info_topology") return(c(lines,
    "info <- checked(safe_graph_info(inputs[[1L]]))",
    "topology <- checked(safe_topology(inputs[[1L]], settings))",
    "outputs <- list(info = info, topology = topology)"))
  if (recipe == "multi_network_compare") return(c(lines,
    "networks <- list(Matrix = inputs[[1L]], EdgeModule = inputs[[2L]])",
    "result <- checked(safe_multi_network_compare(networks, settings))",
    "outputs <- list(plot = result$plot, links = result$link_info, report = result$link_report)"))
  if (recipe %in% c("multi_omics_network", "multi_omics_double_matrix")) return(c(lines,
    "graph_params <- settings[names(settings) != 'layout']",
    if (recipe == "multi_omics_network")
      "graph_obj <- checked(safe_graph_builder('multi_matrix', list(matrices = unname(inputs)), graph_params))" else
      "graph_obj <- checked(safe_graph_builder('double_matrix', list(matrix_a = inputs[[1L]], matrix_b = inputs[[2L]]), graph_params))",
    "figure <- checked(safe_plot_ggnetview(graph_obj, settings[c('layout', 'seed')]))",
    "outputs <- list(graph = graph_obj, plot = figure)"))

  lines <- c(lines, "# 环境列由示例生成，原始数值已保存在 extras$env。",
             "spec <- as.data.frame(t(as.matrix(inputs[[1L]])), check.names = FALSE)",
             "env <- extras$env[rownames(spec), , drop = FALSE]")
  if (recipe == "mantel_pairwise") return(c(lines,
    "tests <- checked(safe_mantel_pairwise(spec[, settings$spec_columns, drop = FALSE],",
    "  env[, settings$env_columns, drop = FALSE], settings[c('method', 'alternative', 'permutations', 'seed')]))",
    "outputs <- list(stats = tests)"))
  if (recipe == "triple_environment_heatmap") return(c(lines,
    "result <- checked(safe_environment_triple_heatmap(env, spec, inputs[[2L]], settings))",
    "outputs <- list(plot = result$plot, nodes = result$nodes)"))
  if (recipe == "multi_omics_environment_blocks") lines <- c(lines,
    "spec <- cbind(spec, as.data.frame(t(as.matrix(inputs[[2L]])), check.names = FALSE))")
  lines <- c(lines,
    "result <- checked(safe_environment_heatmap(env, spec, env_select = extras$env_select,",
    "  spec_select = extras$spec_select, params = settings))")
  if (recipe == "multi_omics_environment_blocks") return(c(lines,
    "links <- interpret_environment_links(result$stats)",
    "report <- environment_report_presets(links$summary, workflow = 'multi_omics_environment')",
    "outputs <- list(plot = result$plot, stats = links$details, report = report)"))
  c(lines, "outputs <- list(plot = result$plot, stats = result$stats)")
}
