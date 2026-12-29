# Select evidence from saved results. Keep all input objects, plot layers and
# original ordering intact for RDS export, replay and the chronological report.
report_sources <- function(run) {
  vapply(run$input_items, function(x) {
    if (identical(x$type, "matrix") && length(x$summary$rows) && length(x$summary$cols))
      sprintf("%s（%d × %d）", x$name, x$summary$rows, x$summary$cols)
    else x$name
  }, "")
}

report_settings <- function(run) {
  p <- run$params
  keep <- switch(run$kind,
    build = , rmt_build = names(p),
    plot = c("layout", "group_by", "node_size", "weight", "grid_size", "bandwidth", "seed"),
    rmt = c("nr_thresholds", "min.mat.dim", "unfold.method", "seed"),
    edit_graph = c("modules", "new_name", "column"),
    magnify = c("select_module", "full_layout", "sub_layout"),
    module_graph = "select_module", sample_graph = c("min_abundance", "combine", "selected_only"),
    topology = , sample_topology = c("r.threshold", "p.threshold", "proc"),
    compare = c("layout", "link_level", "seed"),
    grouped = c("layout", "seed", "proc", "r.threshold", "p.threshold"),
    standard = , adaptive = c("spec_collapse", "drop_nonsig"),
    module = c("module_index", "abundance_type"),
    triple = "feature_count", mantel = "seed",
    attack = c("adaptive", "critical_threshold"),
    centrality = , ivi = , zipi = , influence = , press = character(),
    names(p))
  if (run$kind %in% c("plot", "compare", "grouped", "module")) {
    keep <- c(keep, "layout", "layout_reference", report_layout_fields(p))
  }
  if (run$kind == "magnify") keep <- c(keep, "full_args", "sub_args")
  run$params <- p[intersect(keep, names(p))]
  run$extras <- list()
  report_parameters(run)
}

# Represent both weighting schemes in a single row for each sampled fraction.
report_retention <- function(x) {
  need <- c("Proportion.removed", "remain.mean", "remain.sd", "weighted")
  if (!is.data.frame(x) || !all(need %in% names(x)) || "Sample" %in% names(x)) return(NULL)
  index <- sort(unique(x$Proportion.removed))
  if (!length(index)) return(NULL)
  out <- data.frame(移除比例 = sprintf("%g%%", 100 * index))
  for (key in c("weighted", "unweighted")) {
    z <- x[which(x$weighted == key), , drop = FALSE]
    if (anyDuplicated(z$Proportion.removed) || !nrow(z)) return(NULL)
    pos <- match(index, z$Proportion.removed)
    label <- if (key == "weighted") "加权" else "不加权"
    out[[paste0(label, "均值")]] <- z$remain.mean[pos]
    out[[paste0(label, "标准差")]] <- z$remain.sd[pos]
  }
  out
}

report_sample_statistics <- function(tab) {
  if (!all(c("Sample", "Topology", "Target_network") %in% names(tab))) return(NULL)
  metrics <- c(Node = "节点数", Edge = "边数", Degree = "平均度", Density = "密度", Modularity = "模块度")
  out <- data.frame(样本 = unique(tab$Sample))
  for (key in intersect(names(metrics), tab$Topology)) {
    sub <- tab[which(tab$Topology == key), , drop = FALSE]
    if (anyDuplicated(sub$Sample)) return(NULL)
    out[[metrics[[key]]]] <- sub$Target_network[match(out$样本, sub$Sample)]
  }
  if (ncol(out) < 2L) return(NULL)
  # Put partial coverage first so that exceptions stay visible in a short table.
  if ("节点数" %in% names(out)) out <- out[order(out$节点数, na.last = FALSE), , drop = FALSE]
  out
}

report_evidence <- function(run, cap) {
  tabs <- run$tables
  if (!length(tabs)) return(tabs)
  tab <- tabs[[1L]]
  if (!is.data.frame(tab) || !nrow(tab)) return(tabs)
  kind <- run$kind
  has <- function(...) all(c(...) %in% names(tab))
  single <- function(title, value) stats::setNames(list(value), title)
  ranked <- function(col, fields, absolute = FALSE) {
    values <- tab[[col]]
    if (absolute) values <- abs(values)
    fields <- fields[fields %in% names(tab)]
    out <- tab[order(values, decreasing = TRUE, na.last = TRUE), unname(fields), drop = FALSE]
    names(out) <- names(fields)
    out
  }
  if (kind == "rmt" && has("threshold", "eff_dim", "nr_spacings", "auto_score")) {
    result <- if (length(run$output_items)) run$output_items[[1L]]$data
    chosen <- if (is.list(result)) result$chosen_threshold
    if (length(chosen) == 1L && is.finite(chosen)) {
      ix <- sort(utils::head(order(abs(tab$threshold - chosen)), min(5L, cap)))
      z <- tab[ix, c("threshold", "eff_dim", "nr_spacings", "auto_score")]
      z$threshold <- sprintf("%.6f", z$threshold)
      names(z) <- c("阈值", "有效维度", "间距数", "综合评分")
      return(single(sprintf("推荐阈值附近的评分（共 %d 个评分点）", nrow(tab)), z))
    }
  }
  if (kind == "module_graph" && has("Module", "Number")) {
    z <- tab[c("Module", "Number")]
    names(z) <- c("模块", "节点数")
    return(single("所选模块的节点数", z))
  }
  if (kind == "sample_graph" && has("Sample", "Node", "Edge", "Status")) {
    z <- tab[c("Sample", "Node", "Edge", "Status")]
    names(z) <- c("样本", "节点数", "边数", "状态")
    return(single("各样本保留的节点与边", z))
  }
  if (kind == "graph_info" && has("name", "Degree") && "节点属性" %in% names(tabs)) {
    out <- single("连接数较多的节点（按度降序）",
      ranked("Degree", c(节点 = "name", 模块 = "Modularity", 度 = "Degree", 强度 = "Strength")))
    edges <- tabs[["边信息"]]
    if (is.data.frame(edges) && is.numeric(edges$correlation) && all(c("from", "to") %in% names(edges))) {
      z <- edges[order(abs(edges$correlation), decreasing = TRUE), c("from", "to", "correlation")]
      p <- if (length(run$input_items)) run$input_items[[1L]]$params
      label <- if (identical(p$builder, "stringdb")) "STRING 分数" else if (
        isTRUE(p$builder %in% c("matrix", "matrix_rmt", "double_matrix", "multi_matrix")) &&
        isTRUE(p$method %in% c("cor", "Hmisc", "WGCNA")) && all(abs(z$correlation) <= 1, na.rm = TRUE))
        "相关系数" else "边值"
      names(z) <- c("节点一", "节点二", label)
      out[[paste0("节点间的连接（按", label, "绝对值降序）")]] <- z
    }
    return(out)
  }
  if (kind == "topology" && has("指标", "目标网络", "随机网络均值")) {
    which_metrics <- c("全局聚类系数", "模块度", "平均路径长度", "网络密度", "平均度", "网络直径",
                       "网络效率", "平均局部聚类系数", "最大核数", "平均核数")
    i <- stats::na.omit(match(which_metrics, tab$指标))
    if (length(i)) return(single("目标网络与随机对照的主要指标", tab[as.integer(i), 1:3]))
  }
  if (kind == "sample_topology") {
    z <- report_sample_statistics(tab)
    if (!is.null(z)) return(single("样本子图的主要指标（节点数较少的样本在前）", z))
  }
  if (kind == "centrality" && has("name", "Betweenness"))
    return(single("节点中心性（按介数降序）", ranked("Betweenness",
      c(节点 = "name", 介数 = "Betweenness", 接近中心性 = "Closeness", 特征向量 = "Eigenvector",
        PageRank = "PageRank", 核数 = "Coreness"))))
  if (kind == "ivi" && has("name", "IVI"))
    return(single("综合影响力排名", ranked("IVI",
      c(节点 = "name", IVI = "IVI", 模块 = "Modularity", 度 = "Degree", 强度 = "Strength"))))
  if (kind == "zipi" && has("节点", "模块", "角色", "Zi", "Pi") && is.numeric(tab$Zi) && is.numeric(tab$Pi))
    return(single("参与系数较高的节点（按 Pi、Zi 降序）",
      tab[order(-tab$Pi, -tab$Zi), , drop = FALSE]))
  if (kind == "attack" && "当前曲线指标" %in% names(tabs)) {
    x <- tabs[["当前曲线指标"]]
    if (all(c("strategy", "metric", "fraction", "value") %in% names(x))) {
      labels <- c(run$params$strategy, paste(run$params$strategy, run$extras$curve_id))
      x <- x[which(x$strategy %in% labels), , drop = FALSE]
      if (nrow(x) && length(unique(x$metric)) == 1L) {
        ix <- unique(round(seq(1, nrow(x), length.out = min(5L, cap))))
        if (is.numeric(x$value) && any(is.finite(diff(x$value)))) {
          peak <- which.max(abs(diff(x$value)))
          ix <- sort(utils::head(unique(c(peak, peak + 1L, ix)), length(ix)))
        }
        z <- data.frame(移除比例 = sprintf("%g%%", 100 * x$fraction[ix]), 指标值 = x$value[ix])
        if (is.numeric(x$value_sd) && any(is.finite(x$value_sd))) z$标准差 <- x$value_sd[ix]
        return(single(paste0(if (identical(unique(x$metric), "LCC_fraction")) "最大连通分量占比" else unique(x$metric), "随移除比例的变化（采样点节选）"), z))
      }
    }
  }
  if (kind == "influence" && has("name", "Influence") && is.numeric(tab$Influence))
    return(single("影响传播（按响应绝对值降序）", ranked("Influence",
      c(节点 = "name", 影响值 = "Influence", 模块 = "Modularity", 度 = "Degree", 强度 = "Strength"), TRUE)))
  if (kind == "press" && "持续扰动响应" %in% names(tabs)) {
    tab <- tabs[["持续扰动响应"]]
    if (has("name", "net_response") && is.numeric(tab$net_response))
      {
        if (all(c("stable", "eigen_real_max", "self_regulation") %in% names(tabs[[1L]]))) {
          tabs[[1L]] <- tabs[[1L]][c("stable", "eigen_real_max", "self_regulation")]
          names(tabs[[1L]]) <- c("模型稳定", "特征值最大实部", "自调节系数")
        }
        return(c(tabs[1L], single("持续扰动（按响应绝对值降序，含源节点）",
          ranked("net_response", c(节点 = "name", 净响应 = "net_response"), TRUE))))
      }
  }
  if (kind == "compare" && "模块重叠" %in% names(tabs)) {
    x <- tabs[["模块重叠"]]
    if (nrow(x) && all(c("网络一", "网络二", "模块一", "模块二", "共有节点", "BH 校正 P") %in% names(x))) {
      x <- x[order(x[["BH 校正 P"]]), ]
      return(single("模块重叠（按各网络对内的 BH 校正 P 升序）",
        x[c("网络一", "模块一", "网络二", "模块二", "共有节点", "BH 校正 P")]))
    }
    return(tabs[1L])
  }
  if (kind == "grouped") return(tabs[1L])
  if (kind %in% c("standard", "adaptive", "module", "triple", "mantel") && has("系数") && is.numeric(tab$系数)) {
    # For heatmaps with adjusted discoveries, display those pairs first.
    # With no discoveries, retain the strongest associations as exploratory evidence.
    if (kind != "mantel") {
      info <- report_environment(run)
      if (length(info) && grepl("校正 P$", info$label) && info$count > 0L) {
        p <- tab[[info$label]]
        ix <- which(is.finite(tab$系数) & is.finite(p) & p >= 0 & p <= 0.05)
        ix <- ix[order(p[ix], -abs(tab$系数[ix]))]
        return(single(paste0(info$label, " ≤ 0.05 的配对（按校正 P 升序）"), tab[ix, , drop = FALSE]))
      }
    }
    tab <- tab[order(abs(tab$系数), decreasing = TRUE, na.last = TRUE), , drop = FALSE]
    return(single(paste0(names(tabs)[1L], "（按系数绝对值降序）"), tab))
  }
  tabs
}
