# The app and exported analysis.R share the same calls. The method name is
# selected from a fixed list, and never interpreted as executable code.
network_test_names <- c(
  overlap = "节点与边重叠", rewiring = "连边重排", preservation = "模块保留",
  roles = "节点角色转换", sensitivity = "阈值敏感性", stability = "重采样稳定性",
  differential = "相关性差异", topology_diff = "拓扑差异",
  group = "逐组移除", robustness = "逐节点稳健性")
network_test_choices <- function(ids) stats::setNames(ids, unname(network_test_names[ids]))

network_test_settings <- function(key, input) {
  optional <- function(x) if (length(x) == 1L && nzchar(trimws(x))) trimws(x)
  display <- opts <- list()
  if (key %in% c("overlap", "rewiring", "preservation", "roles")) {
    if (isTRUE(input$first_reference)) opts$reference <- 1L
    if (length(input$reference_graph) && nzchar(input$reference_graph))
      opts$reference <- as.integer(input$reference_graph)
    if (key %in% c("preservation","roles")) {
      opts$module_col <- input$test_module %||% "Modularity"
      if (is.null(opts$reference)) opts$comparisons <- input$pair_rule %||% "all"
    }
    if (key == "preservation") {
      opts$min_overlap <- input$min_overlap
      opts$min_shared <- input$min_shared
      opts$hub_col <- optional(input$hub_col)
      opts$include_others <- isTRUE(input$include_others)
      opts$alpha <- if (isTRUE(input$filter_overlap)) input$overlap_alpha
    }
    if (key == "roles") {
      opts$role_col <- optional(input$role_col)
      opts$zi_threshold <- input$test_zi
      opts$pi_threshold <- input$test_pi
      display$type <- input$role_plot
    }
  } else if (key %in% c("group","robustness")) {
    opts$keep_isolates <- isTRUE(input$keep_isolates)
    if (key == "group") {
      opts$strategy <- "group"
      opts$group_by <- input$module_col
      if (length(input$target_modules)) opts$target <- input$target_modules
      else if (!is.null(input$exclude_groups)) {
        omitted <- trimws(strsplit(input$exclude_groups, "[,，]")[[1]])
        opts$exclude <- omitted[nzchar(omitted)]
      }
      opts$plot <- FALSE
      opts$seed <- input$group_seed
      opts$null_model <- input$null_model %||% "none"
      if (opts$null_model != "none") opts$bootstrap <- input$null_draws
      if (opts$null_model == "abundance") {
        opts$abundance_col <- input$abundance_col
        opts$match_bins <- input$match_bins
      }
      opts$return_graph <- isTRUE(input$return_survivors)
      if (opts$return_graph) {
        opts$update_centrality <- isTRUE(input$update_centrality)
        opts$recompute_modules <- isTRUE(input$recompute_modules)
      }
      display <- list(metric = input$loss_metric, value = input$loss_value)
    } else {
      if (!length(input$target_nodes) && !isTRUE(input$all_nodes)) stop("请指定节点或勾选逐一评估所有节点。")
      if (!isTRUE(input$all_nodes)) opts$target <- input$target_nodes
    }
  } else {
    opts <- list(cor.method = input$test_cor, proc = input$test_proc,
                 p.threshold = input$test_p, seed = input$test_seed, transfrom.method = input$test_transform)
    if (key != "differential") {
      opts$method <- input$test_method
      opts$module.method <- input$test_partition
      opts$r.threshold <- input$test_r
    }
    if (identical(opts$method, "Hmisc") && identical(opts$cor.method, "kendall"))
      stop("Hmisc 支持 Pearson 和 Spearman 相关系数。")
    if (key == "sensitivity") {
      values <- suppressWarnings(as.numeric(strsplit(trimws(input$cutoffs), "[,，[:space:]]+")[[1]]))
      if (length(unique(values)) < 2L || any(!is.finite(values) | values < 0 | values > 1))
        stop("请输入至少两个不同的相关阈值，范围 0 至 1。")
      opts$r.threshold <- sort(unique(values))
    }
    if (key == "stability") {
      opts$bootstrap <- input$stability_draws
      opts$replace <- isTRUE(input$replacement)
      opts$fraction <- input$sample_fraction
      opts$topology <- isTRUE(input$stability_topology)
      if (opts$topology) opts$topology.bootstrap <- input$inner_draws
      if (opts$topology) opts$conf.level <- input$confidence
    }
    if (key %in% c("sensitivity","stability")) {
      display$metric <- if (isTRUE(opts$topology)) "topology" else "edges"
      if (isTRUE(opts$topology) && length(input$topology_fields))
        display$topology <- input$topology_fields
    } else {
      opts$permutations <- input$permutations_test
      opts$paired <- isTRUE(input$paired)
      opts$block <- optional(input$block)
      if (opts$paired && is.null(opts$block)) stop("配对检验需要指定个体编号列。")
      if (length(input$test_groups)) opts$groups <- input$test_groups
      if (length(opts$groups) == 1L) stop("至少选择两组，或留空使用全部分组。")
      if (length(opts$groups) != 2L) {
        opts$comparisons <- input$contrasts %||% "all"
        if (identical(opts$comparisons, "planned")) {
          lines <- strsplit(trimws(input$planned), "[\r\n]+")[[1]]
          pairs <- lapply(strsplit(lines, "[,，]"), trimws)
          if (!length(pairs) || any(lengths(pairs) != 2L)) stop("每行需要两个逗号分隔的组名。")
          opts$comparisons <- pairs
        }
      }
      if (key == "differential") {
        opts$bootstrap <- input$diff_draws
        if (isTRUE(opts$bootstrap == 1)) stop("Bootstrap 次数请设为 0 或至少 2 次。")
        if (isTRUE(opts$bootstrap > 0)) opts$conf.level <- input$confidence
        display$type <- input$diff_plot
        if (isTRUE(is.finite(input$diff_top))) display$top_n <- as.integer(input$diff_top)
        if (identical(display$type, "interval") && opts$bootstrap < 1) stop("区间图需要设置正数的 Bootstrap 次数。")
        if (identical(display$type, "network")) {
          display$layout <- input$diff_layout
          display$significant_only <- isTRUE(input$diff_significant)
        }
      } else {
        opts$topology.bootstrap <- input$inner_draws
        opts$topology.proc <- input$topology_proc
        opts$topology.p.threshold <- input$topology_p
        if (length(input$topology_fields)) display$topology <- input$topology_fields
      }
    }
  }
  list(key = key, options = opts, display = display)
}

run_network_test <- function(inputs, params) {
  key <- params$key
  fn <- switch(key, overlap = ggNetView::get_network_overlap,
    rewiring = ggNetView::get_network_rewiring, preservation = ggNetView::get_module_preservation,
    roles = ggNetView::get_node_role_transition, sensitivity = ggNetView::get_network_sensitivity,
    stability = ggNetView::get_network_stability, differential = ggNetView::get_differential_network,
    topology_diff = ggNetView::get_differential_topology, group = ggNetView::get_network_perturbation,
    robustness = ggNetView::get_node_robustness, stop("未知分析类型。"))
  opts <- params$options
  args <- if (key %in% c("overlap", "rewiring", "preservation", "roles") ||
              (key == "group" && length(inputs) > 1L)) {
    if (length(inputs) < 2L) stop("请至少选择两个网络。")
    if (is.null(names(inputs)) || anyDuplicated(names(inputs))) stop("网络需要有不同的名称。")
    if (is.numeric(opts$reference)) {
      if (!opts$reference %in% seq_along(inputs)) stop("请重新选择参照网络。")
      opts$reference <- names(inputs)[opts$reference]
    }
    list(graph_obj_list = lapply(inputs, coerce_tbl_graph))
  } else if (key %in% c("group", "robustness")) {
    list(graph_obj = coerce_tbl_graph(inputs[[1]]))
  } else {
    args <- list(mat = as.matrix(inputs[[1]]))
    if (key %in% c("differential", "topology_diff")) {
      if (length(inputs) < 2L) stop("差异检验需要包含 Sample 和 Group 列的分组表。")
      args$group_info <- as.data.frame(inputs[[2]])
      if (!all(c("Sample", "Group") %in% names(args$group_info))) stop("分组表缺少 Sample 或 Group 列。")
      if (is.null(opts$groups)) opts$groups <- unique(as.character(args$group_info$Group))
      if (length(opts$groups) == 2L) opts$comparisons <- NULL
    }
    args
  }
  fit <- do.call(fn, c(args, opts), envir = baseenv())
  # A statistical result stays available even when no contrast can be drawn.
  rendered <- network_test_figure(fit, params)
  figure <- rendered$plot
  note <- rendered$note
  tables <- Filter(is.data.frame, fit)
  for (field in c("edge_info","topology")) {
    rows <- lapply(fit$pairwise, function(z) {
      tbl <- z[[field]]
      if (is.data.frame(tbl) && nrow(tbl)) data.frame(contrast = paste(z$groups, collapse = " → "), tbl)
    })
    if (length(Filter(Negate(is.null), rows))) tables[[paste0("pairwise_", field)]] <- do.call(rbind, rows)
  }
  primary <- intersect(c("summary","overall","topology","counts","similarity","edge_info","node_info"), names(tables))
  tables <- tables[union(primary, names(tables))]
  if (!length(tables)) stop("本次分析未返回可用的表格。")
  outputs <- tables
  if (!is.null(figure)) outputs$figure <- figure
  if (inherits(fit[["graph"]], "igraph")) outputs$graph <- fit[["graph"]]
  if (inherits(fit$core_graph, "igraph")) outputs$core_graph <- fit$core_graph
  list(fit = fit, tables = tables, plot = figure, note = note, outputs = outputs)
}

# The three graph comparisons return tables. Draw their values directly,
# without pooling comparisons or treating a missing coefficient as zero.
network_comparison_plot <- function(fit, key) {
  tab <- if (key == "overlap") fit$similarity else fit$summary
  if (!nrow(tab)) return(NULL)
  series <- switch(key,
    overlap = c(Nodes = "node_jaccard", Edges = "edge_jaccard"),
    rewiring = c(Retained = "retained", Gained = "gained", Lost = "lost"),
    preservation = c(Preserved = "preserved", Split = "split", Merged = "merged",
      Reorganized = "reorganized", Disappeared = "disappeared", Emerged = "emerged", Unmatched = "unmatched"))
  labels <- make.unique(paste(tab$group_a, tab$group_b, sep = "  /  "))
  d <- data.frame(pair = factor(rep(labels, length(series)), levels = rev(labels)),
    series = factor(rep(names(series), each = nrow(tab)), levels = names(series)),
    value = unlist(tab[unname(series)], use.names = FALSE))
  d <- d[is.finite(d$value), , drop = FALSE]
  if (!nrow(d)) return(NULL)
  # Draw a pair of bars for Jaccard scores. Edges and module events are
  # disjoint categories, so stacked counts have a meaningful total.
  paired <- key == "overlap"
  pos <- if (paired) ggplot2::position_dodge(.68) else ggplot2::position_stack(vjust = .5)
  d$label <- if (paired) sprintf("%.1f%%", 100 * d$value) else ifelse(d$value == 0, "", d$value)
  cols <- c("#187C76", "#8F528D", "#DF784E", "#4076A8", "#847B58", "#82505E", "#70818D")
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$pair, y = .data$value, fill = .data$series)) +
    ggplot2::geom_col(position = pos, width = .62) +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_manual(values = stats::setNames(cols[seq_along(series)], names(series))) +
    ggplot2::labs(x = NULL, fill = NULL, y = switch(key,
      overlap = "Jaccard similarity", rewiring = "Edges", preservation = "Module events")) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(legend.position = "top", panel.grid.major.y = ggplot2::element_blank(),
                   panel.grid.minor = ggplot2::element_blank())
  if (paired) {
    p <- p + ggplot2::scale_y_continuous(limits = c(0, 1.13), breaks = seq(0, 1, .25),
                 labels = scales::label_percent(), expand = c(0, 0)) +
      ggplot2::geom_text(ggplot2::aes(label = .data$label), position = pos, hjust = -.12,
                         size = 3.5, colour = "#443249")
  } else {
    p <- p + ggplot2::geom_text(ggplot2::aes(label = .data$label), position = pos,
                                  colour = "white", size = 3.5)
  }
  p
}

# Used by the saved script and by the interactive figure controls. Switching
# a view never needs to repeat the sampling, inference or permutation test.
network_test_figure <- function(fit, params) {
  key <- params$key
  plot_fn <- switch(key,
    roles = ggNetView::ggnetview_role_transition,
    stability = , sensitivity = ggNetView::ggnetview_stability,
    differential = , topology_diff = ggNetView::ggnetview_differential,
    group = ggNetView::ggnetview_perturbation_heatmap)
  note <- NULL
  plot <- tryCatch({
    if (key %in% c("overlap", "rewiring", "preservation")) {
      network_comparison_plot(fit, key)
    } else if (!is.null(plot_fn)) {
      data <- fit
      if (!is.null(fit$overall)) {
        data <- if (length(fit$pairwise)) fit$pairwise[[params$pair %||% 1L]]
        note <- if (is.null(data)) "本次仅检验总体差异。" else
          paste0("图示 ", paste(data$groups, collapse = " → "), "。全部比较见明细。")
      }
      if (!is.null(data)) do.call(plot_fn, c(list(x = data), params$display), envir = baseenv())
    }
  }, error = function(e) {
    note <<- paste("已保留统计表。绘图提示", conditionMessage(e))
    NULL
  })
  list(plot = plot, note = note)
}

network_test_summary <- function(fit, key) {
  if (key == "stability") {
    e <- fit$edge_info
    keep <- e$selected & is.finite(e$selection_frequency)
    return(sprintf("重采样 %d 次，每次抽取 %d 个样本。全样本网络的 %d 条可评估连边中，%d 条在至少 90%% 的有效重采样中再次出现。",
      nrow(fit$summary), fit$settings$sample_size, sum(keep), sum(e$selection_frequency[keep] >= .9)))
  }
  if (key == "sensitivity") {
    d <- fit$summary
    return(sprintf("比较 %d 个阈值。|r| 下限从 %g 提高到 %g 时，连边数从 %d 变为 %d，节点数从 %d 变为 %d。",
      nrow(d), d$r.threshold[1], tail(d$r.threshold, 1), d$edges[1], tail(d$edges, 1), d$nodes[1], tail(d$nodes, 1)))
  }
  if (key == "overlap") return(sprintf("全部网络共有 %d 个节点、%d 条边。图中每组分别比较节点和边的交并比。",
    sum(fit$node_info$core), sum(fit$edge_info$core)))
  if (key == "rewiring") return("从每对网络的前者到后者，分别统计保留、新增和丢失的边。保留边的正负号翻转单独统计。")
  if (key == "preservation") return("按共享成员匹配模块。各网络的模块编号相互独立，明细提供重叠系数与枢纽节点保留情况。")
  if (key == "roles") return("以节点名匹配角色。两个网络均出现的节点可比较角色迁移，新增与缺失节点在明细中单列。")
  if (key %in% c("differential", "topology_diff") && is.null(fit$overall)) {
    d <- if (key == "differential") fit$edge_info else fit$topology
    return(sprintf("%s 减 %s。%d 项有有效 P 值，其中 %d 项达到设定的显著性阈值。",
      fit$groups[2], fit$groups[1], sum(is.finite(d$p_adjusted)), sum(d$significant, na.rm = TRUE)))
  }
  NULL
}
