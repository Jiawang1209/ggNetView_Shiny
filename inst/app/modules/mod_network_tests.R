# Embedded tasks reuse the data selectors in comparison and perturbation.
comparison_tests_ui <- function(ns, stability = FALSE) {
  when <- function(expr, ...) conditionalPanel(expr, ..., ns = ns)
  pick <- function(id, label, choices) selectInput(ns(id), label, choices)
  num <- function(id, label, v, min = 0, max = NA, step = 1)
    numericInput(ns(id), label, v, min = min, max = max, step = step)
  prob <- function(id, label, v) num(id, label, v, 0, 1, .01)
  run <- div(class = "test-run", actionButton(ns("run_test"), "运行分析并保存", class = "btn-primary w-100"))
  adjust <- c("BH", "holm", "BY", "bonferroni", "none")
  tagList(
    if (!stability) when("input.task === 'compare'",
      selectInput(ns("reference_graph"), "参照网络", c("两两比较" = "")),
      when("/^(preservation|roles)$/.test(input.graph_method)",
        textInput(ns("test_module"), "模块字段", "Modularity"),
        when("!input.reference_graph",
             pick("pair_rule", "比较方式", c("全部组合" = "all", "仅相邻网络" = "adjacent")))),
      when("input.graph_method === 'preservation'",
        workbench_pair(prob("min_overlap", "最小保留比例", .5), num("min_shared", "最少共享节点", 1, 1)),
        textInput(ns("hub_col"), "枢纽节点字段（可选）", placeholder = "逻辑值，留空按模块内度数识别"),
        checkboxInput(ns("include_others"), "包括 Others"),
        checkboxInput(ns("filter_overlap"), "按显著性筛选模块匹配"),
        when("input.filter_overlap", prob("overlap_alpha", "显著性阈值", .05))),
      when("input.graph_method === 'roles'",
        textInput(ns("role_col"), "已有角色字段", placeholder = "留空重新计算 Zi-Pi"),
        when("!input.role_col", workbench_pair(num("test_zi", "Zi 阈值", 2.5, 0, NA, .1),
                                               prob("test_pi", "Pi 阈值", .62))),
        pick("role_plot", "转换图", c("热图" = "heatmap", "流向图" = "flow"))),
      tags$small("按节点名匹配。网络之间的边变化不能替代基于样本的相关性差异检验。")),
    when(if (stability) "true" else "input.task === 'grouped'",
      if (stability) tagList(
      when("input.matrix_method === 'sensitivity'",
        textInput(ns("cutoffs"), "相关阈值序列", "0.3, 0.4, 0.5, 0.6, 0.7, 0.8")),
      when("input.matrix_method === 'stability'",
        workbench_pair(num("stability_draws", "重采样次数", 100, 1), prob("sample_fraction", "样本比例", .8)),
        checkboxInput(ns("replacement"), "有放回抽样"),
        checkboxInput(ns("stability_topology"), "估计 24 项拓扑指标的波动")),
      when("input.matrix_method === 'stability' && input.stability_topology",
        tags$small("每次重采样会重复计算拓扑。内层模拟设为 0 时，依赖移除模拟的指标留空。"))
      ) else tagList(
      when("['differential','topology_diff'].includes(input.matrix_method)",
        selectizeInput(ns("test_groups"), "按比较顺序选择组（留空用全部）", choices = NULL, multiple = TRUE),
        tags$small("分组表应含 Sample 和 Group。差值为后一组减前一组。"),
        when("!input.test_groups || input.test_groups.length !== 2",
          pick("contrasts", "三组及以上", c("总体与所有两两比较" = "all", "仅总体" = "overall", "总体与指定比较" = "planned")),
          when("input.contrasts === 'planned'", textAreaInput(ns("planned"), "每行两个组名，用逗号分隔", rows = 2))),
        textInput(ns("block"), "置换区组字段", placeholder = "留空进行不受限置换"),
        checkboxInput(ns("paired"), "完整配对设计（每个区组每组一个样本）"),
        num("permutations_test", "置换次数", 999, 1)),
      when("input.matrix_method === 'differential'",
        pick("diff_plot", "差异图", c("相关散点" = "scatter", "差异区间" = "interval", "变化网络" = "network")),
        when("input.diff_plot === 'network'",
          pick("diff_layout", "变化网络布局", c("circle", position_layouts, "forceatlas2", "pack", "fr")),
          checkboxInput(ns("diff_significant"), "仅绘制显著差异边", TRUE)),
        num("diff_top", "图示变化最大的前 N 对（可留空）", NA_real_, 1),
        num("diff_draws", "Bootstrap 次数（区间图需至少 2 次）", 0)),
      when("input.matrix_method === 'topology_diff'",
        workbench_pair(pick("topology_proc", "拓扑 P 值校正", adjust), prob("topology_p", "拓扑 P 阈值", .05)))),
      if (stability) run,
      when("input.matrix_method === 'topology_diff' || (input.matrix_method === 'stability' && input.stability_topology)",
        num("inner_draws", "各次构网内的移除模拟次数", 100),
        selectizeInput(ns("topology_fields"), "图示拓扑指标（留空用默认六项）",
          choices = setNames(names(topology_metric_guide()), vapply(topology_metric_guide(), `[[`, "", 1L)),
          multiple = TRUE, options = list(maxItems = 8L))),
      when("input.matrix_method !== 'differential'",
        workbench_pair(pick("test_method", "推断方法", c("cor", "WGCNA", "Hmisc")),
                       pick("test_partition", "模块划分", c("Fast_greedy", "Walktrap", "Edge_betweenness", "Spinglass"))),
        when("input.matrix_method !== 'sensitivity'", prob("test_r", "连边 |r| 阈值", .7))),
      workbench_pair(pick("test_cor", "相关系数", c("pearson", "spearman", "kendall")),
                     pick("test_transform", "矩阵变换", c("none", "scale", "center", "log2", "log10", "ln", "rrarefy", "rrarefy_relative"))),
      workbench_pair(pick("test_proc", "边 P 值校正", adjust), prob("test_p", "边 P 阈值", .05)),
      when("(input.matrix_method === 'stability' && input.stability_topology) || (input.matrix_method === 'differential' && input.diff_draws > 0)",
           num("confidence", "置信水平", .95, .001, .999, .001)),
      num("test_seed", "随机种子", 1115),
      tags$small(if (stability) "重采样针对独立样本列。重复测量数据请先核对独立实验单位。" else "置换会重复计算。可先用少量重复检查输入。")),
    if (!stability) run)
}

removal_tests_ui <- function(ns) {
  when <- function(expr, ...) conditionalPanel(expr, ..., ns = ns)
  tagList(
    when("input.strategy === 'group'",
      selectizeInput(ns("extra_networks"), "同时比较其他网络", NULL, multiple = TRUE),
      when("!input.target_modules || !input.target_modules.length",
        textInput(ns("exclude_groups"), "自动扫描时排除的类别", "Unassigned, Unclassified, Unknown, Others")),
      selectInput(ns("null_model"), "随机对照", c("不使用" = "none", "匹配数量" = "random",
                    "匹配度数" = "degree", "匹配丰度" = "abundance")),
      when("input.null_model !== 'none'",
        workbench_pair(numericInput(ns("null_draws"), "对照次数", 100, min = 1),
                       numericInput(ns("group_seed"), "随机种子", 1115, min = 0))),
      when("input.null_model === 'abundance'",
        selectInput(ns("abundance_col"), "丰度字段", NULL), numericInput(ns("match_bins"), "丰度分层数", 5, min = 1)),
      selectInput(ns("loss_metric"), "移除热图指标", perturbation_curve_metrics(), selected = "Natural_connectivity"),
      selectInput(ns("loss_value"), "显示数值", c("损失" = "loss", "相对损失" = "relative_loss",
                      "移除前" = "before", "移除后" = "after", "标准化效应量（需随机对照）" = "SES")),
      checkboxInput(ns("return_survivors"), "完整 RDS 保留剩余网络"),
      when("input.return_survivors",
        checkboxInput(ns("update_centrality"), "更新度数与强度", TRUE),
        checkboxInput(ns("recompute_modules"), "重新划分剩余网络模块")),
      tags$small("从完整网络分别移除每个类别。目标留空自动扫描，缺失类别保留为空值。")),
    when("input.strategy === 'robustness'", checkboxInput(ns("all_nodes"), "逐一评估所有节点（耗时较长）")),
    checkboxInput(ns("keep_isolates"), "保留孤立节点", TRUE),
    actionButton(ns("run_test"), "运行分析并保存", class = "btn-primary w-100"))
}

# Match the independent ggNetView examples. Give fixtures a stable identifier
# separate from the editable display name, and never displace a user's graph.
network_example_item <- function(registry, key, type, data) {
  items <- isolate(registry$items)
  for (item in items) {
    if (identical(item$type, type) && identical(item$params$network_example, key)) return(item)
  }
  registry_add(registry, unique_registry_name(registry, key), type, data,
    source = if (key == "NatureWater") "ggNetView::otu_NatureWater" else "ggNetView::otu_rare_relative",
    params = list(network_example = key), activate = FALSE)
}

network_comparison_example <- function(registry, graphs) {
  groups <- if (graphs) c("WT","KO","OE") else c("WT","KO")
  meta <- ggNetView::otu_sample
  meta <- meta[order(match(meta$Group, groups), na.last = NA), c("Sample", "Group")]
  mat <- as.matrix(ggNetView::otu_rare_relative[, meta$Sample, drop = FALSE])
  keep <- head(order(rowMeans(mat), decreasing = TRUE), if (graphs) 40 else 20)
  mat <- mat[keep, , drop = FALSE]
  if (!graphs) return(c(
    network_example_item(registry, "WT-KO · 20 ASV", "matrix", mat)$id,
    network_example_item(registry, "WT-KO · 12 样本", "sample_metadata", meta)$id))
  vapply(groups, function(group) {
    network_example_item(registry, group, "graph", {
      m <- mat[, meta$Sample[meta$Group == group], drop = FALSE]
      ann <- ggNetView::tax_tab
      ann <- ann[ann$OTUID %in% rownames(m), ]
      ann$abundance <- rowMeans(m)[as.character(ann$OTUID)]
      ggNetView::build_graph_from_mat(m, method = "cor", cor.method = "spearman", proc = "none",
        r.threshold = .6, p.threshold = .05, node_annotation = ann, seed = 1, keep_stats = TRUE)
    })$id
  }, "", USE.NAMES = FALSE)
}

network_test_output <- function(ns, stability = FALSE) {
  when <- function(expr, ...) conditionalPanel(expr, ..., ns = ns)
  tagList(
    when("!output.test_ready",
      if (stability) tagList(
        when("input.matrix_method === 'stability'",
          ui_empty_state("graph-up", "哪些连边能在反复抽样后重现？",
            "选择特征矩阵或载入 NatureWater 示例。每次抽取一部分样本重新构网，对照边的入选频率、节点排名和拓扑指标。")),
        when("input.matrix_method === 'sensitivity'",
          ui_empty_state("sliders2", "改变相关阈值，网络会怎样变化？",
            "保留全部样本，逐一调整相关系数的绝对值下限，观察网络规模、连通分量和高连接节点的排名。"))
      ) else ui_empty_state("intersect", "等待分析", "选好数据和参数后运行。结果表和图形会保存到工作区。")),
    when("output.test_ready",
      bslib::card(full_screen = TRUE, class = "test-result",
        bslib::card_header(div(class = "section-head", textOutput(ns("test_title")),
          when("output.test_plot_ready",
            downloadButton(ns("test_png"), "PNG"), downloadButton(ns("test_pdf"), "PDF")))),
        textOutput(ns("test_note")),
        if (stability) div(class = "test-view-options",
          selectInput(ns("stability_metric"), "图示指标", NULL, selectize = FALSE),
          when("input.stability_metric === 'rank'",
            numericInput(ns("rank_nodes"), "前 N 个节点", 10, min = 1, step = 1)),
          tags$small("切换图示沿用当前计算结果，同步更新报告。")),
        when("output.has_contrasts", selectInput(ns("selected_pair"), "图示比较对", NULL, selectize = FALSE)),
        when("output.test_plot_ready", plotOutput(ns("test_plot"), height = "400px")),
        div(class = "test-table-tools", selectInput(ns("test_table"), NULL, NULL),
          downloadButton(ns("test_csv"), "当前表 CSV"), downloadButton(ns("test_rds"), "完整结果 RDS")),
        DT::DTOutput(ns("test_data")))))
}

network_test_server <- function(input, output, session, registry, removal = FALSE, stability = FALSE) {
  latest <- reactiveVal()
  method <- reactive(if (removal) input$strategy else if (identical(input$task, "compare"))
    input$graph_method else input$matrix_method)
  if (!removal && !stability) {
    observeEvent(input$comparison_example, {
      tryCatch({
        graphs <- identical(input$task, "compare")
        ids <- with_task_feedback(session, "载入比较示例", session$ns("comparison_example"),
                                  network_comparison_example(registry, graphs))
        # The common registry observer refreshes choices first.
        session$onFlushed(function() {
          if (graphs) {
            updateSelectizeInput(session, "compare_graph_ids", selected = ids)
            notify("已载入 WT、KO 和 OE 三个网络，每组使用相同的 40 个候选 ASV。", duration = 1)
          } else {
            updateSelectInput(session, "multi_matrix_id", selected = ids[1])
            updateSelectInput(session, "multi_group_id", selected = ids[2])
            updateSelectInput(session, "test_cor", selected = "spearman")
            updateSelectInput(session, "test_proc", selected = "BH")
            updateNumericInput(session, "test_p", value = .05)
            updateTextInput(session, "block", value = "")
            updateCheckboxInput(session, "paired", value = FALSE)
            updateSelectizeInput(session, "test_groups", selected = character())
            notify("已载入 WT 和 KO 各 6 个样本及丰度最高的 20 个 ASV。")
          }
        }, once = TRUE)
      }, error = function(e) notify(conditionMessage(e), "error"))
    })
    observeEvent(input$compare_graph_ids, {
      ids <- input$compare_graph_ids
      labels <- vapply(ids, function(id) registry_get(registry, id)$name, "")
      updateSelectInput(session, "reference_graph", selected = "",
        choices = c("两两比较" = "", setNames(seq_along(ids), labels)))
    }, ignoreNULL = FALSE)
    observeEvent(input$multi_group_id, {
      item <- if (isTruthy(input$multi_group_id)) registry_get(registry, input$multi_group_id)
      groups <- if (!is.null(item)) unique(as.character(as.data.frame(item$data)$Group))
      updateSelectizeInput(session, "test_groups", choices = groups %||% character(), selected = character())
    }, ignoreNULL = FALSE)
  } else if (removal) {
    observe({
      graphs <- registry_choices(registry, "graph")
      graphs <- graphs[!graphs %in% input$attack_graph_id]
      updateSelectizeInput(session, "extra_networks", choices = graphs,
                           selected = intersect(isolate(input$extra_networks), unname(graphs)))
    })
    observeEvent(input$attack_graph_id, {
      item <- analysis_item(registry, input$attack_graph_id)
      if (is.null(item)) return()
      attrs <- igraph::vertex_attr(item$data)
      updateSelectInput(session, "abundance_col", choices = names(attrs)[vapply(attrs, is.numeric, TRUE)])
    })
  }
  observeEvent(method(), latest(NULL))
  current <- reactive({
    key <- req(method())
    if (removal) {
      c(input$attack_graph_id, if (key == "group") input$extra_networks)
    } else if (identical(input$task, "compare")) input$compare_graph_ids else
      c(input$multi_matrix_id, if (key %in% c("differential","topology_diff") && isTruthy(input$multi_group_id)) input$multi_group_id)
  })
  observeEvent(current(), latest(NULL))
  observeEvent(input$run_test, {
    tryCatch({
      key <- req(method())
      title <- network_test_names[[key]]
      ids <- unique(current())
      if (!length(ids) || any(!nzchar(ids))) stop("请先选择所需的数据对象。")
      items <- lapply(ids, function(id) registry_get(registry, id))
      values <- setNames(lapply(items, `[[`, "data"), vapply(items, `[[`, "", "name"))
      params <- network_test_settings(key, input)
      if (key == "group" && params$display$value == "SES" && params$options$null_model == "none")
        stop("标准化效应量需要选择随机对照。")
      result <- with_task_feedback(session, title, session$ns("run_test"),
                                   run_network_test(values, params))
      names_out <- names(result$outputs)
      saved <- vapply(names_out, function(field) {
        value <- result$outputs[[field]]
        type <- if (field == "figure") "plot" else if (inherits(value, "igraph")) "graph" else "result"
        name <- unique_registry_name(registry, paste(key, field, sep = "_"))
        registry_add(registry, name, type, value, source = ids, params = params, activate = FALSE)$id
      }, "")
      description <- paste(title, "·", paste(names(values), collapse = "、"))
      summary <- network_test_summary(result$fit, key)
      if (stability) {
        edge_label <- if (key == "sensitivity") "连边数" else "边入选频率"
        choices <- c(setNames("edges", edge_label), "节点排名" = "rank", "节点数" = "nodes",
                     "模块数" = "modules", "连通分量" = "components")
        if (!is.null(result$fit$topology)) choices <- c(choices, "拓扑指标" = "topology")
        updateSelectInput(session, "stability_metric", choices = choices, selected = params$display$metric)
      }
      if (length(result$fit$pairwise)) {
        pair_labels <- vapply(result$fit$pairwise, function(x) paste(x$groups, collapse = " → "), "")
        updateSelectInput(session, "selected_pair", choices = setNames(seq_along(pair_labels), pair_labels), selected = 1)
      }
      columns <- names(result$tables)
      labels <- c(summary = "汇总", reference = "全样本网络", topology_draws = "各次拓扑指标", overall = "总体检验", node_info = "节点明细", edge_info = "连边明细",
        topology = "拓扑指标", counts = "角色计数", transitions = "角色转换", similarity = "相似度",
        module_info = "模块明细", overlap = "模块重叠", pairwise_edge_info = "成对差异边", pairwise_topology = "成对拓扑差异",
        estimates = "分组估计", group_info = "样本分组", comparisons = "对比组", curve = "移除曲线",
        robustness_index = "稳健性积分", removed_edges = "移除连边", removed_nodes = "移除节点")
      known <- columns %in% names(labels)
      labels <- ifelse(known, labels[columns], columns)
      run_id <- analysis_record(registry, "network_test", title, ids, saved, params,
        paste(c(description, summary, result$note), collapse = " "),
        tables = head(setNames(result$tables, labels), 2),
        plots = if (is.null(result$plot)) list() else setNames(list(result$plot), title))
      latest(c(result, list(title = description, key = key, params = params, run_id = run_id,
                            summary = summary, topology_fields = params$display$topology)))
      updateSelectInput(session, "test_table", choices = setNames(columns, labels), selected = columns[1])
    }, error = function(e) notify(conditionMessage(e), "error"))
  })
  # Update only the active step's graphic. Keep the stored figure and exported
  # script in sync while leaving all analytical inputs and earlier steps intact.
  refresh_view <- function(params) {
    last <- req(latest())
    if (identical(last$params, params)) return()
    rendered <- network_test_figure(last$fit, params)
    if (is.null(rendered$plot)) {
      if (stability) updateSelectInput(session, "stability_metric", selected = last$params$display$metric)
      if (length(last$fit$pairwise)) updateSelectInput(session, "selected_pair", selected = last$params$pair %||% 1L)
      return(notify(rendered$note %||% "此项没有可绘制的结果。", "error"))
    }
    run <- req(registry$runs[[last$run_id]])
    id <- run$outputs[["figure"]]
    item <- run$output_items[[id]]
    if (is.null(item) || !identical(item$created_at, registry$items[[id]]$created_at)) return()
    item$data <- rendered$plot
    item$params <- params
    registry$items[[id]] <- item
    run$output_items[[id]] <- item
    last$params <- params
    last$plot <- rendered$plot
    last$note <- rendered$note
    latest(last)
    analysis_update(registry, last$run_id, params = params, output_items = run$output_items,
      method = paste(c(last$title, last$summary, last$note), collapse = " "),
      plots = setNames(list(rendered$plot), run$title))
  }
  if (stability) {
    observeEvent(list(input$stability_metric, input$rank_nodes), {
      last <- req(latest())
      metric <- req(input$stability_metric)
      params <- last$params
      opts <- list(metric = metric)
      if (metric == "topology") {
        req(!is.null(last$fit$topology))
        opts$topology <- last$topology_fields
      }
      if (metric == "rank") {
        n <- req(input$rank_nodes)
        req(is.finite(n), n >= 1, n == floor(n))
        opts$top_n <- as.integer(n)
      }
      params$display <- opts
      refresh_view(params)
    }, ignoreInit = TRUE)
  }
  observeEvent(input$selected_pair, {
    last <- req(latest())
    index <- as.integer(input$selected_pair)
    req(index %in% seq_along(last$fit$pairwise))
    params <- last$params
    params$pair <- index
    refresh_view(params)
  })
  output$has_contrasts <- reactive(length(latest()$fit$pairwise) > 1L && !is.null(latest()$plot))
  for (ext in c("png","pdf")) local({
    format <- ext
    output[[paste0("test_", format)]] <- downloadHandler(
      filename = function() paste0(latest()$key, ".", format),
      content = function(path) {
        plot <- req(latest()$plot)
        if (format == "png") write_plot_png(plot, path) else
          ggplot2::ggsave(path, plot, width = 8, height = 6,
                          device = if (capabilities("cairo")) grDevices::cairo_pdf else grDevices::pdf)
      })
  })
  output$test_ready <- reactive(!is.null(latest()))
  output$test_plot_ready <- reactive(!is.null(latest()$plot))
  for (id in c("test_ready", "test_plot_ready", "has_contrasts")) outputOptions(output, id, suspendWhenHidden = FALSE)
  output$test_title <- renderText(req(latest())$title)
  output$test_note <- renderText(paste(c(latest()$summary, latest()$note), collapse = " "))
  output$test_plot <- renderPlot({req(latest()$plot); latest()$plot}, res = 96)
  table <- reactive({
    tables <- req(latest())$tables
    req(tables[[req(input$test_table)]])
  })
  output$test_data <- DT::renderDT({
    if (is.null(latest())) return(NULL)
    dt_table(table(), digits = 5, toolbar = FALSE)
  })
  outputOptions(output, "test_data", suspendWhenHidden = FALSE)
  output$test_csv <- downloadHandler(filename = function() paste0(latest()$key, "_", input$test_table, ".csv"),
                                     content = function(file) write_registry_table(table(), file))
  output$test_rds <- downloadHandler(filename = function() paste0(latest()$key, ".rds"),
                                     content = function(file) saveRDS(req(latest())$fit, file))
}
