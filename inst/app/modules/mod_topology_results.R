mod_topology_results_ui <- function(id) {
  ns <- shiny::NS(id)
  pair <- function(...) shiny::div(class = "topology-control-grid", ...)
  panel <- function(title, key, hint) {
    bslib::nav_panel(
      title, value = key,
      shiny::conditionalPanel(sprintf("!output.%s_ready", key), ns = ns, shiny::helpText(hint)),
      shiny::conditionalPanel(sprintf("output.%s_ready", key), ns = ns,
        if (key == "topology") shiny::tagList(
          shiny::uiOutput(ns("topology_metrics")),
          shiny::radioButtons(ns("topology_view"), label = NULL,
            choices = c("结果解析" = "guide", "原始表格" = "raw"), inline = TRUE),
          shiny::conditionalPanel("input.topology_view === 'guide'", ns = ns,
            shiny::uiOutput(ns("topology_insight")),
            shiny::uiOutput(ns("topology_note")))
        ) else shiny::uiOutput(ns(paste0(key, "_insight"))),
        if (key == "topology") shinycssloaders::withSpinner(DT::DTOutput(ns(key)), type = 6) else DT::DTOutput(ns(key)),
        shiny::div(shiny::downloadButton(ns(paste0("download_", key)), "下载 CSV"))
      )
    )
  }
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      title = "拓扑与节点指标", width = 330, open = list(desktop = "open", mobile = "always"),
      shiny::selectInput(ns("graph_id"), "网络对象", choices = character()),
      shiny::selectInput(ns("matrix_id"), "丰度矩阵（样本分析或稳健性）", choices = character()),
      shiny::conditionalPanel("!input.matrix_id", ns = ns,
        workbench_link("Data Hub", "导入配套矩阵")),
      bslib::accordion(
        open = "network", multiple = FALSE,
        bslib::accordion_panel(
          "整体拓扑", value = "network",
          shiny::checkboxInput(ns("use_matrix"), "使用丰度矩阵估计凝聚力与稳健性", FALSE),
          pair(
            shiny::numericInput(ns("topology_bootstrap"), "重复次数", 0, min = 0, step = 1),
            shiny::numericInput(ns("topology_seed"), "随机种子", 1115, min = 0, step = 1)
          ),
          shiny::helpText("填 0 只计算静态指标。大于 0 时比较随机网络，提供矩阵后还可估计移除节点后的稳健性。"),
          shiny::checkboxInput(ns("topology_parallel_api"), "使用并行版接口", FALSE),
          shiny::conditionalPanel("input.topology_parallel_api", ns = ns,
            shiny::checkboxInput(ns("topology_parallel"), "启用多个进程", FALSE),
            shiny::numericInput(ns("topology_workers"), "工作进程数", 1, min = 1, step = 1)),
          shiny::actionButton(ns("calculate"), "计算整体拓扑", class = "btn-primary w-100")
        ),
        bslib::accordion_panel(
          "样本拓扑", value = "samples",
          shiny::helpText("对每列样本中丰度非零的节点提取子图。计算量随样本数和重复次数增加。"),
          pair(
            shiny::numericInput(ns("sample_bootstrap"), "重复次数", 0, min = 0, step = 1),
            shiny::numericInput(ns("sample_seed"), "随机种子", 1115, min = 0, step = 1)
          ),
          shiny::checkboxInput(ns("sample_parallel"), "并行计算样本", FALSE),
          shiny::conditionalPanel("input.sample_parallel", ns = ns,
            shiny::numericInput(ns("sample_workers"), "工作进程数", 1, min = 1, step = 1)),
          shiny::actionButton(ns("calculate_sample_topology"), "计算样本拓扑", class = "btn-primary w-100")
        ),
        bslib::accordion_panel(
          "丰度矩阵推断参数", value = "inference",
          shiny::helpText("仅用于选择丰度矩阵的整体拓扑与样本拓扑，不改变原网络。"),
          shiny::selectInput(ns("transform"), "矩阵变换", c("none", "scale", "center", "log2", "log10", "ln", "rrarefy", "rrarefy_relative")),
          shiny::selectInput(ns("method"), "推断方法", c("cor", "WGCNA", "SPARCC", "SpiecEasi")),
          shiny::conditionalPanel("input.method === 'cor' || input.method === 'WGCNA'", ns = ns,
            shiny::selectInput(ns("cor_method"), "相关方法", c("pearson", "kendall", "spearman"))),
          shiny::conditionalPanel("input.method !== 'SpiecEasi'", ns = ns,
            shiny::selectInput(ns("proc"), "P 值校正", c("none", "BH", "BY", "fdr", "holm", "hochberg", "hommel", "bonferroni")),
            pair(shiny::numericInput(ns("r"), "|r| 阈值", 0.2, min = 0, max = 1, step = 0.05),
                 shiny::numericInput(ns("p"), "P 值阈值", 1, min = 0, max = 1, step = 0.01))),
          shiny::conditionalPanel("input.method === 'SPARCC'", ns = ns,
            shiny::numericInput(ns("sparcc_R"), "SparCC 重复次数", 20, min = 1, step = 1)),
          shiny::conditionalPanel("input.method === 'SpiecEasi'", ns = ns,
            shiny::selectInput(ns("spiec"), "SPIEC-EASI 算法", c("mb", "glasso")))
        ),
        bslib::accordion_panel(
          "节点中心性", value = "centrality",
          shiny::checkboxGroupInput(ns("measures"), "选择指标", choices = centrality_measures(),
                                    selected = unname(centrality_measures())),
          shiny::checkboxInput(ns("weighted_centrality"), "使用正权重（按连接强度）", FALSE),
          shiny::checkboxInput(ns("save_centrality_graph"), "另存带指标的网络用于绘图", FALSE),
          shiny::actionButton(ns("calculate_centrality"), "计算中心性", class = "btn-primary w-100")
        ),
        bslib::accordion_panel(
          "综合影响力 IVI", value = "ivi",
          shiny::selectInput(ns("ivi_scale"), "标准化", c("range", "z-scale", "none")),
          pair(shiny::numericInput(ns("ivi_distance"), "距离 d", 3, min = 1, step = 1),
               shiny::numericInput(ns("ivi_workers"), "进程数", 1, min = 1, step = 1)),
          shiny::checkboxInput(ns("ivi_directed"), "按有向图处理", FALSE),
          shiny::conditionalPanel("input.ivi_directed", ns = ns,
            shiny::selectInput(ns("ivi_mode"), "方向", c("all", "in", "out"))),
          shiny::checkboxInput(ns("ivi_weighted"), "将 weight 作为路径距离", FALSE),
          shiny::checkboxInput(ns("save_ivi_graph"), "另存带 IVI 的网络用于绘图", FALSE),
          shiny::actionButton(ns("calculate_ivi"), "计算 IVI", class = "btn-primary w-100")
        )
      ),
      shiny::textOutput(ns("status"))
    ),
    shiny::uiOutput(ns("placeholder")),
    shiny::conditionalPanel("input.graph_id", ns = ns,
      bslib::navset_card_tab(
        id = ns("results"), full_screen = TRUE,
        panel("整体拓扑", "topology", "点击「计算整体拓扑」查看网络结构特点、连接分布与各项指标。"),
        panel("稳健性", "robustness", "勾选使用丰度矩阵，并将重复次数设为正数。若没有边通过阈值，稳健性将无法估计。"),
        panel("节点指标", "node_metrics", "选择节点中心性或 IVI 进行计算。这里显示最近一次节点结果，历史结果保留在导出页。"),
        panel("样本拓扑", "sample_topology", "选择丰度矩阵并计算样本拓扑。若计算未成功，请查看样本状态。"),
        panel("样本状态", "sample_stats", "计算样本拓扑后可检查每个样本的节点数、边数和运行情况。"),
        panel("样本稳健性", "sample_robustness", "将样本拓扑的重复次数设为正数。未通过筛选的样本不产生有效估计。")
      )
    )
  )
}

centrality_measures <- function() {
  c("介数" = "Betweenness", "接近中心性" = "Closeness", "特征向量" = "Eigenvector",
    "PageRank" = "PageRank", "HITS 枢纽" = "Hub_score", "HITS 权威" = "Authority_score",
    "核数" = "Coreness", "调和中心性" = "Harmonic")
}

# The v0.3.0 API already returns one row per metric. Keep the stored data and
# download untouched, including the package's historical field spellings.
topology_metric_guide <- function() {
  list(
    Node = c("节点数", "网络中的节点总数"),
    Edge = c("边数", "网络中的连接总数"),
    Degree = c("平均度", "各节点度的均值，有向图计入入度和出度"),
    Distance = c("平均路径长度", "忽略方向和边权后，可达节点对的平均最短距离"),
    Diameter = c("网络直径", "忽略方向和边权后，有限最短距离的最大值"),
    Density = c("网络密度", "实际边数占可能边数的比例"),
    Transitivity_global = c("全局聚类系数", "连通三元组中形成闭合三角形的比例"),
    Transitivity_local = c("平均局部聚类系数", "对各节点邻居之间的连接比例取均值，略去未定义值"),
    Betweenness = c("平均节点介数", "节点位于其他节点对最短路径上的介数均值"),
    Betweenness_edge = c("平均边介数", "各条边在节点对最短路径上的介数均值"),
    Closeness = c("平均接近中心性", "各节点到其他可达节点的距离总和取倒数，再求均值"),
    Eigen_centrality = c("平均特征向量中心性", "根据邻接矩阵主特征向量计算的节点得分均值"),
    Modularity = c("模块度", "按快速贪心法划分社区后，衡量社区内连接超出随机预期的程度"),
    K_core_mean = c("平均核数", "各节点所属最高阶 k 核的阶数均值"),
    K_core_max = c("最大核数", "网络中最高的 k 核阶数"),
    K_core_min = c("最小核数", "全部节点核数的最小值"),
    Network_efficiency = c("网络效率", "不同节点间最短距离倒数的均值，不可达时计为 0"),
    Network_info.centrality = c("网络信息中心性", "逐一移除单个节点后，网络效率相对降幅之和"),
    Cohension_Positive = c("正凝聚力", "按节点平均丰度加权后，正关联贡献的非零均值"),
    Cohension_Negative = c("负凝聚力", "按节点平均丰度加权后，负关联贡献的非零均值"),
    Robustness_weight = c("加权稳健性", "按丰度加权，汇总不同移除比例下的平均存留比例"),
    Robustness_unweight = c("非加权稳健性", "不按丰度加权，汇总不同移除比例下的平均存留比例"),
    Vulenrability = c("脆弱性", "逐一移除单个节点后，网络效率相对降幅的最大值"),
    Stability = c("稳定性", "加权与非加权稳健性的算术平均值")
  )
}

topology_reading_table <- function(tb, bootstrap, matrix_attached) {
  guide <- topology_metric_guide()
  keys <- as.character(tb$Topology)
  labels <- vapply(keys, function(key) (guide[[key]] %||% c(key, ""))[[1]], "")
  meanings <- vapply(keys, function(key) (guide[[key]] %||% c(key, ""))[[2]], "")
  simulation <- keys %in% c("Robustness_weight", "Robustness_unweight", "Stability")
  with_matrix <- simulation | keys %in% c("Cohension_Positive", "Cohension_Negative")
  values <- function(x, skipped) {
    shown <- vapply(x, function(v) if (is.finite(v)) format(signif(v, 6), trim = TRUE) else "未定义", "")
    shown[!is.finite(x) & skipped] <- "未计算"
    shown
  }
  target <- values(tb$Target_network, (!matrix_attached & with_matrix) | (bootstrap == 0 & simulation))
  display <- data.frame(指标 = unname(labels), 目标网络 = target, check.names = FALSE)
  if (bootstrap > 0) {
    random <- tb[["Random_nerwork"]] %||% tb[["Random_network"]]
    display$随机网络均值 <- values(random, with_matrix)
  }
  display$指标含义 <- unname(meanings)
  display
}

topology_result_table <- function(value) {
  if (is.data.frame(value)) return(value)
  if (is.list(value) && is.data.frame(value$topology)) return(value$topology)
  as.data.frame(value)
}

topology_robustness_table <- function(value) {
  if (is.list(value) && is.data.frame(value$Robustness)) return(value$Robustness)
  data.frame()
}

empty_result_table <- function() data.frame()

topology_download_handler <- function(table_fn, filename) {
  shiny::downloadHandler(
    filename = function() filename,
    content = function(file) write_registry_table(table_fn(), file)
  )
}

mod_topology_results_server <- function(id, registry) {
  shiny::moduleServer(id, function(input, output, session) {
    keys <- c("topology", "robustness", "node_metrics", "sample_topology", "sample_stats", "sample_robustness")
    tables <- shiny::reactiveValues()
    status <- shiny::reactiveVal("")
    keep_source <- analysis_selectors(input, session, registry, list(graph = "graph_id", matrix = "matrix_id"))
    shiny::observeEvent(input$graph_id, {
      for (key in keys) tables[[key]] <- empty_result_table()
      status("")
    }, ignoreNULL = FALSE, priority = 10)
    shiny::observeEvent(input$matrix_id, {
      for (key in c("sample_topology", "sample_stats", "sample_robustness")) tables[[key]] <- empty_result_table()
      if (isTRUE(tables$matrix_attached)) {
        tables$topology <- tables$robustness <- empty_result_table()
        tables$matrix_attached <- FALSE
      }
    }, ignoreNULL = FALSE, priority = 10)
    output$placeholder <- shiny::renderUI({
      if (!shiny::isTruthy(input$graph_id)) return(analysis_graph_prompt())
      item <- analysis_item(registry, input$graph_id)
      if (!is.null(item)) analysis_dense_note(igraph::vcount(item$data))
    })
    output$status <- shiny::renderText(status())

    # Each tab renders only when visible. The CSV handler always uses the
    # full unrounded ggNetView result, independent of DT filtering or paging.
    lapply(keys, function(key) {
      ready <- paste0(key, "_ready")
      table <- shiny::reactive(tables[[key]] %||% data.frame())
      output[[ready]] <- function(...) nrow(table()) > 0
      shiny::outputOptions(output, ready, suspendWhenHidden = FALSE)
      # The displayed and exported readings share one snapshot per calculation.
      output[[paste0(key, "_insight")]] <- shiny::renderUI({
        if (nrow(table())) tables[[paste0(key, "_insight")]]
      })
      output[[key]] <- DT::renderDT({
        shiny::validate(shiny::need(nrow(table()) > 0, "暂无可显示的结果。"))
        tb <- table()
        if (key == "topology" && !identical(input$topology_view, "raw")) {
          tb <- topology_reading_table(tb, tables$bootstrap, tables$matrix_attached)
        } else if (key == "sample_topology") {
          # The public return schema spells this column Random_nerwork.
          # Keep that name in exports for users who reuse the table in R.
          labels <- c(Topology = "指标", Target_network = "目标网络", Random_nerwork = "随机网络均值",
                      Random_network = "随机网络均值", Sample = "样本")
          cols <- intersect(names(tb), names(labels))
          names(tb)[match(cols, names(tb))] <- unname(labels[cols])
        }
        dt_table(tb, digits = if (key == "sample_stats") 0 else 5)
      })
      output[[paste0("download_", key)]] <- topology_download_handler(table, paste0("ggnetview_", key, ".csv"))
    })
    output$topology_note <- shiny::renderUI({
      shiny::req(nrow(tables$topology) > 0)
      shiny::div(class = "form-text mb-2",
        if (tables$bootstrap == 0) "本次未生成随机网络。",
        if (!tables$matrix_attached) "本次未启用丰度矩阵，未计算凝聚力、稳健性和稳定性。"
        else if (tables$bootstrap == 0) "重复次数为 0，未计算稳健性和稳定性。",
        "「未定义」表示已请求计算，但没有可用的有限数值。")
    })
    output$topology_metrics <- shiny::renderUI({
      tb <- tables$topology
      shiny::req(nrow(tb) > 0)
      analysis_summary(
        ggnv_value_box("节点", topology_metric_value(tb, "Node"), icon = "diagram-3"),
        ggnv_value_box("边", topology_metric_value(tb, "Edge"), icon = "share"),
        ggnv_value_box("平均度", topology_metric_value(tb, "Degree"), icon = "graph-up"),
        ggnv_value_box("模块度", topology_metric_value(tb, "Modularity"), icon = "grid-3x3-gap")
      )
    })

    save_result <- function(item, key, value, params, source, metric = key) {
      tables[[key]] <- value
      if (!nrow(value)) return(NULL)
      name <- unique_registry_name(registry, paste0(item$name, "_", metric))
      registry_add(registry, name, "result", value, source = source, params = c(list(metric = metric), params))
    }

    run_topology <- function(sample = FALSE) {
      graph <- analysis_item(registry, input$graph_id)
      if (is.null(graph)) return(notify("请先选择网络。", type = "warning"))
      use_matrix <- sample || isTRUE(input$use_matrix)
      matrix <- if (use_matrix) analysis_item(registry, input$matrix_id)
      if (use_matrix && is.null(matrix)) return(notify("请先选择样本丰度矩阵。", type = "warning"))
      source <- paste(c(graph$id, matrix$id), collapse = ",")
      prefix <- if (sample) "sample_" else "topology_"
      field <- function(key, default) input[[paste0(prefix, key)]] %||% default
      parallel_api <- isTRUE(if (sample) input$sample_parallel else input$topology_parallel_api)
      params <- list(
        parallel_api = parallel_api, bootstrap = field("bootstrap", 0),
        parallel = parallel_api && isTRUE(field("parallel", FALSE)),
        n_workers = field("workers", 1), seed = field("seed", 1115)
      )
      whole <- function(x, min) isTRUE(is.finite(x)) && x >= min && x <= .Machine$integer.max && x == floor(x)
      if (!whole(params$bootstrap, 0) || !whole(params$seed, 0) || !whole(params$n_workers, 1)) {
        return(notify("请填写非负整数重复次数和种子，工作进程数至少为 1。", type = "warning"))
      }
      if (use_matrix) {
        params <- c(params, list(method = input$method %||% "cor", cor.method = input$cor_method %||% "pearson",
                                 transfrom.method = input$transform %||% "none", proc = input$proc %||% "none",
                                 r.threshold = input$r %||% 0.2, p.threshold = input$p %||% 1,
                                 SpiecEasi.method = input$spiec %||% "mb", sparcc_R = input$sparcc_R %||% 20))
        if (params$method != "SpiecEasi" && any(!is.finite(c(params$r.threshold, params$p.threshold)) |
            c(params$r.threshold, params$p.threshold) < 0 | c(params$r.threshold, params$p.threshold) > 1)) {
          return(notify("相关与 P 值阈值应在 0 与 1 之间。", type = "warning"))
        }
      }

      main <- if (sample) "sample_topology" else "topology"
      robust <- if (sample) "sample_robustness" else "robustness"
      tables[[main]] <- tables[[robust]] <- data.frame()
      if (sample) tables$sample_stats <- data.frame()
      result <- with_task_feedback(session, if (sample) "样本拓扑" else "整体拓扑",
        session$ns(if (sample) "calculate_sample_topology" else "calculate"), {
          if (sample) {
            safe_sample_topology(graph$data, matrix$data, params)
          } else if (use_matrix) {
            checked <- topology_matrix(graph$data, matrix$data)
            if (!checked$ok) checked else {
              ids <- igraph::vertex_attr(graph$data, "name")
              if (!all(ids %in% rownames(checked$value))) {
                app_failure("矩阵必须覆盖全部网络节点，请检查特征 ID。")
              } else {
                safe_topology(coerce_tbl_graph(graph$data), c(params, list(mat = checked$value[ids, , drop = FALSE])))
              }
            }
          } else safe_topology(coerce_tbl_graph(graph$data), params)
        })
      if (!result$ok) return(analysis_error(status, result))

      tb <- topology_result_table(result$value)
      rb <- topology_robustness_table(result$value)
      saved <- save_result(graph, main, tb, params, source, if (sample) "sample_topology" else "network_topology")
      outputs <- character()
      readings <- report_tables <- list()
      if (!is.null(saved)) {
        outputs[main] <- saved$id
        report_tables[[if (sample) "样本拓扑" else "整体拓扑"]] <- if (sample) tb else
          topology_reading_table(tb, params$bootstrap, use_matrix)
        readings[[main]] <- if (sample) topology_samples_reading(result$value$sample_stat, graph, matrix$name, tb) else
          topology_structure_reading(graph, tb, params, use_matrix)
      }
      if (topology_has_simulations(rb)) {
        saved_rb <- save_result(graph, robust, rb, params, source, if (sample) "sample_robustness" else "network_robustness")
        outputs[robust] <- saved_rb$id
        report_tables[[if (sample) "样本稳健性" else "网络稳健性"]] <- rb
        readings[[robust]] <- topology_removal_reading(rb, params, paste(graph$name, matrix$name, sep = " · "))
      }
      if (sample) {
        stats <- result$value$sample_stat
        saved_stats <- save_result(graph, "sample_stats", stats, params, source, "sample_topology_stats")
        if (!is.null(saved_stats)) {
          outputs["sample_stats"] <- saved_stats$id
          report_tables[["样本状态"]] <- stats
          readings$sample_stats <- topology_samples_reading(stats, graph, matrix$name)
        }
        ok <- sum(stats$Status == "OK")
        status(sprintf("%s · %s 个样本中 %s 个计算成功，详见样本状态。", matrix$name, nrow(stats), ok))
        if (!nrow(tb)) main <- "sample_stats"
      } else {
        tables$bootstrap <- params$bootstrap
        tables$matrix_attached <- use_matrix
        status(paste("已保存", saved$name))
      }
      for (key in names(outputs)) tables[[paste0(key, "_insight")]] <- readings[[key]]
      if (length(outputs)) {
        method <- paste0(if (sample) "按每个样本中丰度非零的节点提取原网络子图，" else "",
          "计算网络拓扑指标", if (use_matrix) paste0("，丰度矩阵采用 ", params$method,
            if (params$method %in% c("cor", "WGCNA")) paste0("（", params$cor.method, "）"), " 推断关联"),
          if (params$bootstrap > 0) sprintf("，重复 %d 次，随机种子 %d", params$bootstrap, params$seed) else "，未做随机模拟", "。")
        analysis_record(registry, if (sample) "sample_topology" else "topology",
          if (sample) "样本拓扑" else "整体拓扑", c(graph$id, matrix$id), outputs, params, method,
          insights = readings, tables = report_tables)
      }
      bslib::nav_select("results", main, session = session)
    }
    shiny::observeEvent(input$calculate, run_topology())
    shiny::observeEvent(input$calculate_sample_topology, run_topology(sample = TRUE))

    run_node_metric <- function(ivi = FALSE) {
      item <- analysis_item(registry, input$graph_id)
      if (is.null(item)) return(notify("请先选择网络。", type = "warning"))
      if (ivi) {
        metric <- "node_ivi"
        params <- list(scale = input$ivi_scale %||% "range", ncores = input$ivi_workers %||% 1L,
                       d = input$ivi_distance %||% 3L, directed = isTRUE(input$ivi_directed),
                       mode = if (isTRUE(input$ivi_directed)) input$ivi_mode %||% "all" else "all",
                       weights = if (isTRUE(input$ivi_weighted)) "weight")
        if (!all(is.finite(c(params$d, params$ncores))) || params$d < 1 || params$ncores < 1 ||
            params$d != floor(params$d) || params$ncores != floor(params$ncores)) {
          return(notify("距离和进程数须为正整数。", type = "warning"))
        }
        if (params$directed && !igraph::is_directed(item$data)) return(notify("当前网络为无向网络。", type = "warning"))
        result <- with_task_feedback(session, "节点 IVI", session$ns("calculate_ivi"),
                                     do.call(safe_node_ivi, c(list(graph = item$data), params)))
      } else {
        metric <- "node_centrality"
        if (!length(input$measures)) return(notify("请选择至少一个中心性指标。", type = "warning"))
        params <- list(measures = input$measures, weighted = isTRUE(input$weighted_centrality))
        result <- with_task_feedback(session, "节点中心性", session$ns("calculate_centrality"),
                                     do.call(safe_node_centrality, c(list(graph = item$data), params)))
      }
      if (!result$ok) {
        tables$node_metrics <- data.frame()
        return(analysis_error(status, result))
      }
      tb <- result$value
      first <- c("name", if (ivi) "IVI" else params$measures)
      tb <- tb[union(intersect(first, names(tb)), names(tb))]
      saved <- save_result(item, "node_metrics", tb, params, item$id, metric)
      outputs <- c(node_metrics = saved$id)
      if (isTRUE(if (ivi) input$save_ivi_graph else input$save_centrality_graph)) {
        added <- registry_add(registry, unique_registry_name(registry, paste0(saved$name, "_graph")), "graph",
                              result$graph, source = item$id, params = c(list(metric = metric), params))
        outputs["graph"] <- added$id
        keep_source()
      }
      tables$node_metrics_insight <- topology_nodes_reading(tb, metric, params, item$name)
      method <- if (ivi) {
        sprintf("以距离 d = %d 和 %s 标准化设置计算 IVI，%s，%s。", params$d, params$scale,
                if (params$directed) paste("方向", params$mode) else "按无向图处理",
                if (is.null(params$weights)) "不加权" else "以 weight 作为路径距离")
      } else sprintf("%s计算 %s。", if (params$weighted) "按连接强度加权" else "忽略边权",
                     paste(params$measures, collapse = "、"))
      analysis_record(registry, if (ivi) "ivi" else "centrality", if (ivi) "综合影响力 IVI" else "节点中心性",
        item$id, outputs, params, method, insights = list(tables$node_metrics_insight), tables = list("节点指标" = tb))
      status(paste("已保存", saved$name))
      bslib::nav_select("results", "node_metrics", session = session)
    }
    shiny::observeEvent(input$calculate_centrality, run_node_metric())
    shiny::observeEvent(input$calculate_ivi, run_node_metric(ivi = TRUE))
  })
}
