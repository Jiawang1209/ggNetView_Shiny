perturbation_curve_metrics <- function() {
  c("最大连通分量占原网络比例" = "LCC_fraction", "连通分量数" = "N_components",
    "自然连通度" = "Natural_connectivity", "网络效率" = "Efficiency",
    "平均度" = "Mean_degree", "密度" = "Density", "全局聚类系数" = "Transitivity_global",
    "模块度" = "Modularity")
}

perturb_labels <- function(x) {
  paste0(paste(head(x, 2L), collapse = "、"), if (length(x) > 2L) sprintf("等 %d 个", length(x)))
}

perturb_strategy <- function(params) {
  switch(params$strategy,
    random = sprintf("随机移除 · %s 次均值 · 种子 %s", params$bootstrap %||% 100, params$seed %||% 123),
    targeted = sprintf("按 %s %s移除", params$centrality, if (isTRUE(params$decreasing)) "从高到低" else "从低到高"),
    manual = paste("移除节点", perturb_labels(params$target)),
    module = paste("移除模块", params$module_col, perturb_labels(params$target)))
}

# Treat numerical roundoff in symmetric solves and differencing as a tie.
perturb_peaks <- function(x) {
  valid <- is.finite(x)
  if (!any(valid)) return(integer())
  best <- max(abs(x[valid]))
  which(valid & abs(abs(x) - best) <= best * 1e-12)
}

# The package retains the requested grid even when rounding gives the same
# number of removed vertices. Never bridge NA gaps or use empty-graph zeros
# as measurements of density, modularity, etc.
perturb_attack_insight <- function(run, metric, other = NULL) {
  lcc <- identical(metric, "LCC_fraction")
  label <- names(perturbation_curve_metrics())[match(metric, perturbation_curve_metrics())]
  if (lcc) label <- if (run$directed) "最大弱连通分量占比" else "最大连通分量占比"
  before_after <- run$params$strategy %in% c("module", "manual")
  context <- paste(run$network, perturb_strategy(run$params), sep = " · ")
  fmt <- if (lcc) insight_pct else insight_num
  magnitude <- function(x) {
    if (lcc) paste0(insight_num(abs(x) * 100, 1L), " 个百分点") else insight_num(abs(x))
  }
  extract <- function(curve) {
    d <- curve[curve$metric == metric, c("fraction", "value")]
    d <- d[order(d$fraction), , drop = FALSE]
    if (!lcc) d$value[round(d$fraction * run$n) >= run$n] <- NA_real_
    d
  }
  d <- extract(run$curve)
  x <- d$fraction
  y <- d$value
  ties <- function(i) if (length(i) > 1L) sprintf("（%d 处并列，列出首处）", length(i)) else ""
  delta <- diff(y)
  # Different independent random samples may have equal removal counts.
  delta[diff(round(run$n * x)) == 0] <- NA_real_
  pick <- perturb_peaks(delta)
  details <- character()
  removed <- if (before_after && length(x) == 2L)
    sprintf("移除 %d 个节点（%s）后，", round(run$n * x[2L]), insight_pct(x[2L])) else ""
  if (!length(pick)) {
    lead <- sprintf("%s%s缺少可比较的相邻采样点。", removed, label)
  } else {
    i <- pick[1L]
    where <- if (before_after) removed else sprintf("移除比例从 %s 到 %s 时，", insight_pct(x[i]), insight_pct(x[i + 1L]))
    lead <- if (delta[i] == 0) {
      if (before_after) sprintf("%s%s保持在 %s。", removed, label, fmt(y[i])) else
        sprintf("可比较的相邻采样点间，%s均未变化。", label)
    } else
      sprintf("%s%s从 %s %s至 %s，%s%s%s。", where, label, fmt(y[i]),
              if (delta[i] > 0) "升" else "降", fmt(y[i + 1L]),
              if (before_after) "变化 " else "相邻采样点间最大变化为 ", magnitude(delta[i]), ties(pick))
  }
  if (lcc && !before_after) {
    half <- which(is.finite(y) & y <= 0.5)
    details["半数界线"] <- if (!length(half)) "所有有效采样点均高于 50%。" else if (half[1] == 1L) {
      sprintf("移除前占比已为 %s，未超过原网络的一半。", fmt(y[1]))
    } else {
      i <- half[1]
      sprintf("移除比例为 %s（%d 个节点）时，占比首次不超过 50%%，为 %s。",
              insight_pct(x[i]), round(x[i] * run$n), fmt(y[i]))
    }
  }
  if (!is.null(other) && identical(other$source, run$source)) {
    ref <- extract(other$data)
    matched <- match(round(x, 12L), round(ref$fraction, 12L))
    previous <- ref$value[matched]
    gap <- y - previous
    gap[round(x * run$n) %in% c(0, run$n) |
        round(x * run$n) != round(ref$fraction[matched] * run$n)] <- NA_real_
    pick <- perturb_peaks(gap)
    comparison <- if (!length(pick)) {
      "没有共同且有效的中间采样点。"
    } else if (gap[pick[1]] == 0) {
      sprintf("%d 个有效的共同中间采样点取值相同。", length(pick))
    } else {
      i <- pick[1]
      sprintf("共同采样点中，移除 %s 时差距最大。本次 %s，历史 %s，本次%s %s%s。",
              insight_pct(x[i]), fmt(y[i]), fmt(previous[i]), if (gap[i] > 0) "高" else "低",
              magnitude(gap[i]), ties(pick))
    }
    method <- if (length(other$params$strategy)) perturb_strategy(other$params) else other$name
    details["历史对比"] <- paste(method, comparison, sep = " · ")
  }
  if (any(!is.finite(y))) {
    details["可比范围"] <- sprintf("%d 个采样点中有 %d 个%s。", length(y), sum(!is.finite(y)),
      if (lcc) "缺少有效值" else "缺少有效值或已移除全部节点")
  }
  list(title = "移除后的结构变化", context = context, lead = lead, details = details,
       note = paste0(if (lcc) sprintf("占比以原网络的 %d 个节点为分母。", run$n) else "指标按剩余网络重算。",
                     if (before_after) "只有移除前后两个观测点。" else "采样区间受步长影响，不能据此确定临界点。"))
}

perturb_response_insight <- function(tb, params, network, press = FALSE) {
  source <- params$source
  score <- if (press) tb$net_response else tb$Influence
  result <- list(title = if (press) "持续扰动响应" else "节点影响传播",
                 context = paste(network, "· 源节点", perturb_labels(source)),
                 lead = "缺少可匹配的节点名称，无法区分源节点与响应节点。")
  if (!length(tb$name) || !all(source %in% tb$name)) return(result)
  keep <- !tb$name %in% source
  valid <- keep & is.finite(score) & !is.na(tb$name) & nzchar(tb$name)
  n <- sum(valid)
  skipped <- sum(keep) - n
  v <- score[valid]
  result$lead <- if (!sum(keep)) "已选择全部节点为源节点，没有其他节点可比较。" else
    if (!n) "源节点以外没有可比较的有效响应。" else
    sprintf("排除源节点后，%d 个有效响应中，正值 %d 个，负值 %d 个，零值 %d 个。",
            n, sum(v > 0), sum(v < 0), sum(v == 0))
  if (skipped) result$lead <- paste0(result$lead, "另有 ", skipped, " 个节点缺少有效值或名称。")
  if (n && any(v != 0)) {
    node_names <- tb$name[valid]
    strongest <- function(idx) {
      hits <- idx[perturb_peaks(v[idx])]
      shown <- head(hits, 2L)
      paste0(paste(sprintf("%s（%s）", node_names[shown], insight_num(v[shown], 5L)), collapse = "、"),
             if (length(hits) > 1L) sprintf("，共 %d 个并列", length(hits)))
    }
    result$details <- c("绝对值最大" = strongest(seq_len(n)))
    if (any(v > 0) && any(v < 0) && length(unique(sign(v[perturb_peaks(v)]))) == 1L) {
      if (max(v) > -min(v)) result$details["负向最强"] <- strongest(which(v < 0))
      else result$details["正向最强"] <- strongest(which(v > 0))
    }
  }
  if (press) {
    result$note <- "每个源节点施加单位扰动，多源响应相加。正负号仅表示模型响应方向。"
  } else {
    result$context <- paste0(result$context, " · 设定 α = ", insight_num(params$alpha),
      " · 每源 δ = ", insight_num(params$delta), if (params$signed) " · 保留符号" else " · 绝对权重")
    result$note <- paste0("表格按 |Influence| 排序，", if (params$drop_source) "源节点已置零。" else "保留源节点值。",
                          "正负号仅表示模型响应方向。")
  }
  result
}

perturb_press_insight <- function(value, params, network) {
  meta <- value$meta
  if (!isTRUE(meta$stable)) {
    return(list(title = "持续扰动的稳定性检查", context = network,
      lead = sprintf("最大特征值实部为 %s，未通过稳定性检查，无法可靠比较长期响应。", insight_num(meta$eigen_real_max)),
      note = "请检查作用矩阵和自调节系数。"))
  }
  if (nrow(value$response)) {
    result <- perturb_response_insight(value$response, params, network, press = TRUE)
  } else {
    # Scan one source column at a time without copying another n x n matrix.
    mat <- value$net_effect
    peak <- -Inf
    ties <- 0
    count <- 0
    for (j in seq.int(2L, ncol(mat))) {
      v <- mat[[j]]
      v[j - 1L] <- NA_real_ # ordered rows and columns refer to the same nodes
      ok <- is.finite(v)
      count <- count + sum(ok)
      if (!any(ok)) next
      best <- max(abs(v[ok]))
      if (best < peak * (1 - 1e-12)) next
      idx <- perturb_peaks(v)
      if (best > peak * (1 + 1e-12)) {
        pair <- sprintf("%s → %s，净效应为 %s", names(mat)[j], mat[[1L]][idx[1]], insight_num(v[idx[1]], 5L))
        peak <- best
        ties <- 0
      }
      ties <- ties + length(idx)
    }
    result <- list(title = "持续扰动的净效应", context = network,
      lead = if (!count) "没有可比较的非对角净效应。" else if (peak == 0) "所有有效的非对角净效应均为零。" else
        sprintf("%s。按绝对值在 %s 个有效节点对中最大%s。", pair, count,
                if (ties > 1) sprintf("（%s 对并列，列出一对）", ties) else ""),
      note = "箭头由施加单位扰动的节点指向响应节点，已排除节点自身。")
  }
  if (!length(params$self_regulation) || is.na(suppressWarnings(as.numeric(params$self_regulation)))) {
    result$note <- paste0(result$note, "自动自调节系数使模型稳定，不能据此推断实际系统稳定。")
  }
  result
}

mod_perturbation_ui <- function(id) {
  ns <- shiny::NS(id)
  pair <- function(...) shiny::div(class = "topology-control-grid", ...)
  many <- function(key, label) shiny::selectizeInput(ns(key), label, choices = character(), multiple = TRUE)
  testing <- "input.mode == 'attack' && ['group','robustness'].includes(input.strategy)"
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      title = "虚拟扰动", width = 330, open = list(desktop = "open", mobile = "always"),
      bslib::accordion(
        open = "attack", multiple = FALSE, id = ns("mode"),
        bslib::accordion_panel(
          "节点移除", value = "attack",
          shiny::selectInput(ns("attack_graph_id"), "网络对象", choices = character()),
          shiny::selectInput(ns("strategy"), "移除策略",
            c("随机移除" = "random", "按中心性排序" = "targeted", "移除模块" = "module", "指定节点" = "manual",
              network_test_choices(c("group", "robustness")))),
          shiny::conditionalPanel("input.strategy === 'targeted'", ns = ns,
            shiny::selectInput(ns("centrality"), "中心性指标",
              choices = c("degree", "strength", "betweenness", "closeness", "eigenvector", "ivi")),
            shiny::checkboxInput(ns("decreasing"), "优先移除中心性高的节点", TRUE),
            shiny::checkboxInput(ns("adaptive"), "每移除一个节点后重新排序")),
          shiny::conditionalPanel("input.strategy === 'module' || input.strategy === 'group'", ns = ns,
            shiny::selectInput(ns("module_col"), "分组属性", choices = character()),
            many("target_modules", "移除目标")),
          shiny::conditionalPanel("input.strategy === 'manual' || (input.strategy === 'robustness' && !input.all_nodes)", ns = ns, many("target_nodes", "移除的节点")),
          shiny::conditionalPanel("input.strategy === 'random' || input.strategy === 'targeted'", ns = ns,
            shiny::numericInput(ns("fraction_step"), "移除比例步长", 0.1, min = 0.01, max = 0.99, step = 0.01),
            shiny::checkboxInput(ns("estimate_critical"), "估计最大连通分量临界点"),
            shiny::conditionalPanel("input.estimate_critical", ns = ns,
              shiny::numericInput(ns("critical_threshold"), "基线剩余比例", .5, min = 0, max = 1, step = .05))),
          shiny::conditionalPanel("input.strategy === 'random'", ns = ns,
            pair(shiny::numericInput(ns("bootstrap"), "重复次数", 10, min = 1, step = 1),
                 shiny::numericInput(ns("seed"), "随机种子", 123, min = 0, step = 1)),
            shiny::helpText("默认用 10 次重复预览。步长越小、重复次数越多，耗时越长。")),
          shiny::conditionalPanel(testing, ns = ns, removal_tests_ui(ns)),
          shiny::conditionalPanel("!['group','robustness'].includes(input.strategy)", ns = ns,
            shiny::actionButton(ns("run_attack"), "模拟节点移除", class = "btn-primary w-100"))
        ),
        bslib::accordion_panel(
          "节点影响传播", value = "influence",
          shiny::selectInput(ns("influence_graph_id"), "网络对象", choices = character()),
          many("influence_source", "源节点"),
          pair(shiny::numericInput(ns("influence_alpha"), "衰减 α", 0.5, min = 0.01, max = 0.99, step = 0.05),
               shiny::numericInput(ns("influence_delta"), "扰动量 δ", 1, step = 0.5)),
          shiny::checkboxInput(ns("influence_signed"), "保留边的正负号", TRUE),
          shiny::checkboxInput(ns("influence_drop_source"), "源节点影响值置零", TRUE),
          shiny::checkboxInput(ns("save_graph"), "另存带影响值的网络", FALSE),
          shiny::actionButton(ns("run_influence"), "计算影响传播", class = "btn-primary w-100")
        ),
        bslib::accordion_panel(
          "持续扰动 · Press", value = "press",
          shiny::radioButtons(ns("press_input_type"), "输入类型", c("网络" = "graph", "作用矩阵" = "matrix"), inline = TRUE),
          shiny::conditionalPanel("input.press_input_type === 'graph'", ns = ns,
            shiny::selectInput(ns("press_graph_id"), "网络对象", choices = character())),
          shiny::conditionalPanel("input.press_input_type === 'matrix'", ns = ns,
            shiny::selectInput(ns("press_matrix_id"), "作用矩阵", choices = character()),
            shiny::helpText("使用带行列名的方阵。行是响应节点，列是施加扰动的节点。")),
          shiny::numericInput(ns("press_self_regulation"), "自调节系数（留空自动估计）", value = "", step = 0.1),
          many("press_source", "持续扰动的节点（可选）"),
          shiny::helpText("选择多个节点时响应相加。留空仅计算净效应矩阵。"),
          shiny::actionButton(ns("run_press"), "估计持续扰动", class = "btn-primary w-100")
        )
      ),
      shiny::uiOutput(ns("cost")),
      shiny::conditionalPanel(paste0("!(", testing, ")"), ns = ns, shiny::textOutput(ns("status")))
    ),
    shiny::uiOutput(ns("placeholder")),
    shiny::conditionalPanel(testing, ns = ns, network_test_output(ns)),
    shiny::conditionalPanel(paste0("(input.attack_graph_id || input.press_matrix_id) && !(", testing, ")"), ns = ns,
      bslib::navset_card_tab(
        id = ns("results"), full_screen = TRUE,
        bslib::nav_panel("移除曲线", value = "attack",
          shiny::conditionalPanel("!output.has_curve", ns = ns,
            shiny::helpText("模拟节点移除后，可在八个指标间切换或叠加同一网络的历史曲线。")),
          shiny::conditionalPanel("output.has_curve", ns = ns,
            shiny::uiOutput(ns("attack_metrics")),
            bslib::layout_columns(col_widths = c(6, 6),
              shiny::selectInput(ns("curve_metric"), "曲线指标", choices = perturbation_curve_metrics()),
              shiny::selectInput(ns("compare_id"), "叠加历史曲线", c("仅本次" = ""))),
            shiny::uiOutput(ns("attack_insight")),
            shinycssloaders::withSpinner(shiny::plotOutput(ns("attack_plot"), height = "390px"), type = 6),
            shiny::div(shiny::downloadButton(ns("download_attack_plot"), "下载 PNG"),
                       shiny::downloadButton(ns("download_attack_pdf"), "下载 PDF"),
                       shiny::downloadButton(ns("download_curve"), "下载曲线 CSV")))),
        bslib::nav_panel("稳健性", value = "index",
          shiny::uiOutput(ns("index_insight")),
          DT::DTOutput(ns("robustness_index")),
          shiny::conditionalPanel("output.has_critical", ns = ns,
            shiny::tags$h4("临界点"), shiny::helpText("按已采样的移除比例估计。未达到阈值时请查看 status。"),
            DT::DTOutput(ns("critical_points"))),
          DT::DTOutput(ns("curve_data"))),
        bslib::nav_panel("节点影响", value = "influence",
          shiny::uiOutput(ns("influence_insight")),
          DT::DTOutput(ns("influence")),
          shiny::conditionalPanel("output.has_influence", ns = ns,
            shiny::downloadButton(ns("download_influence"), "下载 CSV"))),
        bslib::nav_panel("持续扰动", value = "press",
          shiny::uiOutput(ns("press_insight")),
          shiny::textOutput(ns("press_meta")),
          shiny::conditionalPanel("output.has_response", ns = ns,
            DT::DTOutput(ns("press_response")),
            shiny::downloadButton(ns("download_press_response"), "下载响应 CSV")),
          shiny::conditionalPanel("output.has_matrix", ns = ns,
            shiny::helpText("净效应矩阵预览前 20 行、前 20 列。行对应响应节点，列对应施加扰动的节点。"),
            DT::DTOutput(ns("press_matrix")),
            shiny::downloadButton(ns("download_press_matrix"), "下载完整净效应矩阵")))
      )
    )
  )
}

mod_perturbation_server <- function(id, registry) {
  shiny::moduleServer(id, function(input, output, session) {
    network_test_server(input, output, session, registry, removal = TRUE)
    attack <- shiny::reactiveVal(NULL)
    output$has_critical <- shiny::reactive(!is.null(attack()$critical))
    shiny::outputOptions(output, "has_critical", suspendWhenHidden = FALSE)
    output$critical_points <- DT::renderDT(dt_table(shiny::req(attack()$critical), digits = 4))
    attack_record <- shiny::reactiveVal(NULL)
    influence <- shiny::reactiveVal(NULL)
    press <- shiny::reactiveVal(NULL)
    influence_reading <- shiny::reactiveVal(NULL)
    press_reading <- shiny::reactiveVal(NULL)
    status <- shiny::reactiveVal("")
    keep_source <- analysis_selectors(input, session, registry,
      list(graph = c("attack_graph_id", "influence_graph_id", "press_graph_id"),
           "adjacency,matrix" = "press_matrix_id"))

    # Populate high-cardinality selectors only for the active analysis.
    # Server-side selectize avoids sending the entire vertex list to the UI.
    choices_for <- function(key, choices) {
      current <- shiny::isolate(input[[key]])
      shiny::updateSelectizeInput(session, key, choices = as.character(choices),
                                  selected = intersect(current %||% character(), choices), server = TRUE)
    }
    shiny::observeEvent(input$attack_graph_id, {
      attack(NULL)
      status("")
      item <- analysis_item(registry, input$attack_graph_id)
      attrs <- if (is.null(item)) character() else igraph::vertex_attr_names(item$data)
      preferred <- intersect(c("Modularity", "modularity3", "modularity2", "module"), attrs)
      shiny::updateSelectInput(session, "module_col", choices = union(preferred, attrs))
    }, ignoreNULL = FALSE, priority = 10)
    shiny::observeEvent(list(input$strategy, input$attack_graph_id, input$module_col), {
      item <- analysis_item(registry, input$attack_graph_id)
      if (is.null(item)) return()
      if (isTRUE(input$strategy %in% c("module", "group"))) {
        choices_for("target_modules", perturbation_module_values(item$data, input$module_col %||% "Modularity"))
      }
      if (isTRUE(input$strategy %in% c("manual", "robustness"))) choices_for("target_nodes", perturbation_node_names(item$data))
    })
    shiny::observeEvent(input$influence_graph_id, {
      influence(NULL)
      influence_reading(NULL)
      status("")
    }, ignoreNULL = FALSE, priority = 10)
    shiny::observeEvent(list(input$mode, input$influence_graph_id), {
      if (!identical(input$mode, "influence")) return()
      item <- analysis_item(registry, input$influence_graph_id)
      if (!is.null(item)) choices_for("influence_source", perturbation_node_names(item$data))
    })
    press_source_id <- shiny::reactive({
      if (identical(input$press_input_type, "matrix")) input$press_matrix_id else input$press_graph_id
    })
    shiny::observeEvent(press_source_id(), {
      press(NULL)
      press_reading(NULL)
      status("")
    }, ignoreNULL = FALSE, priority = 10)
    shiny::observeEvent(list(input$mode, press_source_id()), {
      if (!identical(input$mode, "press")) return()
      item <- analysis_item(registry, press_source_id())
      if (is.null(item)) return()
      choices_for("press_source", if (item$type == "graph") perturbation_node_names(item$data) else colnames(item$data))
    })
    shiny::observeEvent(input$mode, {
      if (length(input$mode)) bslib::nav_select("results", input$mode, session = session)
    })
    output$cost <- shiny::renderUI({
      if (!length(input$mode)) return(NULL)
      id <- switch(input$mode, influence = input$influence_graph_id,
                   press = press_source_id(), input$attack_graph_id)
      item <- analysis_item(registry, id)
      if (!is.null(item)) analysis_dense_note(if (item$type == "graph") igraph::vcount(item$data) else nrow(item$data))
    })
    output$placeholder <- shiny::renderUI({
      if (!shiny::isTruthy(input$attack_graph_id) && !shiny::isTruthy(input$press_matrix_id)) {
        ui_empty_state(icon = "diagram-3", title = "请选择网络或作用矩阵",
          hint = "可模拟移除节点、沿边传播影响，或从作用矩阵估计持续扰动的净效应。",
          action = workbench_link("Graph Builder", "前往构网"))
      }
    })
    output$has_curve <- function(...) !is.null(attack())
    output$has_influence <- function(...) !is.null(influence())
    output$has_response <- function(...) !is.null(press()) && nrow(press()$response) > 0
    output$has_matrix <- function(...) !is.null(press())
    for (key in c("has_curve", "has_influence", "has_response", "has_matrix")) {
      shiny::outputOptions(output, key, suspendWhenHidden = FALSE)
    }
    output$status <- shiny::renderText(status())

    save <- function(item, suffix, data, metric, params, type = "result") {
      name <- unique_registry_name(registry, paste0(item$name, "_", suffix))
      registry_add(registry, name, type, data, source = item$id, params = c(list(metric = metric), params))
    }
    shiny::observeEvent(input$run_attack, {
      attack(NULL)
      status("")
      item <- analysis_item(registry, input$attack_graph_id)
      if (is.null(item)) return(notify("请选择网络。", type = "warning"))
      strategy <- input$strategy %||% "random"
      params <- list(strategy = strategy, centrality = input$centrality %||% "degree",
                     target = switch(strategy, module = input$target_modules, manual = input$target_nodes, NULL),
                     module_col = input$module_col %||% "Modularity",
                     decreasing = input$decreasing %||% TRUE, fraction_step = input$fraction_step %||% 0.1,
                     bootstrap = input$bootstrap %||% 10, seed = input$seed %||% 123, plot = FALSE)
      if (strategy == "targeted") params$adaptive <- isTRUE(input$adaptive)
      if (strategy %in% c("random","targeted") && isTRUE(input$estimate_critical))
        params$critical_threshold <- input$critical_threshold
      result <- with_task_feedback(session, "节点移除", session$ns("run_attack"),
                                   safe_network_perturbation(item$data, params))
      if (!result$ok) return(analysis_error(status, result))
      label <- paste0("perturbation_", strategy)
      saved <- save(item, label, result$value$curve, "network_perturbation_curve", params)
      index <- save(item, paste0(label, "_robustness"), result$value$robustness_index, "network_perturbation_robustness", params)
      critical_id <- if (!is.null(result$value$critical))
        save(item, paste0(label, "_critical"), result$value$critical, "network_critical_point", params)$id
      attack_record(NULL)
      attack(list(critical_id = critical_id, critical = result$value$critical, id = saved$id, index_id = index$id, source = item$id, curve = result$value$curve, index = result$value$robustness_index,
                  network = item$name, n = igraph::vcount(item$data), directed = igraph::is_directed(item$data),
                  params = params))
      status(paste("已保存", saved$name))
      bslib::nav_select("results", "attack", session = session)
    })

    history <- shiny::reactive({
      latest <- attack()
      if (is.null(latest)) return(list())
      Filter(function(it) identical(it$type, "result") && identical(it$params$metric, "network_perturbation_curve") &&
               identical(it$source, latest$source) && !identical(it$id, latest$id), registry$items)
    })
    shiny::observe({
      runs <- history()
      choices <- stats::setNames(names(runs) %||% character(), vapply(runs, function(it) it$name, character(1)))
      selected <- shiny::isolate(input$compare_id)
      if (!length(selected) || !selected %in% choices) selected <- ""
      shiny::updateSelectInput(session, "compare_id", choices = c("仅本次" = "", choices), selected = selected)
    })
    comparison <- shiny::reactive({
      if (shiny::isTruthy(input$compare_id)) history()[[input$compare_id]]
    })
    curves <- shiny::reactive({
      latest <- shiny::req(attack())
      other <- comparison()
      metrics_attack_overlay(latest$curve, latest$id, other$data, other$id)
    })
    curve_metric <- shiny::reactive(input$curve_metric %||% "LCC_fraction")
    curve_result <- shiny::reactive(metrics_attack_plot(curves(), curve_metric()))
    curve_plot <- shiny::reactive({
      result <- curve_result()
      shiny::validate(shiny::need(result$ok, result$message %||% "无法绘制扰动曲线。"))
      result$value
    })
    output$attack_plot <- shiny::renderPlot(curve_plot())
    attack_reading <- shiny::reactive({
      if (!is.null(attack())) perturb_attack_insight(attack(), curve_metric(), comparison())
    })
    index_reading <- shiny::reactive({
      run <- attack()
      if (is.null(run)) return(NULL)
      x <- run$curve$fraction[run$curve$metric == "LCC_fraction"]
      area <- run$index$R_index[1]
      list(title = "稳健性积分", context = paste(run$network, perturb_strategy(run$params), sep = " · "),
        lead = if (is.finite(area)) {
          sprintf("移除比例从 %s 到 %s，共 %d 个采样点。最大连通分量占比曲线下的面积 R_index 为 %s。",
            insight_pct(min(x)), insight_pct(max(x)), length(x), insight_num(area, 5L))
        } else "最大连通分量占比曲线缺少有效值，无法解释 R_index。",
        note = "按实际区间做梯形积分。区间和步长一致时，面积越大表示整体保留的连通比例越高。")
    })
    output$attack_insight <- shiny::renderUI({
      if (!is.null(attack_reading())) do.call(analysis_insight, attack_reading())
    })
    output$index_insight <- shiny::renderUI({
      if (!is.null(index_reading())) do.call(analysis_insight, index_reading())
    })
    # Snapshot the actual display, even if the plot's tab is hidden. Changing
    # metric or overlay revises this one record without rerunning a simulation.
    shiny::observe({
      run <- attack()
      if (is.null(run)) return()
      other <- comparison()
      metric <- curve_metric()
      extras <- list(metric = metric, curve_id = run$id, comparison_id = other$id)
      previous <- shiny::isolate(attack_record())
      if (identical(previous$extras, extras)) return()
      inputs <- c(run$source, other$id)
      insights <- list(attack_reading(), index_reading())
      plot <- curve_result()
      plots <- if (plot$ok) list("节点移除曲线" = plot$value) else list()
      tb <- curves()
      tables <- list("稳健性积分" = run$index, "当前曲线指标" = tb[tb$metric == metric, , drop = FALSE])
      if (!is.null(run$critical)) tables[["临界点"]] <- run$critical
      if (is.null(previous)) {
        method <- paste0(perturb_strategy(run$params),
          if (run$params$strategy %in% c("random", "targeted")) paste0("，移除步长 ", insight_pct(run$params$fraction_step)),
          "，按最大连通分量占原网络节点数的比例做梯形积分。")
        id <- analysis_record(registry, "attack", "节点移除", inputs, c(curve = run$id, robustness = run$index_id, critical = run$critical_id),
                              run$params, method, insights = insights, tables = tables, plots = plots, extras = extras)
      } else {
        id <- analysis_update(registry, previous$id, inputs = inputs, insights = insights,
                              tables = tables, plots = plots, extras = extras)
      }
      attack_record(list(id = id, extras = extras))
    })
    output$attack_metrics <- shiny::renderUI({
      latest <- shiny::req(attack())
      analysis_summary(
        ggnv_value_box("本次 R_index", signif(latest$index$R_index[[1]], 4), icon = "shield-check"),
        ggnv_value_box("最大移除比例", scales::percent(max(latest$curve$fraction), accuracy = 0.1), icon = "bullseye"),
        ggnv_value_box("采样点数", length(unique(latest$curve$fraction)), icon = "graph-up")
      )
    })
    output$robustness_index <- DT::renderDT({
      shiny::validate(shiny::need(!is.null(attack()), "尚未模拟节点移除。"))
      dt_table(attack()$index, digits = 5)
    })
    output$curve_data <- DT::renderDT(dt_table(shiny::req(attack())$curve, digits = 5))

    shiny::observeEvent(input$run_influence, {
      influence(NULL)
      influence_reading(NULL)
      status("")
      item <- analysis_item(registry, input$influence_graph_id)
      if (is.null(item)) return(notify("请选择网络。", type = "warning"))
      params <- list(alpha = input$influence_alpha %||% 0.5, delta = input$influence_delta %||% 1,
                     signed = isTRUE(input$influence_signed), drop_source = isTRUE(input$influence_drop_source),
                     source = input$influence_source)
      result <- with_task_feedback(session, "节点影响传播", session$ns("run_influence"),
                                   safe_node_influence(item$data, input$influence_source, params))
      if (!result$ok) return(analysis_error(status, result))
      influence(result$value)
      influence_reading(perturb_response_insight(result$value, params, item$name))
      saved <- save(item, "node_influence", result$value, "node_influence", params)
      outputs <- c(influence = saved$id)
      if (isTRUE(input$save_graph)) {
        added <- save(item, "influence_graph", result$graph, "node_influence", params, "graph")
        outputs["graph"] <- added$id
        keep_source()
      }
      method <- sprintf("对 %s 施加 δ = %s 的扰动，按%s传播，设定衰减系数 α = %s。",
        perturb_labels(params$source), params$delta, if (params$signed) "原始符号权重" else "绝对权重", params$alpha)
      analysis_record(registry, "influence", "节点影响传播", item$id, outputs, params, method,
                      insights = list(influence_reading()), tables = list("节点影响值" = result$value))
      status(paste("已保存", saved$name))
      bslib::nav_select("results", "influence", session = session)
    })
    output$influence_insight <- shiny::renderUI({
      if (!is.null(influence_reading())) do.call(analysis_insight, influence_reading())
    })
    output$influence <- DT::renderDT({
      shiny::validate(shiny::need(!is.null(influence()), "选择源节点并计算影响传播。"))
      dt_table(influence(), digits = 5)
    })

    shiny::observeEvent(input$run_press, {
      press(NULL)
      press_reading(NULL)
      status("")
      item <- analysis_item(registry, press_source_id())
      if (is.null(item)) return(notify("请选择网络或作用矩阵。", type = "warning"))
      params <- list(self_regulation = input$press_self_regulation, source = input$press_source)
      is_graph <- identical(item$type, "graph")
      result <- with_task_feedback(session, "持续扰动", session$ns("run_press"),
        safe_press_perturbation(graph = if (is_graph) item$data, cor_mat = if (!is_graph) item$data, params = params))
      if (!result$ok) return(analysis_error(status, result))
      press(result$value)
      press_reading(perturb_press_insight(result$value, params, item$name))
      # Keep both the actual invocation (including automatic regulation)
      # and the numerical coefficient fitted for this particular input.
      fitted <- params
      fitted$self_regulation <- result$value$meta$self_regulation
      saved <- save(item, "press_net_effect", result$value$net_effect, "press_net_effect", fitted)
      outputs <- c(net_effect = saved$id)
      report_tables <- list("稳定性与自调节系数" = result$value$meta)
      if (nrow(result$value$response)) {
        response <- save(item, "press_response", result$value$response, "press_response", fitted)
        outputs["response"] <- response$id
        report_tables[["持续扰动响应"]] <- result$value$response
      }
      report_tables[["净效应矩阵（最多展示前 20 行和 20 列）"]] <- press_preview()
      method <- sprintf("以自调节系数 %s 构造作用矩阵 A，检查特征值实部并以 −A⁻¹ 计算净效应%s。",
        insight_num(fitted$self_regulation, 5L), if (length(params$source))
          paste0("，对 ", perturb_labels(params$source), " 的响应按列加总") else "")
      analysis_record(registry, "press", "持续扰动 Press", item$id, outputs, params, method,
        insights = list(press_reading()), tables = report_tables, extras = list(is_graph = is_graph))
      status(paste("已保存", saved$name))
      bslib::nav_select("results", "press", session = session)
    })
    output$press_insight <- shiny::renderUI({
      if (!is.null(press_reading())) do.call(analysis_insight, press_reading())
    })
    output$press_meta <- shiny::renderText({
      if (is.null(press())) return("选择网络或作用矩阵，计算持续扰动。")
      meta <- press()$meta
      sprintf("%s · 最大特征值实部 %.4g · 自调节系数 %.4g",
              if (isTRUE(meta$stable)) "动态稳定" else "系统不稳定，净效应估计不可靠",
              meta$eigen_real_max, meta$self_regulation)
    })
    output$press_response <- DT::renderDT({
      result <- shiny::req(press())
      shiny::req(nrow(result$response) > 0)
      dt_table(result$response, digits = 5)
    })
    press_preview <- shiny::reactive({
      mat <- shiny::req(press())$net_effect
      mat[seq_len(min(20, nrow(mat))), seq_len(min(21, ncol(mat))), drop = FALSE]
    })
    output$press_matrix <- DT::renderDT(dt_table(press_preview(), digits = 5))
    output$download_curve <- shiny::downloadHandler("ggnetview_perturbation_curve.csv", function(file) write_registry_table(curves(), file))
    output$download_attack_plot <- shiny::downloadHandler("ggnetview_perturbation_curve.png", function(file) write_plot_png(curve_plot(), file))
    output$download_attack_pdf <- shiny::downloadHandler("ggnetview_perturbation_curve.pdf", function(file) write_plot_pdf(curve_plot(), file))
    output$download_influence <- shiny::downloadHandler("ggnetview_node_influence.csv", function(file) write_registry_table(shiny::req(influence()), file))
    output$download_press_response <- shiny::downloadHandler("ggnetview_press_response.csv", function(file) write_registry_table(shiny::req(press())$response, file))
    output$download_press_matrix <- shiny::downloadHandler("ggnetview_press_net_effect.csv", function(file) write_registry_table(shiny::req(press())$net_effect, file))
  })
}
