graph_nodes_table <- function(graph) {
  if (!inherits(graph, "igraph")) {
    return(data.frame())
  }

  nodes <- tryCatch(
    igraph::as_data_frame(graph, what = "vertices"),
    error = function(e) data.frame()
  )

  if (nrow(nodes) == 0L && igraph::vcount(graph) > 0L) {
    node_names <- igraph::vertex_attr(graph, "name")
    if (is.null(node_names)) {
      node_names <- as.character(seq_len(igraph::vcount(graph)))
    }
    nodes <- data.frame(name = node_names, stringsAsFactors = FALSE)
  }

  nodes
}

graph_edges_table <- function(graph) {
  if (!inherits(graph, "igraph")) {
    return(data.frame())
  }

  edges <- tryCatch(
    igraph::as_data_frame(graph, what = "edges"),
    error = function(e) data.frame()
  )

  if (nrow(edges) == 0L) {
    edges <- data.frame(from = character(), to = character(), stringsAsFactors = FALSE)
  }

  edges
}

# This preview counts edges once, never builds an adjacency matrix, and
# skips materializing the endpoint list altogether for large graphs.
explorer_module_interpretation <- function(item, edge_limit = 250000L) {
  graph <- item$data
  n <- igraph::vcount(graph)
  m <- igraph::ecount(graph)
  labels <- as.character(graph_module_values(graph))
  valid <- !is.na(labels) & nzchar(trimws(labels)) & labels != "Others"
  if (!any(valid)) {
    return(list(title = "模块分布", context = item$name,
      lead = if (!n) "网络中没有节点，无法比较模块。" else "缺少独立模块标签，无法区分模块内外的连接。",
      note = "可在「编辑模块」中按节点属性重新分组。"))
  }
  groups <- unique(labels[valid])
  membership <- match(labels, groups)
  count <- tabulate(membership, nbins = length(groups))
  largest <- which(count == max(count))
  lead <- if (length(groups) == 1L) {
    sprintf("只有一个独立模块标签 %s，覆盖全网 %s 的节点。", groups[1L], insight_pct(count[1L] / n))
  } else if (length(largest) == 1L) {
    sprintf("模块 %s 的节点数最多，包含 %d 个节点，占全网的 %s。",
            groups[largest], count[largest], insight_pct(count[largest] / n))
  } else {
    sprintf("%d 个模块并列最大，每个包含 %d 个节点，各占全网的 %s。",
            length(largest), max(count), insight_pct(max(count) / n))
  }
  if (length(groups) > 3L) {
    top <- sort(count, decreasing = TRUE)[1:3]
    lead <- paste0(lead, sprintf("规模前三的模块合计占 %s。", insight_pct(sum(top) / n)))
  }
  details <- character()
  parent <- item$params$parent_counts
  if (length(parent) && isTRUE(parent$nodes > 0L)) {
    details["子图保留"] <- sprintf("保留原网络 %s 的节点%s。", insight_pct(n / parent$nodes),
      if (isTRUE(parent$edges > 0L)) paste0("和 ", insight_pct(m / parent$edges), " 的边") else "")
  }
  note <- if (!all(valid)) sprintf("有 %d 个节点标签缺失或归入 Others，不参与模块排名和跨模块比较。", sum(!valid))
  if (m > edge_limit) {
    details["跨模块连接"] <- "为避免大网络自动扫描全部连边，当前仅比较模块规模。"
  } else if (!m) {
    details["跨模块连接"] <- "当前网络没有边。"
  } else {
    endpoints <- igraph::as_edgelist(graph, names = FALSE)
    a <- membership[endpoints[, 1L]]
    b <- membership[endpoints[, 2L]]
    known <- !is.na(a) & !is.na(b)
    cross <- known & a != b
    details["跨模块连接"] <- if (any(known)) {
      sprintf("两端均有独立模块标签的 %d 条边中，%d 条跨模块（%s），%d 条位于同一模块。",
              sum(known), sum(cross), insight_pct(sum(cross) / sum(known)), sum(known) - sum(cross))
    } else "没有两端均有独立模块标签的边，无法比较。"
    if (any(cross)) {
      a <- a[cross]
      b <- b[cross]
      directed <- igraph::is_directed(graph)
      if (!directed) {
        low <- pmin(a, b)
        b <- pmax(a, b)
        a <- low
      }
      # Pair integer module indices, not labels that may contain delimiters.
      key <- (a - 1) * length(groups) + b
      pair_counts <- tabulate(match(key, unique(key)))
      k <- which.max(pair_counts)
      first <- which(!duplicated(key))[k]
      ties <- sum(pair_counts == pair_counts[k])
      pair <- paste(groups[a[first]], if (directed) "→" else "与", groups[b[first]])
      details["模块间连边"] <- if (ties == 1L) {
        sprintf("%s 的连边最多，共 %d 条，占跨模块边的 %s。", pair, pair_counts[k],
                insight_pct(pair_counts[k] / sum(cross)))
      } else {
        sprintf("%d 组模块对并列最多，每组 %d 条，例如 %s。", ties, pair_counts[k], pair)
      }
    }
  }
  list(title = "模块规模与连接", context = item$name, lead = lead, details = details, note = note)
}

explorer_sample_interpretation <- function(item, matrix_item, params, stats, selected) {
  n <- igraph::vcount(item$data)
  m <- igraph::ecount(item$data)
  retained <- if (is.null(selected)) 0L else igraph::vcount(selected)
  edges <- if (is.null(selected)) 0L else igraph::ecount(selected)
  matched <- sum(igraph::vertex_attr(item$data, "name") %in% rownames(matrix_item$data))
  intersecting <- identical(params$combine, "intersect")
  rule <- if (intersecting) "交集" else "并集"
  lead <- if (retained) {
    sprintf("按%s保留原网络 %s 的节点（%d 个）%s。", rule, insight_pct(retained / n), retained,
      if (m) sprintf("和 %s 的边（%d 条）", insight_pct(edges / m), edges) else "，原网络没有边")
  } else if (intersecting && any(stats$Node > 0)) {
    "没有节点在全部所选样本中同时达到要求，交集为空。可查看各样本统计或改用并集。"
  } else "所选样本没有丰度超过阈值的网络节点。请核对阈值和丰度单位。"
  details <- c("入选条件" = sprintf("所选 %d 个样本中，%s丰度须大于 %s。矩阵覆盖原网络 %d 个节点（%s）。",
    nrow(stats), if (intersecting) "每个样本的" else "至少一个样本的", insight_num(params$min_abundance, 6L),
    matched, insight_pct(matched / n)))
  if (nrow(stats) > 1L) {
    bounds <- range(stats$Node)
    details["逐样本比较"] <- if (bounds[1L] == bounds[2L]) {
      sprintf("每个样本保留 %d 个节点，%s。", bounds[1L],
              if (retained == bounds[1L]) "入选节点完全相同" else "入选节点不完全相同")
    } else {
      sprintf("各样本分别保留 %d 至 %d 个节点，%d 个样本未保留节点。", bounds[1L], bounds[2L], sum(stats$Node == 0))
    }
    if (!intersecting && retained) {
      shared <- sum(igraph::vertex_attr(selected, "n_present_samples") == nrow(stats))
      details["共同节点"] <- sprintf("并集中有 %d 个节点在所有所选样本中均超过阈值，占并集的 %s。", shared, insight_pct(shared / retained))
    }
  }
  list(title = "样本子图保留情况", context = paste(item$name, matrix_item$name, sep = " · "),
       lead = lead, details = details,
       note = "子图沿用原网络中入选节点之间的边，未按样本重新估计相关性。")
}

mod_graph_explorer_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      title = "网络与子图", width = 330, open = list(desktop = "open", mobile = "always"),
      shiny::selectInput(ns("graph_id"), "网络对象", choices = character()),
      shiny::actionButton(ns("register_info"), "保存节点与边信息", class = "w-100"),
      bslib::accordion(
        open = "module",
        bslib::accordion_panel(
          "模块子图", value = "module",
          shiny::selectizeInput(ns("module"), "选择模块（可多选）", choices = character(), multiple = TRUE),
          shiny::actionButton(ns("register_module_subgraph"), "提取模块子图", class = "btn-primary w-100"),
          shiny::div(class = "wb-pair",
            shiny::selectInput(ns("full_layout"), "全图布局", c("gephi", "forceatlas2", position_layouts, "fr", "kk", "circle", "pack", "nicely")),
            shiny::selectInput(ns("sub_layout"), "放大区域布局",
                               c("保持原坐标" = "same", "gephi", "forceatlas2", position_layouts, "fr", "kk", "circle", "pack", "nicely"))),
          network_layout_controls(ns, "full_layout", "full_"),
          shiny::conditionalPanel("input.sub_layout !== 'same'", ns = ns,
            network_layout_controls(ns, "sub_layout", "sub_")),
          shiny::checkboxInput(ns("show_stats"), "显示节点与边统计", TRUE),
          shiny::checkboxInput(ns("outline"), "绘制模块轮廓", FALSE),
          shiny::actionButton(ns("render_magnified"), "绘制局部放大图", class = "w-100")
        ),
        bslib::accordion_panel(
          "按样本提取", value = "sample",
          shiny::selectInput(ns("matrix_id"), "丰度矩阵", choices = character()),
          shiny::selectizeInput(ns("sample_ids"), "样本（可多选）", choices = character(), multiple = TRUE),
          shiny::numericInput(ns("min_abundance"), "保留丰度大于此值的节点", value = 0, step = 0.001),
          shiny::selectInput(ns("combine"), "合并规则", c("任一样本出现 · 并集" = "union", "所有样本出现 · 交集" = "intersect")),
          shiny::actionButton(ns("register_sample_subgraph"), "提取样本子图", class = "btn-primary w-100")
        ),
        bslib::accordion_panel(
          "编辑模块", value = "edit",
          shiny::radioButtons(ns("edit_mode"), "编辑方式", c("重命名或合并模块" = "rename", "按节点属性重新分组" = "column")),
          shiny::conditionalPanel("input.edit_mode === 'rename'", ns = ns,
            shiny::selectizeInput(ns("edit_modules"), "原模块（多选将合并）", character(), multiple = TRUE),
            shiny::textInput(ns("new_name"), "新模块名称")),
          shiny::conditionalPanel("input.edit_mode === 'column'", ns = ns,
            shiny::selectInput(ns("module_column"), "分组属性", character())),
          shiny::textInput(ns("module_order"), "模块顺序（可选）", placeholder = "用英文逗号分隔新模块名称"),
          shiny::helpText("未列出的模块自动排在后面。保存为新网络，保留原始网络。"),
          shiny::actionButton(ns("edit_graph"), "另存新网络", class = "btn-primary w-100")
        )
      ),
      shiny::textOutput(ns("status")),
      workbench_link("Visual Lab", "前往绘图")
    ),
    shiny::uiOutput(ns("placeholder")),
    shiny::conditionalPanel("input.graph_id", ns = ns,
      shiny::uiOutput(ns("metrics")),
      shiny::uiOutput(ns("insight")),
      bslib::navset_card_tab(
        id = ns("results"), full_screen = TRUE,
        bslib::nav_panel("节点", value = "nodes", DT::DTOutput(ns("nodes"))),
        bslib::nav_panel("边", value = "edges", DT::DTOutput(ns("edges"))),
        bslib::nav_panel("模块分布", value = "modules", DT::DTOutput(ns("module_stats"))),
        bslib::nav_panel("样本统计", value = "samples", DT::DTOutput(ns("sample_stats"))),
        bslib::nav_panel("局部放大", value = "zoom",
          shiny::plotOutput(ns("magnified"), height = "500px")),
        footer = shiny::textOutput(ns("summary"))
      )
    )
  )
}

mod_graph_explorer_server <- function(id, registry) {
  shiny::moduleServer(id, function(input, output, session) {
    status <- shiny::reactiveVal("")
    sample_record <- shiny::reactiveVal(NULL)
    magnified_plot <- shiny::reactiveVal(NULL)
    keep_source <- analysis_selectors(input, session, registry, list(graph = "graph_id", matrix = "matrix_id"))

    # Keep the active object stable on unrelated registry writes, but notice
    # a deletion or a workflow restore that replaces it under the same ID.
    watch_item <- function(key) {
      current <- shiny::reactiveVal(NULL)
      shiny::observe({
        item <- analysis_item(registry, input[[key]])
        old <- shiny::isolate(current())
        if (!identical(old$id, item$id) || !identical(old$created_at, item$created_at)) current(item)
      }, priority = 100)
      current
    }
    selected_graph <- watch_item("graph_id")
    selected_matrix <- watch_item("matrix_id")
    modules <- shiny::reactive(graph_module_choices(selected_graph()$data))
    module_interpretation <- shiny::reactive(explorer_module_interpretation(shiny::req(selected_graph())))
    shiny::observeEvent(selected_graph(), {
      magnified_plot(NULL)
      sample_record(NULL)
      status("")
      item <- selected_graph()
      choices <- modules()
      for (id in c("module", "edit_modules")) {
        shiny::updateSelectizeInput(session, id, choices = choices, selected = unname(head(choices, 1)), server = TRUE)
      }
      attrs <- if (is.null(item)) character() else igraph::vertex_attr_names(item$data)
      preferred <- setdiff(attrs, c("name", "Modularity", "modularity2", "modularity3", "modularity", "Degree", "Strength"))
      shiny::updateSelectInput(session, "module_column", choices = union(preferred, attrs))
    }, ignoreNULL = FALSE, priority = 80)

    shiny::observeEvent(selected_matrix(), {
      if (!is.null(sample_record())) status("")
      sample_record(NULL)
      samples <- colnames(selected_matrix()$data)
      shiny::updateSelectizeInput(session, "sample_ids", choices = samples %||% character(),
                                  selected = character(), server = TRUE)
    }, ignoreNULL = FALSE, priority = 80)
    shiny::observeEvent(list(input$sample_ids, input$min_abundance, input$combine), {
      if (!is.null(sample_record())) status("")
      sample_record(NULL)
    }, priority = 60)
    zoom_params <- shiny::reactive({
      full <- input$full_layout %||% "gephi"
      sub <- input$sub_layout %||% "same"
      outline <- list(module_outline = isTRUE(input$outline))
      list(full_layout = full, sub_layout = sub, sub_title = "Subgraph", show_stats = isTRUE(input$show_stats),
           full_args = c(outline, if (full %in% position_layouts) list(layout_module = position_mode(input, full, "full_")),
                         network_layout_params(input, full, "full_")),
           sub_args = if (sub == "same") outline else c(outline, if (sub %in% position_layouts) list(layout_module = position_mode(input, sub, "sub_")),
                         network_layout_params(input, sub, "sub_")))
    })
    shiny::observeEvent(list(input$module, try(zoom_params(), silent = TRUE)), {
      if (!is.null(magnified_plot())) status("")
      magnified_plot(NULL)
    }, priority = 60)

    register <- function(item, suffix, type, data, params, source = item$id) {
      if (params$action %in% c("get_subgraph", "get_sample_subgraph")) {
        params$parent_counts <- list(nodes = igraph::vcount(item$data), edges = igraph::ecount(item$data))
      }
      saved <- registry_add(registry, unique_registry_name(registry, paste0(item$name, suffix)),
                            type = type, data = data, source = source, params = params)
      if (type == "graph" && identical(params$action, "get_sample_subgraph")) keep_source()
      status(paste("已保存", saved$name))
      notify(status())
      saved
    }

    shiny::observeEvent(input$register_info, {
      item <- shiny::req(selected_graph())
      result <- safe_graph_info(item$data)
      if (!result$ok) return(analysis_error(status, result))
      saved <- register(item, "_info", "result", result$value, list(action = "get_info_from_graph"))
      analysis_record(registry, kind = "graph_info", title = "节点与边信息",
        inputs = item$id, outputs = c(graph_info = saved$id), params = list(),
        method = "使用 get_info_from_graph() 提取节点属性和边表，并用节点名称标识边的两端。",
        insights = list(module_interpretation()),
        tables = list("节点属性" = result$value$node_info, "边信息" = result$value$edge_info))
    })

    shiny::observeEvent(input$edit_graph, {
      item <- shiny::req(selected_graph())
      by_column <- identical(input$edit_mode, "column")
      order <- trimws(strsplit(input$module_order %||% "", ",", fixed = TRUE)[[1]])
      params <- list(modules = if (!by_column) input$edit_modules,
                     new_name = if (!by_column) input$new_name,
                     column = if (by_column) input$module_column,
                     levels = if (any(nzchar(order))) unique(order[nzchar(order)]))
      result <- do.call(safe_module_edit, c(list(graph = item$data), params))
      if (!result$ok) return(analysis_error(status, result))
      action <- if (by_column) "update_graph_modules2" else "update_graph_modules"
      saved <- register(item, "_regrouped", "graph", result$value, c(list(action = action), params))
      before <- as.character(graph_module_values(item$data))
      after <- as.character(graph_module_values(saved$data))
      counts <- sort(table(after[!is.na(after) & nzchar(after)]), decreasing = TRUE)
      insight <- list(title = "模块标签变化", context = saved$name,
        lead = sprintf("非空模块标签从 %d 个变为 %d 个，%d 个节点没有模块标签。",
          length(unique(before[!is.na(before) & nzchar(before)])), length(counts), saved$summary$nodes - sum(counts)),
        note = "标签统计包含 Others。修改分组不会重新估计节点间的关联。")
      analysis_record(registry, kind = "edit_graph", title = if (by_column) "按节点属性分组" else "修改模块名称",
        inputs = item$id, outputs = c(graph_obj = saved$id), params = params,
        method = if (by_column) sprintf("使用 %s() 按节点属性 %s 分组。", action, params$column) else
          sprintf("使用 %s() 将 %d 个选中模块的标签改为 %s。", action, length(params$modules), trimws(params$new_name)),
        insights = list(insight),
        tables = list("分组后节点分布" = data.frame(模块标签 = names(counts), 节点数 = as.integer(counts))))
    })

    shiny::observeEvent(input$register_module_subgraph, {
      item <- shiny::req(selected_graph())
      if (!length(input$module)) return(notify("请至少选择一个模块。", type = "warning"))
      result <- with_task_feedback(session, "模块子图", session$ns("register_module_subgraph"),
        safe_module_subgraph(item$data, select_module = input$module))
      if (!result$ok) return(analysis_error(status, result))
      graph <- subgraph_selected_graph(result$value)
      if (is.null(graph)) return(notify("所选模块没有返回子图。", type = "warning"))
      suffix <- paste0("_module_", paste(head(input$module, 3), collapse = "_"))
      params <- list(select_module = input$module)
      saved <- register(item, suffix, "graph", graph, c(list(action = "get_subgraph"), params))
      stats <- subgraph_stat_table(result$value, "stat_module")
      stats <- stats[stats$Module %in% params$select_module, , drop = FALSE]
      insight <- list(title = "模块子图保留情况", context = saved$name,
        lead = sprintf("所选 %d 个模块包含 %d 个节点，占原网络的 %s。子图中保留了 %d 条边%s。",
          nrow(stats), saved$summary$nodes, insight_pct(saved$summary$nodes / item$summary$nodes),
          saved$summary$edges, if (item$summary$edges) {
            paste0("，占原网络的 ", insight_pct(saved$summary$edges / item$summary$edges))
          } else ""),
        note = "子图保留两端都在所选模块内的边，包括所选模块之间的边。")
      analysis_record(registry, kind = "module_graph", title = "模块子图", inputs = item$id,
        outputs = c(graph_obj = saved$id), params = params,
        method = "使用 get_subgraph() 按模块标签选择节点并提取诱导子图。",
        insights = list(insight), tables = list("所选模块节点数" = stats))
      bslib::nav_select("results", "modules", session = session)
    })

    shiny::observeEvent(input$render_magnified, {
      item <- shiny::req(selected_graph())
      magnified_plot(NULL)
      if (!length(input$module)) return(notify("请至少选择一个模块。", type = "warning"))
      params <- tryCatch(zoom_params(), error = identity)
      if (inherits(params, "error")) return(notify(conditionMessage(params), type = "error"))
      result <- with_task_feedback(session, "局部放大图", session$ns("render_magnified"),
        safe_magnified_subgraph(normalize_graph_modularity_factor(coerce_tbl_graph(item$data)),
                                select_module = input$module, params = params))
      if (!result$ok) return(analysis_error(status, result))
      magnified_plot(result$value)
      params <- c(list(select_module = input$module), params)
      saved <- register(item, paste0("_magnified_", paste(head(input$module, 3), collapse = "_")), "plot", result$value,
                        c(list(action = "ggnetview_subgraph"), params))
      selected <- sum(as.character(graph_module_values(item$data)) %in% input$module)
      insight <- list(title = "放大范围", context = item$name,
        lead = sprintf("所选 %d 个模块共包含 %d 个节点，占全网的 %s。", length(input$module),
                       selected, insight_pct(selected / item$summary$nodes)),
        details = c("布局" = if (params$sub_layout == "same") "放大图保持全图坐标。" else
          sprintf("放大区域按 %s 重新布局，节点相对位置可能变化。", params$sub_layout)))
      analysis_record(registry, kind = "magnify", title = "模块局部放大图", inputs = item$id,
        outputs = c(plot = saved$id), params = params,
        method = sprintf("使用 ggnetview_subgraph() 在 %s 全图布局旁展示所选模块。", params$full_layout),
        insights = list(insight), plots = list("模块局部放大" = result$value))
      bslib::nav_select("results", "zoom", session = session)
    })

    shiny::observeEvent(input$register_sample_subgraph, {
      item <- shiny::req(selected_graph())
      matrix_item <- selected_matrix()
      sample_record(NULL)
      status("")
      if (is.null(matrix_item) || !length(input$sample_ids)) {
        return(notify("请选择丰度矩阵及至少一个样本。", type = "warning"))
      }
      params <- list(select_sample = input$sample_ids, min_abundance = input$min_abundance, combine = input$combine)
      result <- with_task_feedback(session, "样本子图", session$ns("register_sample_subgraph"),
        do.call(safe_sample_subgraph, c(list(graph = item$data, matrix = matrix_item$data, selected_only = TRUE), params)))
      if (!result$ok) return(analysis_error(status, result))
      stats <- subgraph_stat_table(result$value, "stat_sample")
      graph <- subgraph_selected_graph(result$value)
      sample_record(list(stats = stats, insight = explorer_sample_interpretation(item, matrix_item, params, stats, graph)))
      bslib::nav_select("results", "samples", session = session)
      if (is.null(graph)) return(analysis_error(status, app_failure("所选样本没有符合条件的节点，请调整阈值或合并规则。")))
      saved <- register(item, paste0("_samples_", paste(head(input$sample_ids, 3), collapse = "_")), "graph", graph,
                        c(list(action = "get_sample_subgraph"), params), paste(item$id, matrix_item$id, sep = ","))
      analysis_record(registry, kind = "sample_graph", title = "样本子图", inputs = c(item$id, matrix_item$id),
        outputs = c(graph_obj = saved$id), params = c(params, list(selected_only = TRUE)),
        method = sprintf("使用 get_sample_subgraph() 取丰度超过阈值的节点%s，提取诱导子图。",
                         if (params$combine == "intersect") "交集" else "并集"),
        insights = list(sample_record()$insight), tables = list("逐样本节点与边" = stats))
    })

    output$placeholder <- shiny::renderUI({
      if (is.null(selected_graph())) analysis_graph_prompt()
    })
    output$insight <- shiny::renderUI({
      if (is.null(selected_graph())) return(NULL)
      if (identical(input$results, "samples")) {
        if (is.null(sample_record())) return(NULL)
        return(do.call(analysis_insight, sample_record()$insight))
      }
      do.call(analysis_insight, module_interpretation())
    })
    output$metrics <- shiny::renderUI({
      graph <- shiny::req(selected_graph())$data
      density <- igraph::edge_density(graph)
      analysis_summary(
        ggnv_value_box("节点", igraph::vcount(graph), icon = "diagram-3"),
        ggnv_value_box("边", igraph::ecount(graph), icon = "share"),
        ggnv_value_box("模块", length(modules()), icon = "grid-3x3-gap"),
        ggnv_value_box("密度", if (is.finite(density)) signif(density, 3) else "—", icon = "bounding-box")
      )
    })
    output$summary <- shiny::renderText({
      item <- shiny::req(selected_graph())
      paste(item$name, if (igraph::is_directed(item$data)) "有向网络" else "无向网络", sep = "  ·  ")
    })
    output$nodes <- DT::renderDT({
      tb <- graph_nodes_table(shiny::req(selected_graph())$data)
      first <- intersect(c("name", "Modularity", "Degree", "Strength", "matrix_source"), names(tb))
      dt_table(tb[union(first, names(tb))])
    })
    output$edges <- DT::renderDT({
      dt_table(graph_edges_table(shiny::req(selected_graph())$data), digits = 6)
    })
    output$module_stats <- DT::renderDT({
      graph <- shiny::req(selected_graph())$data
      shiny::validate(shiny::need(length(modules()) > 0, "当前网络未设置模块，可按节点属性重新分组。"))
      n <- table(factor(graph_module_values(graph), levels = unname(modules())))
      dt_table(data.frame(模块 = names(n), 节点数 = as.integer(n),
                          节点占比 = scales::percent(as.integer(n) / igraph::vcount(graph), accuracy = 0.1)), digits = 0)
    })
    output$sample_stats <- DT::renderDT({
      stats <- sample_record()$stats
      shiny::validate(shiny::need(isTRUE(nrow(stats) > 0), "按当前条件提取样本子图后可以查看各样本统计。"))
      dt_table(stats)
    })
    output$magnified <- shiny::renderPlot({
      shiny::validate(shiny::need(!is.null(magnified_plot()), "选择模块并点击「绘制局部放大图」。"))
      chart <- magnified_plot()
      width <- session$clientData[[paste0("output_", session$ns("magnified"), "_width")]] %||% Inf
      if (width < 720 && inherits(chart, "patchwork") && length(chart) == 3L) {
        # Stack both original ggNetView panels for phones. Do not rebuild
        # layouts on resize or shrink the two plots into illegible thumbnails.
        compact <- ggplot2::theme(legend.position = "none", plot.title = ggplot2::element_text(size = 11),
                                  plot.subtitle = ggplot2::element_text(size = 9))
        chart <- patchwork::wrap_plots(chart[[1]] + compact, chart[[3]] + compact, ncol = 1)
      }
      chart
    }, execOnResize = TRUE)
    output$status <- shiny::renderText(status())
  })
}
