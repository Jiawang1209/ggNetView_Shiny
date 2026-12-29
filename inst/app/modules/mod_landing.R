preview_layouts <- c("ForceAtlas2" = "forceatlas2", "中心模块环" = "circular_modules_centered",
                     "分组分列" = "multipartite_linear", "核心–边缘" = "core_periphery",
                     "同心圆" = "gephi", "圆盘堆积" = "pack",
                     "WGCNA" = "WGCNA", "模块聚类" = "circlepack", "力导向 FR" = "fr",
                     "环形模块" = "circular_modules_gephi_layout", "星形" = "star", "花瓣" = "petal",
                     "环形" = "circle_outline", "心形" = "heart_centered", "多重环" = "multirings")

preview_colors <- c("#7055E5", "#0FB89B", "#FA9840", "#F35E85", "#398BEA",
                    "#79BD46", "#BD55D4", "#21B8DC", "#C3865A", "#8694AA")
preview_groups <- function(graph) {
  m <- as.character(igraph::vertex_attr(graph, "Modularity") %||% rep("未分组", igraph::vcount(graph)))
  m[is.na(m) | !nzchar(m)] <- "未分组"
  m
}

preview_palette <- function(m, logo = TRUE) {
  keys <- names(sort(table(m), decreasing = TRUE))
  # Shared by every canvas, the module legend and the drawing page.
  swatches <- if (logo) c(unname(app_module_palette()), "#7FB68B", "#AE017E",
    "#6763AB", "#22796B", "#B0663C", "#2379A5", "#A3536A", "#72853E") else preview_colors
  cols <- rep(swatches, length.out = length(keys))
  if ("Others" %in% keys) cols[keys == "Others"] <- "#919BAD"
  stats::setNames(cols, keys)
}

preview_payload <- function(g, positions, layout) {
  n <- igraph::vcount(g)
  m <- preview_groups(g)
  colors <- preview_palette(m)
  edges <- igraph::as_edgelist(g, names = FALSE)
  list(layout = layout, xy = round(positions, 5), edges = edges - 1L,
       id = I(as.character(igraph::vertex_attr(g, "name") %||% seq_len(n))),
       degree = I(as.integer(igraph::degree(g))), group = I(m),
       colors = I(unname(colors[m])), directed = igraph::is_directed(g))
}

preview_positions <- function(g, layout, separate = FALSE) {
  # A pie builder returns component values only, without the module columns
  # used by the standard layouts. Use a separate graph for display geometry.
  if (!"Modularity" %in% igraph::vertex_attr_names(g)) {
    original_names <- igraph::vertex_attr(g, "name")
    g <- ggNetView::build_graph_from_igraph(g, use_existing_modules = FALSE)
  } else original_names <- igraph::vertex_attr(g, "name")
  # A canvas consumes coordinates, not a grid device. Use the fixed-span
  # option for this overview only. The editor can then redraw at any size.
  result <- ggNetView::ggNetView(g, layout = layout, layout_module = "order", seed = 1115,
    node_size = if ("Degree" %in% igraph::vertex_attr_names(g)) "Degree" else 3,
    node_size_range = c(1, 6), node_stroke = 0.2, prevent_overlap = separate,
    overlap_span_mm = if (separate) 110, show_edges = FALSE, return_layout = TRUE)
  df <- result$layout_data$graph_ly_final
  index <- match(original_names, df$name)
  if (length(index) != igraph::vcount(g) || anyNA(index) || anyDuplicated(index) ||
      !all(c("x", "y") %in% names(df))) stop("该网络没有可用的预览坐标。")
  pos <- as.matrix(df[index, c("x", "y")])
  if (!all(is.finite(pos))) stop("坐标包含非有限值。")
  unname(pos)
}

mod_landing_ui <- function(id) {
  ns <- NS(id)
  tool <- function(action, icon, title) {
    tags$button(type = "button", class = "wb-icon", `data-action` = action,
                title = title, `aria-label` = title, wb_icon(icon))
  }
  div(class = "workbench",
    div(class = "preview-grid",
      tags$section(class = "wb-card network-view",
        div(class = "network-head",
          div(class = "network-picker", selectInput(ns("graph_id"), NULL, choices = "微生物共现网络" , selectize = FALSE)),
          uiOutput(ns("tag"), inline = TRUE),
          div(class = "network-actions",
            div(class = "preview-spacing", title = "画布按 110 mm 长轴估算间距，正式绘图可按输出尺寸自动调整",
                bslib::input_switch(ns("separate"), "节点避让", value = TRUE)),
            tool("search", "search", "搜索节点"), tool("expand", "arrows-fullscreen", "展开网络"),
            actionButton(ns("edit"), "编辑绘图", icon = wb_icon("sliders2"), class = "wb-secondary")
          )
        ),
        div(class = "network-stage",
          tags$canvas(id = ns("canvas"), tabindex = "0", `aria-label` = "网络预览，可拖动画布、缩放或点击节点"),
          div(class = "network-search", hidden = NA,
              tags$input(type = "search", placeholder = "输入节点名称，回车定位", `aria-label` = "节点名称")),
          div(class = "network-message", role = "status", "正在载入网络…"),
          div(class = "node-tip", hidden = NA),
          div(class = "zoom-tools", tool("plus", "plus-lg", "放大"), tool("minus", "dash-lg", "缩小"),
              tool("reset", "bounding-box", "恢复视图")),
          div(class = "network-info", tags$span(class = "layout-name"), tags$span(class = "zoom-value"))
        ),
        div(class = "network-foot",
          tags$span(class = "preview-help", wb_icon("mouse"), "拖动平移，滚轮缩放，点击节点查看邻居"),
          workbench_link("Graph Explorer", tagList("查看子图", wb_icon("arrow-right")))
        )
      ),
      div(class = "network-inspector", uiOutput(ns("inspector")))
    ),
    tags$section(class = "wb-card layout-gallery",
      div(class = "section-head", tags$h2("布局画廊"),
        tags$span(class = "gallery-note", "选择布局预览当前网络"),
        div(class = "gallery-actions",
            workbench_link("Visual Lab", paste0("全部 ", length(unlist(visual_lab_layout_choices())), " 种布局")),
            tool("prev", "chevron-left", "上一组"), tool("next", "chevron-right", "下一组"))),
      div(class = "layout-list",
        lapply(seq_along(preview_layouts), function(i) {
          tags$button(type = "button", class = "layout-tile",
            `data-layout` = preview_layouts[[i]], title = paste("示例缩略图", preview_layouts[[i]]),
            tags$canvas(width = 240, height = 200, `aria-hidden` = "true"),
            tags$span(names(preview_layouts)[i]))
        })
      )
    )
  )
}

mod_landing_server <- function(id, registry) {
  moduleServer(id, function(input, output, session) {
    selected <- reactiveVal(NULL)
    is_demo <- reactive({
      item <- req(selected())
      identical(item$id, registry$demo_id) && identical(item$created_at, session$userData$demo_created)
    })
    layout <- reactiveVal(preview_layouts[[1L]])
    cache <- new.env(parent = emptyenv())
    observe({
      graphs <- registry_list(registry, "graph")
      current <- registry$active_graph
      if (!length(current) || !current %in% graphs$id) current <- graphs$id[1]
      choices <- setNames(graphs$id, graphs$name)
      updateSelectInput(session, "graph_id", choices = choices, selected = current)
      selected(registry_get(registry, current))
    })
    observeEvent(input$graph_id, {
      if (identical(registry_get(registry, input$graph_id)$type, "graph")) registry$active_graph <- input$graph_id
    }, ignoreInit = TRUE)
    observeEvent(input$layout, {
      req(input$layout %in% preview_layouts)
      layout(input$layout)
    })
    observeEvent(input$edit, {
      req(selected())
      registry$visual_request <- list(id = selected()$id, layout = layout(),
                                      separate = isTRUE(input$separate), click = input$edit)
      bslib::nav_select("main_nav", "Visual Lab", session = session$rootScope())
    })
    output$tag <- renderUI({
      req(selected())
      if (is_demo())
        tags$span(class = "demo-tag", title = "otu_tab 丰度前 650 个 ASV · Pearson |r| ≥ 0.78 · BH 校正 p < 0.05 · 最大连通分量", "示例数据")
    })
    output$inspector <- renderUI({
      item <- req(selected())
      g <- item$data
      stat <- function(label, value) div(tags$span(label), tags$strong(value))
      groups <- preview_groups(g)
      counts <- sort(table(groups), decreasing = TRUE)
      colors <- preview_palette(groups)
      n <- igraph::vcount(g)
      tagList(
        tags$section(class = "wb-card network-stats",
          div(class = "section-head", tags$h2("网络概览"),
              workbench_link("Topology", tagList("拓扑分析 ", wb_icon("arrow-up-right")))),
          div(class = "metric-grid", stat("节点数", format(n, big.mark = ",")),
              stat("连边数", format(igraph::ecount(g), big.mark = ",")),
              stat("平均度", if (n) sprintf("%.2f", mean(igraph::degree(g))) else "—"),
              stat("网络密度", if (n > 1) sprintf("%.4f", igraph::edge_density(g)) else "—"))
        ),
        tags$section(class = "wb-card module-stats",
          div(class = "section-head", tags$h2("模块分布"), tags$span(class = "count", length(counts), " 组")),
          div(class = "module-bars",
            lapply(names(counts), function(k) {
              tags$button(type = "button", `data-group` = k, title = paste0("高亮 ", k, " · ", round(100 * counts[[k]] / n, 1), "%"),
                tags$span(class = "module-label", if (grepl("^[0-9]+$", k)) paste("模块", k) else k),
                tags$span(class = "bar-track", tags$i(style = sprintf("background:%s;width:%.2f%%", colors[k], 100 * counts[[k]] / max(counts)))),
                tags$span(class = "module-total", counts[[k]]))
            })
          ),
          div(class = "module-hint", "点击高亮或取消，滚动查看更多模块")
        )
      )
    })
    observeEvent(selected(), {
      cache$positions <- list()
    }, priority = 50)
    observe({
      req(identical(session$rootScope()$input$main_nav, "Introduction"))
      item <- req(selected())
      key <- layout()
      g <- item$data
      send <- function(data) session$sendCustomMessage("network-preview", data)
      if (!igraph::vcount(g)) return(send(list(message = "网络中没有节点，请调整构网参数。")))
      if (igraph::vcount(g) > 3000 || igraph::ecount(g) > 30000) {
        return(send(list(message = "当前网络超过交互预览范围（3,000 个节点或 30,000 条边）。可在子图与模块中提取子图，或进入网络绘图。")))
      }
      tryCatch({
        separate <- isTRUE(input$separate)
        variant <- if (separate) "separated" else "positions"
        slot <- paste(key, variant)
        pos <- if (is_demo()) workbench_demo[[variant]][[key]] else cache$positions[[slot]]
        if (is.null(pos)) {
          pos <- preview_positions(g, key, separate)
          cache$positions[[slot]] <- pos
        }
        send(preview_payload(g, pos, key))
      }, error = function(e) send(list(message = paste("此布局暂不可用，请切换布局。", conditionMessage(e)))))
    })
    session$sendCustomMessage("network-thumbnails", list(
      network = preview_payload(workbench_demo$graph, workbench_demo$positions[[1]], preview_layouts[[1]]),
      positions = lapply(workbench_demo$positions, round, digits = 4)
    ))
  })
}
