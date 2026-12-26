visual_lab_layout_choices <- function() {
  list(
    "General" = c(
      "circlepack", "pack", "nicely", "nicely1", "fr", "fr1", "fr2", "kk", "gephi", "stress", "lgl", "randomly"
    ),
    "Geometric" = c(
      "circle", "circle_outline", "grid", "diamond", "diamond_outline", "rectangle",
      "rectangle_outline", "square", "square2", "square_outline", "star",
      "star_concentric", "petal", "petal2", "heart_centered", "rightiso_layers"
    ),
    "Circular modules" = c(
      "circular_modules_grid_layout",
      "circular_modules_equal_grid_layout",
      "circular_modules_gephi_layout",
      "circular_modules_equal_gephi_layout",
      "circular_modules_petal_layout",
      "circular_modules_equal_petal_layout",
      "circular_modules_petal2_layout",
      "circular_modules_equal_petal2_layout",
      "circular_modules_square_layout",
      "circular_modules_equal_square_layout",
      "circular_modules_square2_layout",
      "circular_modules_equal_square2_layout",
      "circular_modules_star_layout",
      "circular_modules_equal_star_layout",
      "circular_modules_star_concentric_layout",
      "circular_modules_equal_star_concentric_layout",
      "circular_modules_diamond_layout",
      "circular_modules_equal_diamond_layout",
      "circular_modules_heart_centered_layout",
      "circular_modules_equal_heart_centered_layout",
      "consensus_module_gephi",
      "consensus_module_equal_gephi"
    ),
    "Multipartite" = c(
      "bipartite_layout",
      "bipartite_gephi_layout",
      "tripartite_layout",
      "tripartite_gephi_layout",
      "tripartite_equal_gephi_layout",
      "cross_quadripartite_gephi_layout",
      "cross_quadripartite_equal_gephi_layout",
      "quadripartite_gephi_layout",
      "quadripartite_equal_gephi_layout",
      "pentapartite_gephi_layout",
      "pentapartite_equal_gephi_layout"
    ),
    "Special" = c("WGCNA", "dendrogram", "multirings")
  )
}

visual_layout_smoke_cases <- function(choices = visual_lab_layout_choices()) {
  layouts <- unlist(choices, use.names = FALSE)
  family <- rep(names(choices), lengths(choices))
  module <- ifelse(
    family %in% c("Circular modules", "Multipartite", "Special"),
    "order",
    "adjacent"
  )
  graph_name <- rep("gallery_matrix_graph", length(layouts))
  graph_name[grepl("tripartite", layouts)] <- "gallery_tripartite_graph"
  graph_name[grepl("quadripartite", layouts)] <- "gallery_quadripartite_graph"
  graph_name[grepl("pentapartite", layouts)] <- "gallery_pentapartite_graph"
  graph_name[layouts == "dendrogram"] <- "gallery_directed_tree_graph"

  data.frame(
    family = family,
    layout = layouts,
    module = module,
    graph_name = graph_name,
    stringsAsFactors = FALSE
  )
}

visual_lab_plot_dimension <- function(value, default, min = 1, max = 30) {
  value <- suppressWarnings(as.numeric(value))
  if (length(value) != 1L || !is.finite(value) || value <= 0) return(default)
  min(max(value, min), max)
}

visual_lab_params <- function(input, graph) {
  v <- igraph::vertex_attr_names(graph)
  e <- igraph::edge_attr_names(graph)
  field <- function(value, choices, fallback) {
    if (length(value) == 1 && value %in% choices) value else fallback
  }
  color <- function(value) {
    tryCatch(grDevices::col2rgb(value), error = function(e) stop("无法识别颜色 ", value, call. = FALSE))
    value
  }
  layout <- input$layout %||% "circlepack"
  grouping <- field(input$group_by, c(v, "pie"), "Modularity")
  fill <- field(input$node_fill, v, "Modularity")
  size <- field(input$node_size, v, input$fixed_size %||% 3)
  range <- c(input$point_size_min %||% 1, input$point_size_max %||% 6)
  if (any(!is.finite(range)) || any(range < 0) || diff(range) < 0) stop("请检查节点尺寸范围。")
  vals <- if (fill %in% v) igraph::vertex_attr(graph, fill)
  palette <- NULL
  if (length(vals) && !is.numeric(vals) && !identical(input$palette, "default")) {
    palette <- preview_palette(as.character(vals), logo = !identical(input$palette, "workbench"))
    if (identical(input$palette, "custom")) {
      codes <- strsplit(trimws(input$custom_palette), "[,，[:space:]]+")[[1]]
      if (!length(codes)) stop("请填写自定义颜色。")
      palette[] <- rep(vapply(codes, color, ""), length.out = length(palette))
    }
  }
  label <- trimws(input$pointlabel %||% "")
  if (nzchar(label) && !grepl("^(ALL|top[1-9][0-9]*)$", label, ignore.case = TRUE))
    stop("节点标签可填 ALL 或 topN，例如 top3。")
  order_only <- grepl("partite|multirings", layout)
  list(
    layout = layout, layout_module = if (order_only) "order" else input$layout_module %||% "order",
    group_by = grouping, seed = input$seed %||% 1115,
    node_fill = fill, node_fill_values = palette,
    node_size = size, node_size_range = range, node_alpha = input$node_alpha %||% 1,
    node_shape = as.integer(input$node_shape %||% 21), node_stroke = input$stroke %||% 0.2,
    node_color = if (isTRUE(input$border)) color(input$border_color) else NULL,
    node_label = if (nzchar(label)) label, node_label_size = input$pointlabelsize %||% 3,
    node_jitter = isTRUE(input$jitter), node_jitter_sd = input$jitter_sd %||% 0.1,
    show_edges = isTRUE(input$plot_line), edge_curve = isTRUE(input$curve),
    edge_curvature = input$curvature %||% 0.25, edge_alpha = input$linealpha %||% 0.3,
    edge_color = field(input$edge_color, e, color(input$linecolor %||% "grey70")),
    edge_width = field(input$edge_width, e, input$fixed_width %||% 0.4),
    edge_linetype = as.integer(input$line_type %||% 1),
    module_label = isTRUE(input$show_labels), module_label_layout = input$label_layout %||% "two_column",
    module_label_size = input$label_size %||% 4, module_label_wrap = input$label_wrap_width %||% 18,
    module_label_pad = input$label_outer_pad %||% 0.4,
    module_outline = isTRUE(input$module_outline), module_outline_method = input$outline_method %||% "spline",
    module_outline_q = input$outline_q %||% 0.88, module_outline_bandwidth = input$bandwidth_scale %||% 2,
    module_outline_width = input$outline_width %||% 0.5,
    network_outline = isTRUE(input$add_group_outer), network_outline_color = color(input$outer_color %||% "grey60"),
    drop_others = isTRUE(input$drop_others), hide_others = isTRUE(input$hide_others),
    node_add = input$node_add %||% 7, r = input$layout_r %||% 1,
    k_nn = input$k_nn %||% 12, shrink = input$shrink %||% 1, inner_shrink = input$inner_shrink %||% 1,
    push_others_delta = input$push_others_delta %||% 0, anchor_dist = input$anchor_dist %||% 6,
    angle = ggNetView::deg(input$angle %||% 0), orientation = input$orientation %||% "up",
    scale = isTRUE(input$scale)
  )
}

visual_lab_code <- function(params, width = 9, height = 7, dpi = 300) {
  params <- Filter(Negate(is.null), params)
  paste(c("# ggNetView 0.3.0  ·  选择从结果导出的网络 RDS 文件",
          "graph <- readRDS(file.choose())",
          paste0("params <- ", paste(capture.output(dput(params)), collapse = "\n")),
          "figure <- do.call(ggNetView::ggNetView, c(list(graph_obj = graph), params))",
          "print(figure)",
          "# 如需另存 PNG，请取消下一行的注释并按需修改文件名。",
          sprintf('# ggplot2::ggsave("network.png", figure, width = %s, height = %s, dpi = %s, bg = "white"%s)',
                  width, height, dpi, if (capabilities("cairo")) ', device = grDevices::png, type = "cairo"' else "")), collapse = "\n")
}

mod_visual_lab_ui <- function(id) {
  ns <- NS(id)
  num <- function(id, label, value, min = 0, max = NA, step = 0.1) {
    numericInput(ns(id), label, value, min = min, max = max, step = step)
  }
  pick <- function(id, label, choices = character(), selected = NULL) selectInput(ns(id), label, choices, selected)
  flag <- function(id, label, value = FALSE) checkboxInput(ns(id), label, value)
  show_if <- function(condition, ...) conditionalPanel(condition, ..., ns = ns)
  pair <- workbench_pair
  layouts <- visual_lab_layout_choices()
  names(layouts) <- c("常规布局", "几何布局", "环形模块", "多部网络", "专用布局")
  bslib::layout_sidebar(
    fill = FALSE, fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 325, open = "always", title = "绘图设置",
      pick("graph_id", "网络对象"),
      pick("layout", "布局", layouts, "circlepack"),
      show_if("!/partite|multirings|circlepack|dendrogram/.test(input.layout)",
        pick("layout_module", "模块排列", c("按序排列" = "order", "相邻排列" = "adjacent", "随机排列" = "random"))),
      show_if("/partite|multirings/.test(input.layout)",
        helpText("此布局使用按序排列。多部网络需与分区数量匹配。")),
      div(class = "lab-draw", actionButton(ns("draw"), "绘制并保存到工作区", class = "btn-primary w-100")),
      bslib::accordion(open = FALSE, multiple = TRUE,
        bslib::accordion_panel("节点与配色",
          pick("node_fill", "按属性填色"),
          pick("palette", "分类配色", c("ggNetView 标志色" = "logo", "工作台（原配色）" = "workbench",
                                      "ggNetView 原生" = "default", "自定义" = "custom"), "logo"),
          show_if("input.palette === 'custom'", textInput(ns("custom_palette"), "颜色序列，循环使用", "#6246D9, #0FB89B, #FA9840")),
          pick("node_size", "节点大小"),
          show_if("input.node_size !== ''", pair(num("point_size_min", "最小尺寸", 1), num("point_size_max", "最大尺寸", 6))),
          show_if("input.node_size === ''", num("fixed_size", "固定尺寸", 3)),
          pair(pick("node_shape", "形状", c("圆形" = 21, "方形" = 22, "菱形" = 23, "三角形" = 24, "倒三角" = 25)),
               num("node_alpha", "不透明度", 1, 0, 1, 0.05)),
          flag("border", "自定义描边", TRUE),
          show_if("input.border", pair(textInput(ns("border_color"), "描边颜色", "#FFFFFF"), num("stroke", "描边宽度", 0.2))),
          flag("jitter", "抖动位置"), show_if("input.jitter", num("jitter_sd", "抖动标准差", 0.1))
        ),
        bslib::accordion_panel("连边样式",
          flag("plot_line", "显示连边", TRUE),
          show_if("input.plot_line",
            pick("edge_color", "颜色映射"),
            show_if("input.edge_color === ''", textInput(ns("linecolor"), "固定颜色", "#8C99B0")),
            pick("edge_width", "线宽映射"),
            show_if("input.edge_width === ''", num("fixed_width", "固定线宽", 0.4)),
            pair(num("linealpha", "不透明度", 0.35, 0, 1, 0.05), pick("line_type", "线型", c("实线" = 1, "虚线" = 2, "点线" = 3))),
            flag("curve", "弧线连边"), show_if("input.curve", num("curvature", "曲率", 0.25, -1, 1, 0.05))
          )
        ),
        bslib::accordion_panel("模块、轮廓与标签",
          pick("group_by", "分组依据"),
          flag("module_outline", "显示模块轮廓"),
          show_if("input.module_outline",
            pick("outline_method", "轮廓算法", c("spline", "kde", "mascarade")),
            num("outline_width", "轮廓线宽", 0.5),
            show_if("input.outline_method !== 'mascarade'", num("outline_q", "覆盖分位数", 0.88, 0.01, 1, 0.01)),
            show_if("input.outline_method === 'kde'", num("bandwidth_scale", "核密度带宽系数", 2, 0.1))
          ),
          flag("add_group_outer", "显示网络外框"),
          show_if("input.add_group_outer", textInput(ns("outer_color"), "外框颜色", "#8C99B0")),
          flag("show_labels", "显示模块标签"),
          show_if("input.show_labels",
            pick("label_layout", "标签布局", c("two_column", "two_column_follow", "label_circle")),
            pair(num("label_wrap_width", "换行字数", 18, 1, 100, 1), num("label_outer_pad", "外边距", 0.4)),
            num("label_size", "标签字号", 4, 0.1)),
          textInput(ns("pointlabel"), "节点标签", placeholder = "留空、ALL 或每组 top3"),
          num("pointlabelsize", "节点字号", 3, 0.1),
          flag("drop_others", "布局前移除 Others"),
          show_if("!input.drop_others", flag("hide_others", "仅在图中隐藏 Others"))
        ),
        bslib::accordion_panel("布局几何与随机种子",
          pair(num("seed", "随机种子", 1115, 0, 2147483647, 1), num("angle", "旋转角度 °", 0, -360, 360, 1)),
          pick("orientation", "朝向", c("up", "down", "left", "right")),
          show_if("input.layout_module === 'adjacent' && !/partite|multirings|circlepack/.test(input.layout)",
                  num("k_nn", "最近邻数", 12, 1, 100, 1)),
          pair(num("node_add", "每层增量", 7, 1, 100, 1), num("layout_r", "半径", 1, 0.01)),
          pair(num("shrink", "模块间距", 1, 0.01), num("push_others_delta", "Others 偏移", 0)),
          show_if("input.layout === 'WGCNA'", num("inner_shrink", "模块内部间距", 1, 0.01)),
          show_if("/partite|circlepack/.test(input.layout)", num("anchor_dist", "锚点间距", 6, 0.01)),
          show_if("/partite/.test(input.layout)", flag("scale", "缩放模块半径", TRUE))
        ),
        bslib::accordion_panel("导出尺寸",
          pair(num("plot_width", "宽度（英寸）", 9, 1, 30, 0.5), num("plot_height", "高度（英寸）", 7, 1, 30, 0.5)),
          pick("dpi", "PNG 分辨率", c(150, 300, 600), 300))
      )
    ),
    bslib::card(class = "visual-lab-preview-card", full_screen = TRUE,
      bslib::card_header(div(class = "section-head", tags$h2("图形预览"),
          show_if("output.has_plot", class = "ms-auto", div(class = "ggnv-export-buttons",
              downloadButton(ns("download_png"), "PNG"), downloadButton(ns("download_pdf"), "PDF"),
              if (requireNamespace("svglite", quietly = TRUE)) downloadButton(ns("download_svg"), "SVG"))))),
      textOutput(ns("status")),
      show_if("!output.has_plot",
        ui_empty_state("palette", "等待绘制", "选好网络和布局后，点击「绘制并保存到工作区」即可预览和下载。")),
      show_if("output.has_plot",
        shinycssloaders::withSpinner(plotOutput(ns("plot"), height = "62vh"), type = 6),
        bslib::accordion(open = FALSE,
          bslib::accordion_panel("复现代码与参数",
            downloadButton(ns("download_code"), "R 脚本"),
            downloadButton(ns("download_graph"), "源网络 RDS"),
            verbatimTextOutput(ns("code")), verbatimTextOutput(ns("params")))))
    )
  )
}

mod_visual_lab_server <- function(id, registry) {
  moduleServer(id, function(input, output, session) {
    rendered <- reactiveVal()
    output$has_plot <- reactive(!is.null(rendered()))
    outputOptions(output, "has_plot", suspendWhenHidden = FALSE)
    status <- reactiveVal("选择网络与布局，点击绘制。")
    graph_item <- reactive({
      req(input$graph_id)
      item <- registry_get(registry, input$graph_id)
      req(identical(item$type, "graph"))
      item
    })
    observe({
      choices <- registry_choices(registry, "graph")
      selected <- common_graph_selection(registry, choices, isolate(input$graph_id))
      updateSelectInput(session, "graph_id", choices = choices, selected = selected)
    })
    observeEvent(input$graph_id, {
      item <- graph_item()
      g <- item$data
      attrs <- igraph::vertex_attr(g)
      edges <- igraph::edge_attr(g)
      numeric_names <- function(a) names(a)[vapply(a, is.numeric, logical(1))]
      pick_attr <- function(id, attrs, preferred = "") {
        updateSelectInput(session, id, choices = attrs,
          selected = if (preferred %in% attrs) preferred else attrs[[1]])
      }
      pie <- identical(item$params$builder, "pie")
      pick_attr("group_by", c(names(attrs), "饼图节点" = "pie"), if (pie) "pie" else "Modularity")
      pick_attr("node_fill", names(attrs), "Modularity")
      pick_attr("node_size", c("固定尺寸" = "", numeric_names(attrs)), "Degree")
      pick_attr("edge_color", c("固定颜色" = "", names(edges)))
      pick_attr("edge_width", c("固定线宽" = "", numeric_names(edges)))
      if (pie) updateSelectInput(session, "layout", selected = "fr")
      if (identical(item$params$builder, "enrich_go")) updateSelectInput(session, "layout", selected = "dendrogram")
      if (!is.null(rendered()) && !identical(rendered()$item$id, item$id)) {
        rendered(NULL)
        status("网络已切换，请重新绘制。")
      }
    }, priority = 50)

    draw <- function(item, params, save = TRUE) {
      if (is.null(item) || !inherits(item$data, "igraph")) return(notify("请先选择网络。", "warning"))
      if (identical(params, rendered()$params) && identical(item$created_at, rendered()$item$created_at)) {
        plot <- rendered()$plot
      } else {
        result <- with_task_feedback(session, "绘制网络", session$ns("draw"), safe_plot_ggnetview(item$data, params))
        if (!result$ok) {
          status(paste("绘制失败，预览保留上次成功结果。", result$trace %||% result$message))
          return(notify(status(), "error"))
        }
        plot <- result$value
      }
      name <- paste0(item$name, "_", params$layout)
      if (save) {
        name <- unique_registry_name(registry, name)
        saved <- registry_add(registry, name, "plot", plot, source = item$id, params = params)
        analysis_record(registry, "plot", "网络绘图", item$id, c(figure = saved$id), params,
          sprintf("对 %s 使用 %s 布局绘制网络，包含 %d 个节点和 %d 条边。",
                  item$name, params$layout, igraph::vcount(item$data), igraph::ecount(item$data)),
          plots = stats::setNames(list(plot), paste0(item$name, " 网络图")),
          extras = list(width = input$plot_width, height = input$plot_height, dpi = as.integer(input$dpi)))
      }
      rendered(list(plot = plot, name = name, item = item, params = params))
      status(paste(if (save) "已保存" else "预览", name, "·", igraph::vcount(item$data), "个节点"))
    }
    observeEvent(registry$visual_request, {
      request <- registry$visual_request
      item <- registry_get(registry, request$id)
      req(item)
      updateSelectInput(session, "graph_id", selected = request$id)
      updateSelectInput(session, "layout", selected = request$layout)
      updateSelectInput(session, "layout_module", selected = "order")
      # Use the current style settings when bringing a layout across from the workspace.
      settings <- reactiveValuesToList(input)
      settings$layout <- request$layout
      settings$layout_module <- "order"
      if (identical(item$params$builder, "pie")) {
        settings$layout <- "fr"
        settings$group_by <- "pie"
        updateSelectInput(session, "layout", selected = "fr")
      }
      if (identical(item$params$builder, "enrich_go")) {
        settings$layout <- "dendrogram"
        updateSelectInput(session, "layout", selected = "dendrogram")
      }
      if (!identical(input$graph_id, request$id)) {
        settings$node_size <- "Degree"
        settings$node_fill <- "Modularity"
        settings$group_by <- if (identical(item$params$builder, "pie")) "pie" else "Modularity"
        settings$edge_color <- settings$edge_width <- ""
      }
      tryCatch(draw(item, visual_lab_params(settings, item$data), save = FALSE),
               error = function(e) status(conditionMessage(e)))
    })
    observeEvent(input$draw, {
      tryCatch(draw(graph_item(), visual_lab_params(input, graph_item()$data)),
               error = function(e) {status(conditionMessage(e)); notify(status(), "error")})
    })
    # Open the demo ready to edit even when entering via the main navigation.
    observeEvent(input$graph_id, {
      if (identical(input$graph_id, registry$demo_id) && is.null(rendered()) &&
          is.null(registry$visual_request)) {
        settings <- reactiveValuesToList(input)
        settings$node_size <- "Degree"
        draw(graph_item(), visual_lab_params(settings, graph_item()$data), save = FALSE)
      }
    }, once = TRUE)
    output$plot <- renderPlot({
      req(rendered())
      rendered()$plot
    }, res = 96)
    output$status <- renderText(status())
    output$params <- renderText(jsonlite::toJSON(export_json_params(req(rendered())$params), auto_unbox = TRUE, pretty = TRUE))
    code <- reactive(visual_lab_code(req(rendered())$params,
        visual_lab_plot_dimension(input$plot_width, 9), visual_lab_plot_dimension(input$plot_height, 7), as.integer(input$dpi)))
    output$code <- renderText(code())
    output$download_code <- downloadHandler(filename = function() paste0(req(rendered())$name, ".R"),
      content = function(file) writeLines(code(), file, useBytes = TRUE))
    output$download_graph <- downloadHandler(filename = function() paste0(req(rendered())$item$name, ".rds"),
      content = function(file) saveRDS(rendered()$item$data, file))
    for (format in c("png", "pdf", "svg")) local({
      ext <- format
      output[[paste0("download_", ext)]] <- downloadHandler(
        filename = function() paste0(req(rendered())$name, ".", ext),
        content = function(file) {
          width <- visual_lab_plot_dimension(input$plot_width, 9)
          height <- visual_lab_plot_dimension(input$plot_height, 7)
          dpi <- as.integer(input$dpi)
          if (ext == "png" && width * height * dpi^2 > 1e8)
            stop("PNG 超过一亿像素，请减小尺寸或分辨率。")
          if (ext == "png" && capabilities("cairo")) {
            ggplot2::ggsave(file, req(rendered())$plot, device = grDevices::png, type = "cairo",
                            width = width, height = height, dpi = dpi, bg = "white")
          } else {
            ggplot2::ggsave(file, req(rendered())$plot, device = ext, width = width, height = height,
                            dpi = dpi, bg = "white")
          }
        })
    })
  })
}
