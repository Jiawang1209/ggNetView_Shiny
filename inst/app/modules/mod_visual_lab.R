visual_lab_layout_choices <- function() {
  list(
    "General" = c(
      "forceatlas2", "circlepack", "pack", unname(position_layouts), "nicely", "nicely1", "fr", "fr1", "fr2", "kk", "gephi", "stress", "lgl", "randomly"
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
    family %in% c("Circular modules", "Multipartite", "Special") | layouts %in% position_layouts,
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
  layout <- input$layout %||% "forceatlas2"
  grouping <- field(input$group_by, c(v, "pie"), "Modularity")
  fill <- field(input$node_fill, v, "Modularity")
  size <- field(input$node_size, v, input$fixed_size %||% 3)
  range <- c(input$point_size_min %||% 1, input$point_size_max %||% 6)
  if (any(!is.finite(range)) || any(range < 0) || diff(range) < 0) stop("请检查节点尺寸范围。")
  vals <- if (fill %in% v) igraph::vertex_attr(graph, fill)
  palette <- tree_colors <- NULL
  if (length(vals) && !is.numeric(vals) && !identical(input$palette, "default")) {
    palette <- preview_palette(as.character(vals), logo = !identical(input$palette, "workbench"))
  }
  if (identical(input$palette, "custom") && (length(palette) || layout == "dendrogram")) {
    codes <- strsplit(trimws(input$custom_palette), "[,，[:space:]]+")[[1]]
    if (!length(codes)) stop("请填写自定义颜色。")
    colors <- vapply(codes, color, "", USE.NAMES = FALSE)
    if (layout == "dendrogram") {
      tree_colors <- colors
      palette <- NULL
    } else palette[] <- rep(colors, length.out = length(palette))
  }
  label <- trimws(input$pointlabel %||% "")
  if (nzchar(label) && !grepl("^(ALL|top[1-9][0-9]*)$", label, ignore.case = TRUE))
    stop("节点标签可填 ALL 或 topN，例如 top3。")
  order_only <- grepl("partite|multirings|forceatlas2|circlepack|dendrogram", layout)
  reference <- input$layout_reference
  controls <- if (is.null(reference)) network_layout_params(input, layout, pie = identical(grouping, "pie"))
  label_col <- field(input$label_by, v, "")
  label_range <- c(input$label_min %||% 2.5, input$label_max %||% 6)
  if (nzchar(label) && nzchar(label_col) &&
      (any(!is.finite(label_range)) || any(label_range <= 0) || diff(label_range) < 0))
    stop("请检查标签字号范围。")
  params <- c(controls, list(
    layout = layout, layout_module = if (order_only || layout %in% position_layouts) position_mode(input, layout) else input$layout_module %||% "order",
    group_by = grouping, seed = input$seed %||% 1115,
    node_fill = fill, node_fill_values = palette, node_color_values = tree_colors,
    node_size = size, node_size_range = range, node_alpha = input$node_alpha %||% 1,
    node_shape = as.integer(input$node_shape %||% 21), node_stroke = input$stroke %||% 0.2,
    node_color = if (isTRUE(input$border)) color(input$border_color) else NULL,
    node_label = if (nzchar(label)) label, node_label_size = if (nzchar(label_col) && nzchar(label)) label_col else input$pointlabelsize %||% 3,
    node_label_size_range = if (nzchar(label_col) && nzchar(label)) label_range else c(2.5, 6),
    node_label_family = trimws(input$label_family %||% ""),
    node_label_check_overlap = isTRUE(input$label_overlap),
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
    center = input[["center"]] %||% TRUE, k_nn = input$k_nn %||% 12, inner_shrink = input$inner_shrink %||% 1,
    push_others_delta = input$push_others_delta %||% 0, anchor_dist = input$anchor_dist %||% 6,
    angle = ggNetView::deg(input$angle %||% 0), orientation = input$orientation %||% "up",
    scale = isTRUE(input$scale)
  ))
  if (!is.null(reference)) params <- visual_reference_params(params, reference, graph)
  if (identical(input$plot_type, "density")) params <- visual_density_params(params, input)
  params
}

visual_lab_code <- function(params, width = 9, height = 7, dpi = 300) {
  params <- Filter(Negate(is.null), params)
  paste(c("# ggNetView 0.5.0  ·  选择从结果导出的网络 RDS 文件",
          "graph <- readRDS(file.choose())",
          paste0("params <- ", analysis_plot_literal(params)),
          if (is.null(params$grid_size)) "figure <- do.call(ggNetView::ggNetView, c(list(graph_obj = graph), params))" else
            c("result <- do.call(ggNetView::ggnetview_density, c(list(graph_obj = graph, return_layout = TRUE), params))",
              "figure <- result$plot", "density_grid <- result$density_data"),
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
  names(layouts[[1]]) <- layouts[[1]]
  names(layouts[[1]])[1:3] <- c("ForceAtlas2", "circlepack · 模块聚类", "pack · 圆盘堆积")
  names(layouts[[1]])[match(position_layouts, layouts[[1]])] <- paste(names(position_layouts), position_layouts, sep = " · ")
  names(layouts[[1]])[layouts[[1]] == "gephi"] <- "gephi · 同心圆"
  bslib::layout_sidebar(
    fill = FALSE, fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 325, open = "always", title = "绘图设置",
      pick("graph_id", "网络对象"),
      show_if("input.view === 'atlas' || !input.use_reference",
        pick("layout", sprintf("布局 · %d 种", sum(lengths(layouts))), layouts, "forceatlas2")),
      show_if("input.view === 'atlas'", atlas_index(layouts)),
      div(class = "lab-editor",
      div(class = "lab-kind", radioButtons(ns("plot_type"), NULL,
          c("网络图" = "network", "密度图" = "density"), inline = TRUE)),
      pick("group_by", "分组依据"),
      tags$details(class = "layout-options lab-reference",
        tags$summary("共用节点坐标"),
        show_if("output.has_coords",
          actionButton(ns("pin"), "固定当前预览坐标", class = "wb-secondary")),
        fileInput(ns("coords_file"), "或导入坐标 CSV", accept = ".csv"),
        tags$small("按 name 匹配 x、y。切换网络后仍沿用同一坐标范围。")),
      show_if("output.has_reference",
        flag("use_reference", "沿用参考坐标"),
        show_if("input.use_reference", textOutput(ns("reference_info")))),
      show_if("input.group_by === 'pie'", helpText("饼图节点不支持 ForceAtlas2、分组布局及节点间距调整，请选择 fr 等布局。")),
      show_if("!input.use_reference && input.layout === 'gephi'", helpText("gephi 按同心圆排布。需要力导向布局时请选择 ForceAtlas2。")),
      show_if("!input.use_reference && input.layout === 'pack'", helpText("pack 把节点排成紧密的圆盘。可选择相邻排列使同组节点靠近。")),
      show_if("!input.use_reference && !/partite|multirings|circlepack|dendrogram|forceatlas2|circular_modules_centered|core_periphery/.test(input.layout)",
        pick("layout_module", "模块排列", c("按序排列" = "order", "相邻排列" = "adjacent", "随机排列" = "random"))),
      show_if("!input.use_reference && /partite|multirings/.test(input.layout) && input.layout !== 'multipartite_linear'",
        helpText("此布局使用按序排列。多部网络需与分区数量匹配。")),
      div(class = "lab-draw",
          actionButton(ns("preview"), "预览", class = "wb-secondary"),
          actionButton(ns("draw"), "绘制并保存到工作区", class = "btn-primary")),
      show_if("input.plot_type === 'density'",
        div(class = "layout-controls lab-settings",
          tags$strong("相对密度"),
          pick("density_weight", "节点权重"),
          pair(num("bandwidth", "带宽（留空自动）", NA, step = .01),
               num("grid_size", "每轴网格数", 256, 2, 1024, 1)),
          textInput(ns("density_colors"), "低到高色带", placeholder = "留空用默认色带，或输入逗号分隔的颜色"),
          pair(flag("density_nodes", "叠加节点"), flag("density_edges", "叠加连边")),
          flag("density_legend", "显示色标", TRUE),
          tags$small("颜色按本图峰值归一化。跨图比较时请固定坐标、带宽和权重。"),
          show_if("!input.use_reference && input.prevent_overlap && input.overlap_mode !== 'fixed'",
                  tags$small("密度图需先确定位置，自动避让按 180 mm 长轴计算。")))),
      show_if("input.group_by !== 'pie' && !input.use_reference",
        div(class = "lab-settings",
          div(class = "section-head", tags$strong("布局参数与节点间距"),
            show_if("input.layout === 'forceatlas2'",
              actionButton(ns("fa_example"), "示例参数", class = "lab-example",
                           title = "套用 ggNetView README 的 ForceAtlas2 布局与间距参数，保留节点与连边样式"))),
          network_layout_controls(ns, "layout", primary = TRUE))),
      bslib::accordion(open = FALSE, multiple = TRUE,
        bslib::accordion_panel("节点与配色",
          pick("node_fill", "按属性填色"),
          pick("palette", "分类配色", c("ggNetView 标志色" = "logo", "工作台（原配色）" = "workbench",
                                      "ggNetView 原生" = "default", "自定义" = "custom"), "logo"),
          show_if("input.palette === 'custom'", textInput(ns("custom_palette"), "颜色序列，循环使用", "#6246D9, #0FB89B, #FA9840")),
          pick("node_size", "节点大小"),
          show_if("input.node_size !== ''", pair(num("point_size_min", "最小尺寸", 1, step = 0.05), num("point_size_max", "最大尺寸", 6, step = 0.05))),
          show_if("input.node_size === ''", num("fixed_size", "固定尺寸", 3)),
          pair(pick("node_shape", "形状", c("圆形" = 21, "方形" = 22, "菱形" = 23, "三角形" = 24, "倒三角" = 25)),
               num("node_alpha", "不透明度", 1, 0, 1, 0.05)),
          flag("border", "自定义描边", TRUE),
          show_if("input.border", pair(textInput(ns("border_color"), "描边颜色", "#FFFFFF"), num("stroke", "描边宽度", 0.2, step = 0.01)))
        ),
        bslib::accordion_panel("连边样式",
          show_if("input.plot_type !== 'density'", flag("plot_line", "显示连边", TRUE)),
          show_if("input.plot_type === 'density' && !input.density_edges", tags$small("勾选「叠加连边」后可调整连边样式。")),
          show_if("input.plot_type === 'density' ? input.density_edges : input.plot_line",
            pick("edge_color", "颜色映射"),
            show_if("input.edge_color === ''", textInput(ns("linecolor"), "固定颜色", "#8C99B0")),
            pick("edge_width", "线宽映射"),
            show_if("input.edge_width === ''", num("fixed_width", "固定线宽", 0.4, step = 0.01)),
            pair(num("linealpha", "不透明度", 0.35, 0, 1, 0.01), pick("line_type", "线型", c("实线" = 1, "虚线" = 2, "点线" = 3))),
            flag("curve", "弧线连边"), show_if("input.curve", num("curvature", "曲率", 0.25, -1, 1, 0.05))
          )
        ),
        bslib::accordion_panel("模块、轮廓与标签",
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
            pick("label_layout", "标签布局", c("双列" = "two_column", "双列随动" = "two_column_follow", "环绕" = "label_circle", "分组上方" = "above")),
            pair(num("label_wrap_width", "换行字数", 18, 1, 100, 1), num("label_outer_pad", "外边距", 0.4)),
            num("label_size", "标签字号", 4, 0.1)),
          textInput(ns("pointlabel"), "节点标签", placeholder = "留空、ALL 或每组 top3"),
          show_if("input.pointlabel",
            pick("label_by", "节点字号映射"),
            show_if("!input.label_by", num("pointlabelsize", "节点字号", 3, 0.1)),
            show_if("input.label_by", pair(num("label_min", "最小字号", 2.5, .1), num("label_max", "最大字号", 6, .1))),
            flag("label_overlap", "隐藏重叠文字"),
            show_if("input.plot_type === 'density'", textInput(ns("label_color"), "标签颜色", "grey10"))),
          show_if("input.pointlabel || (input.show_labels && input.label_layout === 'above')",
            textInput(ns("label_family"), "标签字体", placeholder = "留空用默认字体")),
          flag("drop_others", "布局前移除 Others"),
          show_if("!input.drop_others", flag("hide_others", "仅在图中隐藏 Others"))
        ),
        bslib::accordion_panel("布局几何与随机种子",
          show_if("input.use_reference", tags$small("取消「沿用参考坐标」后可重新设置布局。")),
          show_if("!input.use_reference",
          pair(num("seed", "随机种子", 1115, 0, 2147483647, 1), num("angle", "旋转角度 °", 0, -360, 360, 1)),
          pick("orientation", "朝向", c("up", "down", "left", "right")),
          show_if("input.layout_module === 'adjacent' && !/partite|multirings|circlepack|dendrogram|forceatlas2|circular_modules_centered|core_periphery/.test(input.layout)",
                  num("k_nn", "最近邻数", 12, 1, NA, 1)),
          show_if("!/partite|circlepack|dendrogram|forceatlas2|circular_modules_centered/.test(input.layout)",
                  flag("center", "在中心放置节点", TRUE)),
          show_if("input.layout !== 'forceatlas2'",
            show_if("!/multipartite_linear|circular_modules_centered/.test(input.layout)",
                    num("node_add", "每层增量", 7, 1, 100, 1)),
            num("layout_r", "半径 / 列内间距", 1, 0.01),
            show_if("input.layout_module === 'adjacent' && !/multipartite_linear|circular_modules_centered|core_periphery/.test(input.layout)",
                    num("push_others_delta", "Others 偏移", 0))),
          show_if("/WGCNA|circular_modules_centered/.test(input.layout)", num("inner_shrink", "模块内部间距", 1, 0.01)),
          show_if("/partite|circlepack|circular_modules_centered/.test(input.layout)", num("anchor_dist", "锚点 / 列间距", 6, 0.01)),
          show_if("/partite|circular_modules_centered/.test(input.layout)", flag("scale", "按规模缩放模块，分列时统一列高", TRUE)))
        ),
        bslib::accordion_panel("导出尺寸",
          pair(num("plot_width", "宽度（英寸）", 9, 1, 30, 0.5), num("plot_height", "高度（英寸）", 7, 1, 30, 0.5)),
          pick("dpi", "PNG 分辨率", c(150, 300, 600), 300))
      ))
    ),
    bslib::card(class = "visual-lab-preview-card", full_screen = TRUE,
      bslib::card_header(div(class = "section-head",
          div(class = "lab-switch",
            radioButtons(ns("view"), NULL, c("图形预览" = "plot", "布局图册" = "atlas"), inline = TRUE)),
          show_if("input.view === 'atlas' && output.has_large",
            div(class = "lab-switch atlas-size", radioButtons(ns("atlas_size"), NULL,
                c("小网络" = "small", "大网络" = "large"), inline = TRUE))),
          show_if("input.view === 'plot' && output.has_plot", div(class = "ggnv-export-buttons",
              downloadButton(ns("download_png"), "PNG"), downloadButton(ns("download_pdf"), "PDF"),
              if (requireNamespace("svglite", quietly = TRUE)) downloadButton(ns("download_svg"), "SVG"))))),
      show_if("input.view === 'atlas'", uiOutput(ns("atlas"))),
      show_if("input.view !== 'atlas'", textOutput(ns("status"))),
      show_if("input.view !== 'atlas' && !output.has_plot",
        ui_empty_state("palette", "等待绘制", "选好网络和布局，点击「预览」查看效果。满意后可保存到工作区。")),
      show_if("input.view !== 'atlas' && output.has_plot",
        shinycssloaders::withSpinner(plotOutput(ns("plot"), height = "62vh"), type = 6),
        bslib::accordion(open = FALSE,
          bslib::accordion_panel("复现代码与参数",
            downloadButton(ns("download_code"), "R 脚本"),
            downloadButton(ns("download_graph"), "源网络 RDS"),
            show_if("output.has_coords", downloadButton(ns("download_coords"), "坐标 CSV")),
            show_if("output.has_density", downloadButton(ns("download_grid"), "密度网格 CSV")),
            verbatimTextOutput(ns("code")), verbatimTextOutput(ns("params")))))
    )
  )
}

mod_visual_lab_server <- function(id, registry) {
  moduleServer(id, function(input, output, session) {
    rendered <- reactiveVal()
    reference <- reactiveVal()
    output$has_coords <- reactive(!is.null(rendered()$result$layout_data))
    output$has_density <- reactive(!is.null(rendered()$result$density_data))
    output$has_reference <- reactive(!is.null(reference()))
    for (key in c("has_coords", "has_density", "has_reference"))
      outputOptions(output, key, suspendWhenHidden = FALSE)
    output$reference_info <- renderText(paste(req(reference())$name, "·", nrow(reference()$data), "个节点"))
    set_reference <- function(name, data) {
      reference(list(name = name, data = data))
      updateCheckboxInput(session, "use_reference", value = TRUE)
    }
    observeEvent(input$pin, {
      result <- req(rendered())
      tryCatch(set_reference(result$name, visual_coordinates(result$result)),
               error = function(e) notify(conditionMessage(e), "error"))
    })
    observeEvent(input$coords_file, {
      file <- input$coords_file
      tryCatch(set_reference(file$name, read_layout_reference(file$datapath)),
               error = function(e) notify(conditionMessage(e), "error"))
    })
    output$has_plot <- reactive(!is.null(rendered()))
    outputOptions(output, "has_plot", suspendWhenHidden = FALSE)
    status <- reactiveVal("选择网络与布局，点击预览。")
    graph_item <- reactive({
      req(input$graph_id)
      item <- registry_get(registry, input$graph_id)
      req(identical(item$type, "graph"))
      item
    })
    requested_graph <- reactiveVal()
    observe({
      choices <- registry_choices(registry, "graph")
      selected <- common_graph_selection(registry, choices, isolate(input$graph_id))
      if (length(requested_graph()) && requested_graph() %in% choices) selected <- requested_graph()
      updateSelectInput(session, "graph_id", choices = choices, selected = selected)
    })
    observeEvent(input$graph_id, {
      item <- graph_item()
      requested_graph(NULL)
      g <- item$data
      attrs <- igraph::vertex_attr(g)
      edges <- igraph::edge_attr(g)
      numeric_names <- function(a) names(a)[vapply(a, is.numeric, logical(1))]
      pick_attr <- function(id, attrs, preferred = "") {
        updateSelectInput(session, id, choices = attrs,
          selected = if (preferred %in% attrs) preferred else attrs[[1]])
      }
      pie <- identical(item$params$builder, "pie")
      pick_attr("group_by", c(names(attrs), "饼图节点" = "pie"), if (pie) "pie" else if (identical(item$params$atlas_key, "tree")) "type" else "Modularity")
      complete <- names(attrs)[vapply(attrs, function(x) is.atomic(x) && is.null(dim(x)) && !anyNA(x), logical(1))]
      finite <- Filter(function(k) all(is.finite(attrs[[k]])), numeric_names(attrs))
      pick_attr("node_order", c("自动" = "", complete))
      pick_attr("core_by", c("自动 · Degree" = "", finite))
      pick_attr("label_by", c("固定字号" = "", finite))
      weights <- Filter(function(k) all(attrs[[k]] >= 0) && any(attrs[[k]] > 0), finite)
      pick_attr("density_weight", c("等权" = "", weights))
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

    observeEvent(list(input$group_by, input$graph_id), {
      g <- graph_item()$data
      key <- req(input$group_by)
      groups <- if (key %in% igraph::vertex_attr_names(g)) unique(as.character(igraph::vertex_attr(g, key)))
      groups <- groups[!is.na(groups) & nzchar(groups)]
      updateSelectInput(session, "center_module", choices = c("自动 · 最大非 Others 分组" = "", groups), selected = "")
    })

    draw <- function(item, params, save = TRUE) {
      if (identical(input$view, "atlas")) updateRadioButtons(session, "view", selected = "plot")
      if (is.null(item) || !inherits(item$data, "igraph")) return(notify("请先选择网络。", "warning"))
      # Shiny returns whole numeric inputs as integers after the preset reaches
      # the browser. Reuse the preview on save only for exactly equal values.
      if (identical(item$id, rendered()$item$id) && isTRUE(all.equal(params, rendered()$params, tolerance = 0)) &&
          identical(item$created_at, rendered()$item$created_at)) {
        result <- rendered()$result
      } else {
        result <- with_task_feedback(session, "绘制网络", session$ns(c("draw", "preview", "fa_example", "atlas_sample", "atlas_current")),
                                     safe_call(visual_plot_result(item$data, params), "绘制失败"))
        if (!result$ok) {
          status(paste("绘制失败，预览保留上次成功结果。", result$trace %||% result$message))
          return(notify(status(), "error"))
        }
        result <- result$value
      }
      plot <- result$plot
      density <- !is.null(result$density_data)
      label <- visual_plot_name(params)
      name <- paste0(item$name, "_", params[["layout"]] %||% "reference", if (density) "_density")
      if (save) {
        name <- unique_registry_name(registry, name)
        saved <- registry_add(registry, name, "plot", plot, source = item$id, params = params)
        outputs <- c(figure = saved$id)
        if (density) {
          grid <- registry_add(registry, unique_registry_name(registry, paste0(name, "_grid")), "result",
                               result$density_data, source = item$id, params = params)
          outputs <- c(outputs, density_grid = grid$id)
        }
        analysis_record(registry, "plot", if (density) "节点密度图" else "网络绘图", item$id, outputs, params,
          sprintf("对 %s 使用 %s，网络包含 %d 个节点和 %d 条边。",
                  item$name, label, igraph::vcount(item$data), igraph::ecount(item$data)),
          plots = stats::setNames(list(plot), paste0(item$name, if (density) " 节点密度图" else " 网络图")),
          extras = list(width = input$plot_width, height = input$plot_height, dpi = as.integer(input$dpi)))
      }
      rendered(list(plot = plot, result = result, name = name, item = item, params = params))
      spacing <- if (!is.null(params$layout_reference)) "坐标已固定" else if (isTRUE(params$prevent_overlap)) {
        if (is.null(params$overlap_span_mm)) "自动避让" else paste("固定长轴", params$overlap_span_mm, "mm")
      } else "未启用避让"
      status(paste(if (save) "已保存" else "预览", item$name, "·", label, "·",
                   igraph::vcount(item$data), "个节点 ·", spacing))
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
      settings$plot_type <- "network"
      settings$local_degree <- TRUE
      settings$node_order <- settings$core_by <- settings$center_module <- ""
      update_visual_inputs(session, list(plot_type = "network", use_reference = FALSE, local_degree = TRUE,
                                         node_order = "", core_by = "", center_module = ""))
      settings$layout <- request$layout
      settings$layout_module <- "order"
      settings$prevent_overlap <- isTRUE(request$separate)
      updateCheckboxInput(session, "prevent_overlap", value = settings$prevent_overlap)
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
    draw_current <- function(settings, save = FALSE) {
      if (isTRUE(settings$use_reference)) {
        settings <- reactiveValuesToList(input)
        settings$layout_reference <- req(reference())$data
      }
      tryCatch(draw(graph_item(), visual_lab_params(settings, graph_item()$data), save = save),
               error = function(e) {status(conditionMessage(e)); notify(status(), "error")})
    }
    observeEvent(input$draw, draw_current(input, save = TRUE))
    observeEvent(input$preview, draw_current(input))
    observeEvent(input$fa_example, {
      req(input$layout == "forceatlas2", input$group_by != "pie")
      # Preview the same values we send to the browser on this flush.
      preset <- list(seed = 28, iterations = 800, gravity = 0.125, scaling_ratio = 2,
                     linlog = FALSE, strong_gravity = TRUE, module_strength = 0.25,
                     shrink = 1, jitter = FALSE, prevent_overlap = TRUE, overlap_mode = "auto",
                     overlap_padding = 0.25)
      update_visual_inputs(session, preset)
      draw_current(utils::modifyList(reactiveValuesToList(input), preset))
    })
    atlas_layout <- reactive(layout_atlas()$catalog[[req(input$layout)]])
    output$has_large <- reactive(!is.null(atlas_layout()$large))
    outputOptions(output, "has_large", suspendWhenHidden = FALSE)
    series <- reactive({
      req(input$view == "atlas")
      entry <- req(atlas_layout())
      if (identical(input$atlas_size, "large") && !is.null(entry$large)) entry$large else entry$small
    })
    output$atlas <- renderUI({
      problem <- if (length(input$graph_id) && nzchar(input$graph_id))
        atlas_incompatible(graph_item()$data, input$layout, input$group_by) else "请先选择网络。"
      atlas_panel(session$ns, series(), input$layout, problem)
    })
    observeEvent(input$atlas_apply, {
      action <- input$atlas_apply
      source <- series()
      # Only indices are accepted from the page. Ignore stale clicks while
      # the user is switching layouts or sample sizes.
      req(identical(action$layout, input$layout), identical(action$key, source$key),
          action$target %in% c("sample", "current"), is.numeric(action$step),
          length(action$step) == 1L, action$step %in% seq_along(source$views))
      view <- source$views[[action$step]]
      current <- reactiveValuesToList(input)
      current$plot_type <- "network"
      current$node_order <- current$core_by <- current$center_module <- ""
      tryCatch({
        if (action$target == "sample") {
          item <- atlas_sample(registry, source$key)
          if (!identical(item$id, input$graph_id)) requested_graph(item$id)
          style <- if (isTRUE(view$normal)) "normal" else source$style %||% source$key
          preset <- c(view$settings, layout_atlas()$styles[[style]])
        } else {
          item <- graph_item()
          preset <- with_task_feedback(session, "匹配布局参数", session$ns(c("atlas_sample", "atlas_current")),
            atlas_current_settings(item$data, current, source, view))
        }
        preset <- c(preset, list(plot_type = "network", use_reference = FALSE, node_order = "", core_by = "", center_module = ""))
        params <- visual_lab_params(utils::modifyList(current, preset), item$data)
        update_visual_inputs(session, preset)
        draw(item, params, save = FALSE)
      }, error = function(e) notify(conditionMessage(e), "error"))
    })

    # Open the demo ready to edit even when entering via the main navigation.
    observeEvent(graph_item(), {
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
    }, res = 96, execOnResize = TRUE)
    output$status <- renderText(status())
    output$params <- renderText(jsonlite::toJSON(export_json_params(req(rendered())$params), auto_unbox = TRUE, pretty = TRUE))
    code <- reactive(visual_lab_code(req(rendered())$params,
        visual_lab_plot_dimension(input$plot_width, 9), visual_lab_plot_dimension(input$plot_height, 7), as.integer(input$dpi)))
    output$code <- renderText(code())
    output$download_code <- downloadHandler(filename = function() paste0(req(rendered())$name, ".R"),
      content = function(file) writeLines(code(), file, useBytes = TRUE))
    output$download_coords <- downloadHandler(filename = function() paste0(req(rendered())$name, "_coordinates.csv"),
      content = function(file) {
        xy <- visual_coordinates(req(rendered())$result)
        xy$x <- sprintf("%.17g", xy$x)
        xy$y <- sprintf("%.17g", xy$y)
        write_registry_table(xy, file)
      })
    output$download_grid <- downloadHandler(filename = function() paste0(req(rendered())$name, "_grid.csv"),
      content = function(file) write_registry_table(req(rendered()$result$density_data), file))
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
