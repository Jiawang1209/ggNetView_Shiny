# The same controls feed ggNetView, multi_link, multi, magnified plots and
# module heatmaps. Hidden settings must never leak into another engine.
position_layouts <- c("中心模块环" = "circular_modules_centered",
                      "分组分列" = "multipartite_linear", "核心–边缘" = "core_periphery")
iterative_layouts <- c("forceatlas2", "fr", "fr1", "fr2", "kk", "stress", "WGCNA", "circular_modules_centered")

position_mode <- function(input, layout, prefix = "") {
  if (layout %in% position_layouts && identical(input[[paste0(prefix, "local_degree")]], FALSE))
    "random" else "order"
}

network_layout_params <- function(input, layout, prefix = "", pie = FALSE) {
  if (pie) {
    if (layout %in% c("forceatlas2", position_layouts)) stop("饼图节点不支持 ForceAtlas2 和分组布局，请选择 fr 等布局。", call. = FALSE)
    return(list())
  }
  get_input <- function(id) input[[paste0(prefix, id)]]
  number <- function(id, label, default, positive = FALSE) {
    x <- get_input(id) %||% default
    if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x < 0 || (positive && x == 0)) {
      stop(label, if (positive) "须为正数。" else "须为非负数。", call. = FALSE)
    }
    x
  }
  out <- list(module_strength = number("module_strength", "模块吸引强度", 0),
              shrink = number("shrink", "组内缩放", 1),
              node_jitter = isTRUE(get_input("jitter")),
              prevent_overlap = isTRUE(get_input("prevent_overlap")))
  selector <- switch(layout, multipartite_linear = "node_order",
                     circular_modules_centered = "center_module", core_periphery = "core_by")
  if (length(selector)) {
    key <- get_input(selector)
    if (length(key) == 1 && !is.na(key) && nzchar(key)) out[[selector]] <- key
  }
  if (out$node_jitter) out$node_jitter_sd <- number("jitter_sd", "抖动标准差", 0.1)
  if (out$prevent_overlap) {
    out$overlap_padding <- number("overlap_padding", "节点净距", 0.1)
    if (identical(get_input("overlap_mode"), "fixed")) {
      out$overlap_span_mm <- number("overlap_span_mm", "网络长轴", 180, positive = TRUE)
    }
  }
  if (layout %in% iterative_layouts) {
    n <- get_input("iterations")
    # Shiny reports a cleared numericInput as NA. Omit the argument so
    # size-dependent and per-module engine defaults are left intact.
    if (!is.null(n) && !identical(n, "") && !(length(n) == 1L && is.na(n) && !is.nan(n))) {
      if (!is.numeric(n) || length(n) != 1L || !is.finite(n) || n <= 0 ||
          n != floor(n) || n > .Machine$integer.max) stop("迭代次数须为正整数。", call. = FALSE)
      out$iterations <- as.integer(n)
    }
  }
  if (identical(layout, "forceatlas2")) {
    out$gravity <- number("gravity", "重力", 1)
    out$scaling_ratio <- number("scaling_ratio", "斥力系数", 2, positive = TRUE)
    out$linlog <- isTRUE(get_input("linlog"))
    out$strong_gravity <- isTRUE(get_input("strong_gravity"))
  }
  out
}

network_layout_controls <- function(ns, layout_id, prefix = "", primary = FALSE) {
  id <- function(key) ns(paste0(prefix, key))
  input <- function(key) paste0("input.", prefix, key)
  when <- function(condition, ...) shiny::conditionalPanel(condition, ..., ns = ns)
  num <- function(key, label, value, step = 0.05, min = 0)
    shiny::numericInput(id(key), label, value, min = min, step = step)
  flag <- function(key, label) shiny::checkboxInput(id(key), label, FALSE)
  layout <- paste0("input.", layout_id)
  fa <- paste0(layout, " === 'forceatlas2'")
  iterative <- sprintf("/^(%s)$/.test(%s)", paste(iterative_layouts, collapse = "|"), layout)
  # Prefixes distinguish the two independent argument lists of ggnetview_subgraph.
  field <- function(key, label, auto) {
    if (primary) shiny::selectInput(id(key), label, stats::setNames("", auto))
    else shiny::textInput(id(key), label, placeholder = auto)
  }
  grouped <- sprintf("/^(%s)$/.test(%s)", paste(position_layouts, collapse = "|"), layout)
  controls <- shiny::div(class = "layout-controls",
    when(paste0(layout, " === 'multipartite_linear'"),
         field("node_order", "列内排序字段", "自动"),
         shiny::tags$small("指定字段后，按值从上往下升序排列，优先于度数排序。")),
    when(paste0(layout, " === 'circular_modules_centered'"),
         field("center_module", "中心分组", "自动 · 最大非 Others 分组")),
    when(paste0(layout, " === 'core_periphery'"),
         field("core_by", "核心评分字段", "自动 · Degree"),
         shiny::tags$small("分值越高越靠近中心，相同分值使用相同半径。")),
    when(paste0(grouped, " && (", layout, " !== 'multipartite_linear' || !", input("node_order"), ")"),
         shiny::checkboxInput(id("local_degree"), "组内优先排列高度数节点", TRUE)),
    when(iterative,
      num("iterations", "迭代次数（留空用布局默认值）", NA_real_, 1, 1)),
    when(fa,
      workbench_pair(num("gravity", "重力", 1, 0.025), num("scaling_ratio", "斥力系数", 2, 0.1, 0)),
      workbench_pair(flag("linlog", "LinLog"), flag("strong_gravity", "强重力")),
      shiny::tags$small("LinLog 减弱长边的拉力。强重力让远处节点更靠近中心。")),
    workbench_pair(num("module_strength", "模块吸引强度", 0), num("shrink", "组内缩放", 1)),
    shiny::tags$small("吸引强度为 0 时关闭。缩放小于 1 时收紧组内间距。"),
    flag("prevent_overlap", "避让重叠节点"),
    when(input("prevent_overlap"),
      shiny::selectInput(id("overlap_mode"), "计算方式",
        c("自动 · 随预览和导出尺寸调整" = "auto", "固定 · 按指定长轴计算坐标" = "fixed"), selectize = FALSE),
      num("overlap_padding", "节点净距（mm）", 0.1),
      shiny::tags$small("仍有重叠时，请放大画布或缩小节点。标签不参与避让。"),
      when(paste0(input("overlap_mode"), " === 'fixed'"),
        num("overlap_span_mm", "网络长轴（mm）", 180, 1, 0),
        shiny::tags$small("用于计算坐标，导出宽高仍由图形尺寸决定。"))),
    flag("jitter", "随机抖动节点位置"),
    when(input("jitter"), num("jitter_sd", "抖动标准差", 0.1, 0.01))
  )
  if (primary) return(controls)
  shiny::tags$details(class = "layout-options",
    shiny::tags$summary(switch(prefix, full_ = "全图布局参数", sub_ = "放大区域布局参数", "布局参数与节点间距")),
    controls)
}
