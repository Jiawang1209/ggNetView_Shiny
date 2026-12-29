# ggNetView 0.5.0 uses node IDs, not row positions, to match networks.
read_layout_reference <- function(path) {
  coords <- utils::read.csv(path, colClasses = "character", na.strings = character(),
                            check.names = FALSE, fileEncoding = "UTF-8-BOM")
  if (!all(c("name", "x", "y") %in% names(coords)))
    stop("坐标表需包含 name、x、y 三列。")
  coords <- coords[, c("name", "x", "y")]
  if (!nrow(coords) || any(!nzchar(trimws(coords$name))) || anyDuplicated(coords$name))
    stop("坐标表中的 name 不能为空或重复。")
  for (key in c("x", "y")) {
    coords[[key]] <- suppressWarnings(as.numeric(coords[[key]]))
    if (any(!is.finite(coords[[key]]))) stop("坐标 x、y 须为有限数值。")
  }
  coords
}

visual_coordinates <- function(result) {
  ld <- result$layout_data
  if (is.null(ld)) stop("此图没有可复用的节点坐标。")
  # Resolve draw-time separation through the public saved-layout API.
  if (isTRUE(attr(ld, "ggnv_settings")$auto_overlap)) {
    ld <- ggNetView::ggnetview_density(ld, grid_size = 2L, node_label = NULL,
                                        return_layout = TRUE)$layout_data
  }
  coords <- as.data.frame(ld$graph_ly_final)[, c("name", "x", "y")]
  coords$name <- as.character(coords$name)
  rownames(coords) <- NULL
  coords
}

visual_reference_params <- function(params, coords, graph) {
  if (identical(params$group_by, "pie")) stop("饼图节点不能套用公共坐标。")
  absent <- setdiff(as.character(igraph::vertex_attr(graph, "name")), coords$name)
  if (length(absent)) stop("参考坐标缺少 ", length(absent), " 个节点，例如 ", paste(head(absent, 3), collapse = "、"), "。")
  # Keep the entire reference frame, even if this target is a subset.
  params <- params[!names(params) %in% c("layout", "layout_module", "iterations", "node_jitter",
    "node_jitter_sd", "module_strength", "shrink", "overlap_span_mm", "overlap_padding",
    "prevent_overlap", "linlog", "strong_gravity", "scaling_ratio", "gravity",
    "core_by", "node_order", "center_module", "node_add", "angle", "orientation", "scale",
    "center", "anchor_dist", "k_nn", "push_others_delta", "inner_shrink", "r")]
  params$layout_reference <- coords
  params
}

visual_density_params <- function(params, input) {
  if (identical(params$group_by, "pie")) stop("请先将分组依据从饼图切换为节点属性。")
  if (isTRUE(params$prevent_overlap) && is.null(params$overlap_span_mm))
    params$overlap_span_mm <- 180
  weight <- input$density_weight %||% ""
  if (nzchar(weight)) params$weight <- weight
  bw <- input$bandwidth
  if (!is.null(bw) && !is.na(bw)) {
    if (!is.finite(bw) || bw <= 0) stop("密度带宽须为正数，留空时自动计算。")
    params$bandwidth <- bw
  }
  grid <- input$grid_size %||% 256
  if (!is.finite(grid) || grid < 2 || grid > 1024 || grid != floor(grid))
    stop("每轴网格数须为 2 至 1024 之间的整数。")
  params$grid_size <- as.integer(grid)
  params$show_legend <- input$density_legend %||% TRUE
  cols <- trimws(input$density_colors %||% "")
  if (nzchar(cols)) {
    params$colors <- strsplit(cols, "[,，[:space:]]+")[[1]]
    if (length(params$colors) < 2) stop("密度色带至少需要两种颜色。")
    grDevices::col2rgb(params$colors)
  }
  params$node_label_color <- input$label_color %||% "grey10"
  if (!isTRUE(input$density_nodes)) params[c("node_size","node_color","node_shape","node_fill",
      "node_alpha","node_fill_values","node_size_range","node_stroke","node_color_values")] <- NULL
  params$show_edges <- isTRUE(input$density_edges)
  if (!params$show_edges) {
    params <- params[!startsWith(names(params), "edge_")]
  }
  params
}

visual_plot_result <- function(graph, params) {
  fn <- if (is.null(params$grid_size)) ggNetView::ggNetView else ggNetView::ggnetview_density
  result <- do.call(fn, c(list(graph_obj = graph, return_layout = TRUE), params), envir = baseenv())
  if (inherits(result, "ggplot")) list(plot = result) else result
}

visual_plot_name <- function(params) {
  engine <- params[["layout"]] %||% "共用坐标"
  if (identical(engine, "forceatlas2")) engine <- "ForceAtlas2"
  paste0(engine, if (!is.null(params$grid_size)) " · 密度图")
}
