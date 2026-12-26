# Word uses smaller copies of completed plots. ggproto layers and scales
# are reference objects, so never assign into a stored layer or scale.
report_layer_has <- function(layer, fields) {
  is.data.frame(layer$data) && nrow(layer$data) > 0 && all(fields %in% names(layer$data))
}

report_layer_size <- function(layer, size, ...) {
  ggplot2::ggproto(NULL, layer,
    aes_params = utils::modifyList(layer$aes_params, list(size = size, ...)))
}

# Only modify recognised v0.3.0 heatmap text. Long horizontal variable
# labels need extra space outside the cells, especially with top legends.
report_heatmap_text <- function(plot) {
  layers <- plot$layers
  top <- bottom <- 0
  blocks <- 0L
  for (i in seq_along(layers)) {
    l <- layers[[i]]
    if (!inherits(l$geom, "GeomText")) next
    if (report_layer_has(l, c("ID", "x_id", "y_id", "orientation"))) {
      blocks <- blocks + 1L
      width <- max(0, nchar(as.character(l$data$ID), type = "width"), na.rm = TRUE)
      if (width < 5L) next
      below <- all(startsWith(as.character(l$data$orientation), "bottom"))
      margin <- max(0, min(75, 4.5 * width - 12))
      if (below) bottom <- max(bottom, margin) else top <- max(top, margin)
      layers[[i]] <- report_layer_size(l, 3.3, angle = 52, hjust = if (below) 1 else 0,
                                       vjust = if (below) 0.5 else 0)
    } else if (report_layer_has(l, c("Type", "x_type", "y_type", "orientation"))) {
      if (any(nchar(as.character(l$data$Type), type = "width") >= 5L, na.rm = TRUE))
        layers[[i]] <- report_layer_size(l, 3.3)
    } else if (report_layer_has(l, c("ID", "x", "y", "spec_block"))) {
      layers[[i]] <- report_layer_size(l, 3.5, vjust = -1)
    }
  }
  if (!blocks) return(plot)
  plot$layers <- layers
  plot + ggplot2::theme(legend.title.position = "top",
    legend.key.width = grid::unit(if (blocks <= 2L) 9 else 6, "mm"),
    legend.key.height = grid::unit(5, "mm"),
    legend.margin = ggplot2::margin(3, 3, 3, 3), legend.spacing.x = grid::unit(4, "mm"),
    legend.box.margin = ggplot2::margin(0, 0, top, 0), legend.text = ggplot2::element_text(size = 9),
    plot.margin = ggplot2::margin(10, 14, 10 + bottom, 14))
}

# Unwrap at the widest empty arc, then keep neighbouring labels in their
# original circular order with a minimum gap. No pairwise distance matrix.
report_module_angles <- function(angle, gap) {
  n <- length(angle)
  if (n <= 1L) return(angle)
  turn <- 2 * pi
  x <- angle %% turn
  sorted <- order(x)
  cut <- which.max(diff(c(x[sorted], min(x) + turn)))
  index <- sorted[(seq_len(n) + cut - 1L) %% n + 1L]
  origin <- x[index[1]]
  offset <- (seq_len(n) - 1L) * gap
  fit <- stats::isoreg((x[index] - origin) %% turn - offset)$yf
  room <- (turn - n * gap) / 2
  mid <- mean(range(fit))
  x[index] <- origin + offset + pmax(mid - room, pmin(fit, mid + room))
  x
}

report_module_figure <- function(plot) {
  layers <- plot$layers
  labels <- which(vapply(layers, function(l) inherits(l$geom, "GeomTextRepel") &&
    report_layer_has(l, c(".label_text", "Modularity")), logical(1)))
  points <- which(vapply(layers, function(l) inherits(l$geom, "GeomPoint") &&
    report_layer_has(l, c("x", "y", "name", "Modularity")), logical(1)))
  if (length(labels) != 1L || length(points) != 1L) return(NULL)
  lab <- as.character(layers[[labels]]$data$Modularity)
  xy <- layers[[points]]$data
  if (anyNA(lab) || any(!nzchar(lab)) || anyDuplicated(lab) ||
      !is.numeric(xy$x) || !is.numeric(xy$y)) return(NULL)
  # The radial labels only apply to a single circle centred at the origin.
  radii <- sqrt(xy$x^2 + xy$y^2)
  if (!all(is.finite(radii))) return(NULL)
  radius <- stats::median(radii)
  if (radius <= 0 || max(abs(radii - radius)) > radius * 0.01) return(NULL)
  ids <- as.character(xy$Modularity)
  if (anyNA(ids) || !all(lab %in% ids)) return(NULL)
  totals <- rowsum(cbind(xy$x, xy$y, 1), ids, reorder = FALSE)[lab, , drop = FALSE]
  centers <- totals[, 1:2, drop = FALSE] / totals[, 3]
  if (any(!is.finite(centers))) return(NULL)
  # A module spanning the entire circle has no unique mean angle.
  if (length(lab) > 1L && any(rowSums(centers^2) < (radius / 4)^2)) return(NULL)
  angle <- if (length(lab) == 1L) pi else atan2(centers[, 2], centers[, 1])
  display <- if (all(grepl("^[0-9]+$", lab))) paste0("M", lab) else lab
  gap <- max(0.21, max(nchar(display, type = "width")) * 0.075)
  compact <- gap > 0.65 || length(lab) * gap > 2 * pi
  # For long labels keep the original identifiers. Shrink the existing
  # repelled labels instead of introducing ambiguous abbreviations.
  if (compact) {
    layer <- layers[[labels]]
    data <- layer$data
    data$.label_text <- lab
    layers[[labels]] <- ggplot2::ggproto(NULL, report_layer_size(layer, 3, segment.size = 0.35),
                                        data = data)
    plot$layers <- layers
    return(list(plot = plot, note = "模块名称沿用原始标签，字号已缩小。"))
  }
  a <- report_module_angles(angle, gap)
  d <- data.frame(x0 = 1.05 * radius * cos(angle), y0 = 1.05 * radius * sin(angle),
                  x1 = 1.28 * radius * cos(a), y1 = 1.28 * radius * sin(a), label = display)
  layers[[points]] <- report_layer_size(layers[[points]], max(0.8, min(2.5, 215 / nrow(xy))))
  plot$layers <- layers[-labels]
  # Remove the obsolete label guide only when no other layer shares it.
  if (!any(vapply(plot$layers, function(l) "colour" %in% names(l$mapping), logical(1)))) {
    plot$scales <- plot$scales$clone()
    plot$scales$scales <- Filter(function(s) !identical(s$aesthetics, "colour"), plot$scales$scales)
  }
  plot <- plot +
    ggplot2::geom_segment(data = d, ggplot2::aes(x = x0, y = y0, xend = x1, yend = y1),
      inherit.aes = FALSE, linewidth = 0.35, colour = "#64748b") +
    ggplot2::geom_label(data = d, ggplot2::aes(x = x1, y = y1, label = label), inherit.aes = FALSE,
      linewidth = 0, label.padding = grid::unit(0.11, "lines"), colour = "#15263e",
      fill = "white", fontface = "bold", size = 3.5) +
    ggplot2::theme(plot.margin = ggplot2::margin(10, 14, 10, 14))
  list(plot = plot, note = if (!identical(display, lab)) "圆周上的 M 后接原始模块编号。")
}

report_triple_figure <- function(plot, link_adjust = NULL) {
  if (!inherits(plot, "ggraph")) return(NULL)
  layers <- plot$layers
  links <- Filter(function(l) report_layer_has(l, c("Experiment", "Sample", "Pvalue")), layers)
  nodes <- which(vapply(layers, function(l) inherits(l$geom, "GeomPoint") &&
    report_layer_has(l, c("node", "annotation", "x", "y")), logical(1)))
  if (!length(links) || length(nodes) != 1L) return(NULL)
  centers <- unique(as.character(links[[1L]]$data$Experiment))
  data <- layers[[nodes]]$data
  ids <- as.character(data$node)
  modules <- unique(as.character(data$annotation))
  if (anyNA(centers) || anyNA(modules) || anyNA(ids) || anyDuplicated(ids) ||
      any(!nzchar(ids)) || any(!nzchar(modules)) ||
      !all(centers %in% ids) || length(centers) >= length(ids)) return(NULL)
  outer <- setdiff(ids, centers)
  crowded <- length(outer) > 12L || sum(nchar(outer, type = "width")) > 90L
  hidden <- integer()
  for (i in seq_along(layers)) {
    layer <- layers[[i]]
    if (report_layer_has(layer, c("node", "annotation", "x", "y"))) {
      hub <- as.character(layer$data$node) %in% centers
      if (inherits(layer$geom, "GeomText")) {
        if (all(hub)) {
          if (!setequal(layer$data$node, centers)) return(NULL)
          long <- max(nchar(centers, type = "width")) > 8L || length(centers) > 4L
          layers[[i]] <- ggrepel::geom_label_repel(data = as.data.frame(layer$data),
            ggplot2::aes(x = x, y = y, label = node), inherit.aes = FALSE,
            nudge_y = 0.78, size = if (long) 3 else 3.45, seed = 1L, max.overlaps = Inf,
            min.segment.length = if (long) 0 else Inf, segment.colour = "#64748b",
            fontface = "bold", colour = "#15263e", fill = "white", label.size = 0,
            label.padding = grid::unit(0.1, "lines"))
        } else if (any(hub)) {
          return(NULL)
        } else if (crowded) {
          hidden <- c(hidden, i)
        } else {
          layers[[i]] <- ggrepel::geom_text_repel(data = as.data.frame(layer$data),
            ggplot2::aes(x = x, y = y, label = node), inherit.aes = FALSE,
            point.padding = grid::unit(3, "mm"), size = 3.1, seed = 1L, max.overlaps = Inf)
        }
      } else if (i == nodes) {
        size <- ifelse(hub, max(3, min(6.2, 36 / length(centers))),
                       max(0.75, min(5, 225 / length(outer))))
        layers[[i]] <- report_layer_size(layer, size, stroke = 0.35)
      }
    } else if (report_layer_has(layer, c("Pvalue", "ID2", "Type2"))) {
      layers[[i]] <- report_layer_size(layer, 3.2)
    } else if (report_layer_has(layer, c("Experiment", "Sample")) && inherits(layer$geom, "GeomPoint")) {
      layers[[i]] <- report_layer_size(layer, 3.4)
    } else if (report_layer_has(layer, c("x_lab", "y_lab"))) {
      layers[[i]] <- report_layer_size(layer, 3.55)
    }
  }
  plot$layers <- if (length(hidden)) layers[-hidden] else layers
  plot$scales <- plot$scales$clone()
  p_title <- if (length(link_adjust) == 1L && link_adjust %in% setdiff(stats::p.adjust.methods, "none"))
    paste0("P value (", link_adjust, ")") else "P value"
  for (s in plot$scales$scales) {
    if (any(s$aesthetics %in% c("fill", "shape")) && all(grepl("^[0-9]+$", modules))) {
      s$breaks <- modules[order(as.numeric(modules))]
    }
    if (identical(s$aesthetics, "fill_ggnewscale_2")) s$name <- "Environment r"
    if (identical(s$aesthetics, "colour")) s$name <- "Feature–environment r"
    if (identical(s$aesthetics, "linetype")) s$name <- p_title
  }
  columns <- ceiling(length(modules) / 8)
  omit <- columns > 3L || max(nchar(modules, type = "width")) * columns > 25L
  env_width <- max(0, nchar(as.character(links[[1L]]$data$Sample), type = "width"), na.rm = TRUE)
  margin <- min(85, max(18, env_width * 5.5))
  plot <- plot + ggplot2::guides(
    fill = if (omit) "none" else ggplot2::guide_legend(title = "Module", ncol = columns, order = 1,
      override.aes = list(size = 3.9)),
    shape = if (omit) "none" else ggplot2::guide_legend(title = "Module", ncol = columns, order = 1),
    edge_width = "none", linewidth = "none", size = "none",
    edge_colour = ggraph::guide_edge_colourbar(title = "Edge weight", direction = "horizontal",
      order = 2, title.position = "top",
      theme = ggplot2::theme(legend.key.width = grid::unit(38, "mm"),
                             legend.key.height = grid::unit(3.5, "mm")))) +
    ggplot2::theme(legend.position = "right", legend.box = "vertical",
      legend.key.height = grid::unit(5.5, "mm"), legend.key.width = grid::unit(5.5, "mm"),
      legend.key.spacing.y = grid::unit(1.1, "mm"),
      legend.text = ggplot2::element_text(size = 9.5), legend.title = ggplot2::element_text(size = 10),
      legend.box.margin = ggplot2::margin(0, 4, 0, margin), legend.margin = ggplot2::margin(3, 1, 3, 1),
      plot.margin = ggplot2::margin(max(10, margin - 20), 8, 10, 10))
  note <- c(if (length(hidden)) sprintf("保留全部 %d 个节点，仅标注 %d 个中心特征。", length(ids), length(centers)),
            if (omit) "模块图例过长，图中仅用节点颜色区分模块。")
  list(plot = plot, note = if (length(note)) paste(note, collapse = ""))
}

report_figure_kind <- function(run) {
  kind <- run$kind
  if (!is.character(kind) || length(kind) != 1L || is.na(kind)) return("other")
  if (!identical(kind, "gallery")) return(kind)
  recipe <- run$params$recipe
  if (!is.character(recipe) || length(recipe) != 1L) return("other")
  switch(recipe,
    network_plot_circle = , multi_omics_network = , multi_omics_double_matrix = "plot",
    grouped_network_plot = "grouped", multi_network_compare = "compare",
    environment_heatmap = , multi_omics_environment_blocks = ,
    environment_collapsed_core = , environment_arc_collapsed_core = "standard",
    triple_environment_heatmap = "triple", "other")
}

# Word width and the ggplot device dimensions in inches. Let ggplot draw
# legends and text at their designed size before fitting the image to Word.
report_figure_size <- function(run, kind, plot) {
  size <- switch(kind,
    plot = c(5.94, 8.3, 6.2), rmt = c(6.35, 8.2, 4),
    magnify = c(6.35, 9.6, 6), topology = c(6.38, 8.5, 3.8),
    zipi = c(5.4, 8, 5.6), attack = c(6.35, 8, 4.4),
    compare = c(6.15, 10.2, 6.5), grouped = c(6.35, 10.5, 5),
    standard = , adaptive = c(5.4, 10, 7.2), module = c(4.96, 10, 7.2),
    triple = c(5.85, 10, 7.2), c(6, 9, 6.2))
  valid <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x > 0
  if (kind == "plot" && valid(run$extras$width) && valid(run$extras$height)) {
    aspect <- max(0.55, min(2.6, run$extras$width / run$extras$height))
    size[2L] <- min(size[2L], 7.5 * aspect)
    size[3L] <- size[2L] / aspect
  } else if (kind == "compare" && identical(run$params$group_layout, "column")) {
    size[2:3] <- c(7.5, 9.5)
  }
  if (inherits(plot, "patchwork") && kind != "magnify") {
    # Honour explicit rows/columns. patchwork stores the final panel in
    # the plot itself and the preceding panels in patches$plots.
    layout <- plot$patches$layout
    n <- length(plot$patches$plots) + 1L
    nr <- layout$nrow
    nc <- layout$ncol
    if (!valid(nc)) nc <- if (valid(nr)) ceiling(n / nr) else ceiling(sqrt(n))
    if (!valid(nr)) nr <- ceiling(n / nc)
    aspect <- max(0.65, min(2.55, if (nr == 1L) max(1.15, 0.7 * nc) else nc / nr))
    w <- min(10.5, 10.5 * aspect)
    size <- c(6.35, w, w / aspect)
  }
  width <- min(6.42, size[1L], 5.30 * size[2L] / size[3L])
  list(width = width, height = min(5.30, width * size[3L] / size[2L]), scale = size[2L] / width)
}

report_figure <- function(run, j = 1L) {
  if (!is.numeric(j) || length(j) != 1L || !is.finite(j) || j < 1 ||
      j > length(run$plots) || j != floor(j)) return(NULL)
  plot <- run$plots[[j]]
  if (is.null(plot)) return(NULL)
  kind <- report_figure_kind(run)
  size <- report_figure_size(run, kind, plot)
  adjusted <- NULL
  if (inherits(plot, "ggplot") && !inherits(plot, "patchwork")) {
    # Snapshots produced with another backend or layout keep their
    # original figure if we cannot identify the exact layers to style.
    adjusted <- tryCatch(switch(kind,
      standard = , adaptive = list(plot = report_heatmap_text(plot)),
      module = if (is.null(run$params$layout) || identical(run$params$layout, "circle")) {
        result <- report_module_figure(plot)
        if (!is.null(result)) result$plot <- report_heatmap_text(result$plot)
        result
      },
      triple = report_triple_figure(plot, run$params$link_p_adjust), NULL), error = function(e) NULL)
  }
  if (!is.null(adjusted)) plot <- adjusted$plot
  c(list(plot = plot), size, list(note = adjusted$note))
}

# Robustness is already estimated in the topology analysis. Render the
# paired series as saved, without averaging samples or rerunning simulations.
report_robustness_plot <- function(run) {
  if (!identical(run$kind, "topology")) return(NULL)
  fields <- c("Proportion.removed", "remain.mean", "weighted")
  tables <- Filter(function(tb) is.data.frame(tb) && !"Sample" %in% names(tb) &&
    all(fields %in% names(tb)), run$tables)
  if (length(tables) != 1L) return(NULL)
  tb <- tables[[1L]]
  fraction <- tb$Proportion.removed
  remain <- tb$remain.mean
  series <- as.character(tb$weighted)
  levels <- c("weighted", "unweighted")
  if (!is.numeric(fraction) || !is.numeric(remain) || !setequal(series, levels) ||
      any(!is.finite(fraction) | fraction < 0 | fraction > 1) ||
      any(!is.finite(remain) | remain < 0 | remain > 1)) return(NULL)
  x <- fraction[series == levels[1L]]
  y <- fraction[series == levels[2L]]
  if (length(x) < 2L || anyDuplicated(x) || anyDuplicated(y) || !setequal(x, y)) return(NULL)
  df <- data.frame(fraction, remain,
                   weight = factor(series, levels = levels, labels = c("丰度加权", "不加权")))
  family <- switch(Sys.info()[["sysname"]], Darwin = "PingFang SC", Windows = "Microsoft YaHei", "sans")
  ggplot2::ggplot(df, ggplot2::aes(x = fraction, y = remain, colour = weight, shape = weight)) +
    ggplot2::geom_line(linewidth = 0.85) + ggplot2::geom_point(size = 2.5) +
    ggplot2::scale_x_continuous(labels = scales::label_percent(accuracy = 1), breaks = seq(0, 1, 0.1)) +
    ggplot2::scale_y_continuous(labels = scales::label_percent(accuracy = 1), breaks = seq(0, 1, 0.2)) +
    ggplot2::scale_colour_manual(values = c("#AC147C", "#167768")) +
    ggplot2::labs(x = "随机移除比例", y = "平均存留比例") +
    ggplot2::theme_minimal(base_size = 13.5, base_family = family) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(), panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = "#E8E3E8"),
      plot.margin = ggplot2::margin(7, 12, 5, 5), legend.position = "top",
      legend.title = ggplot2::element_blank(), axis.title.x = ggplot2::element_text(margin = ggplot2::margin(t = 8)),
      axis.title.y = ggplot2::element_text(margin = ggplot2::margin(r = 8)),
      axis.text = ggplot2::element_text(colour = "#392F37"), legend.key.width = grid::unit(2, "lines"))
}
