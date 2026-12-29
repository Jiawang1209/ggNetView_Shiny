# Run from the workbench root with the path to ggNetView-layouts/proof.
# Only read the supplied tables and fixtures. Re-plot with the editor's current
# adapter, checking coordinates before publishing any local preview assets.
args <- commandArgs(TRUE)
stopifnot(length(args) == 1L)
proof <- normalizePath(args[1], mustWork = TRUE)
read_fixture <- function(name) readRDS(file.path(proof, paste0(name, ".rds")))
read_table <- function(name) read.csv(file.path(proof, paste0(name, ".csv")), stringsAsFactors = FALSE)
setwd("inst/app")
source("global.R")
stopifnot(nzchar(Sys.which("cwebp")), requireNamespace("ragg", quietly = TRUE))
graphs <- c(read_fixture("samples"), list(large = read_fixture("network")))
stages <- read_table("stages")
positions <- read_fixture("stage-coordinates")
large <- read_table("full")
full_pos <- read_fixture("full-coordinates")
extra <- read_table("metrics")
extra_pos <- read_fixture("coordinates")
layouts <- unname(unlist(visual_lab_layout_choices()))
original_layouts <- setdiff(layouts, position_layouts)
stopifnot(setequal(original_layouts, unique(stages$layout)), setequal(names(positions), original_layouts),
          nrow(stages) == 5 * length(original_layouts), all(table(stages$layout, stages$stage) == 1L),
          identical(extra_pos$fr, full_pos$fr), identical(extra_pos$disk, full_pos$circlepack))
span <- function(d) max(diff(range(d$x)), diff(range(d$y)))
small_colors <- c("1"="#176FAB","4"="#E69C21","6"="#009A80","3"="#D44367","2"="#7C51B6")
large_colors <- setNames(c("#166EA5","#D18812","#00987D","#D94759","#7551AD","#009FBD","#B54585",
  "#548326","#E87336","#835139","#5559A2","#BF8923","#08776C","#9759AD","#90AA37","#AAB5C3"), c(1:15,"Others"))

# The settings correspond directly to editable controls. In particular, a
# recipe applied to another graph can keep all of its existing aesthetics.
style <- function(key, normal = FALSE) {
  big <- key == "large"
  tree <- key == "tree"
  colors <- if (tree) c("#647787", unname(small_colors[1:3])) else {
    keys <- names(preview_palette(as.character(igraph::V(graphs[[key]])$Modularity)))
    if (big) large_colors[keys] else small_colors[keys]
  }
  stopifnot(!anyNA(colors))
  list(palette = "custom", custom_palette = paste(colors, collapse = ", "),
       node_size = if (tree) "" else "Degree", fixed_size = 3,
       node_fill = if (tree) "node" else "Modularity", group_by = if (tree) "type" else "Modularity",
       point_size_min = if (normal) 1 else if (big) .67 else 1.7,
       point_size_max = if (normal) 5 else if (big) 2.4 else 5.8,
       border = TRUE, border_color = "#FFFFFF", stroke = if (normal) .3 else if (big) .07 else .14,
       node_alpha = 1, node_shape = "21", plot_line = TRUE, edge_color = "", edge_width = "",
       fixed_width = if (big) .15 else .24, linecolor = if (big) "#385875" else "#284D6F",
       linealpha = if (big) .19 else if (tree) .65 else .23, line_type = "1", curve = FALSE,
       pointlabel = "", module_outline = FALSE, add_group_outer = FALSE, show_labels = FALSE,
       drop_others = FALSE, hide_others = FALSE)
}

base <- function(id, mode, big) {
  fa <- id == "forceatlas2"
  k <- if (big) { if (id == "fr") 52 else 12 } else if (mode == "adjacent")
    switch(id, fr = 80, fr1 = 160, kk = 125, lgl = 209, nicely = 80, nicely1 = 80,
           randomly = 125, stress = 160, 60) else 12
  list(layout = id, seed = 1115, layout_module = if (mode == "auto") "order" else mode,
       center = mode != "adjacent", k_nn = k, scale = TRUE, inner_shrink = 1, node_add = 7,
       layout_r = 1, push_others_delta = 0, anchor_dist = 6, angle = 0, orientation = "up",
       iterations = if (fa) 800 else NA_real_, gravity = if (fa) .025 else 1, strong_gravity = fa,
       linlog = FALSE, scaling_ratio = 2, module_strength = 0, shrink = 1,
       jitter = FALSE, jitter_sd = .1, prevent_overlap = FALSE, overlap_mode = "fixed",
       overlap_padding = if (big) .19 else .28, overlap_span_mm = if (big) 173 else 135)
}

# The extra fr and disk originals coincide with the two full-network
# baselines above. Keep one selectable copy of each.
extras <- list(
  forceatlas2 = list(
    natural = list("仅避让", prevent_overlap = TRUE),
    guided = list("适度吸引", module_strength = .5, prevent_overlap = TRUE),
    firm = list("强吸引", module_strength = 1.25, prevent_overlap = TRUE),
    linlog = list("LinLog", linlog = TRUE, prevent_overlap = TRUE),
    normal_off = list("普通重力", prevent_overlap = FALSE),
    normal = list("普通重力 + 避让", prevent_overlap = TRUE)),
  pack = list(pack = list("仅收缩", shrink = .9),
    pack_new = list("收缩、吸引与避让", shrink = .9, module_strength = .5, prevent_overlap = TRUE)),
  gephi = list(rings = list("仅收缩", shrink = .9),
    rings_new = list("收缩、吸引与避让", shrink = .9, module_strength = .5, prevent_overlap = TRUE)),
  WGCNA = list(bubble = list("模块内部收缩", inner_shrink = .9),
    bubble_new = list("内部收缩、吸引与避让", inner_shrink = .9, module_strength = .5, prevent_overlap = TRUE)),
  fr = list(fr_new = list("吸引与避让", module_strength = .5, prevent_overlap = TRUE)),
  circlepack = list(disk_new = list("吸引与避让", module_strength = .5, prevent_overlap = TRUE))
)
small_set <- function(id) {
  grouped <- id %in% position_layouts
  # The new engines share the same 5-module input and cumulative controls.
  # Their coordinates and metrics are computed below using this release.
  counts <- stages[stages$layout == (if (grouped) "circle" else id), ]
  counts <- counts[order(counts$stage), ]
  coords <- positions[[id]]
  key <- counts$input[1]
  opts <- base(id, counts$layout_module[1], FALSE)
  if (id == "multipartite_linear") opts$anchor_dist <- 14
  labels <- c("原始布局", "模块吸引", "组内收缩", "位置抖动", "节点避让")
  views <- lapply(1:5, function(i) {
    opts$module_strength <- if (i >= 2) .5 else 0
    opts$shrink <- if (i >= 3) .9 else 1
    opts$jitter <- i >= 4
    if (grouped) opts$local_degree <- TRUE
    if (opts$jitter && !grouped) opts$jitter_sd <- span(coords[[3]]) * .005
    opts$prevent_overlap <- i == 5
    list(title = labels[i], settings = opts, overlaps = counts$overlaps[i],
         same = counts$same10[i], unchanged = isTRUE(counts$moved[i] == 0),
         coords = if (!grouped) coords[[i]])
  })
  list(key = key, views = views, style = if (id == "multipartite_linear") "columns" else key)
}
large_set <- function(id) {
  opts <- base(id, stages$layout_module[match(id, stages$layout)], TRUE)
  original <- full_pos[[id]]
  tweaks <- c(setNames(list(list("原始布局"), list("四项调整", module_strength = .5, shrink = .9,
    jitter = TRUE, jitter_sd = span(original) * .0015, prevent_overlap = TRUE)),
    c(id, paste0(id, "_four"))), extras[[id]])
  views <- lapply(seq_along(tweaks), function(i) {
    name <- names(tweaks)[i]
    normal <- name %in% c("normal", "normal_off")
    if (normal) opts <- modifyList(opts, list(gravity = 1, strong_gravity = FALSE, iterations = 1000,
      module_strength = .5, shrink = .9, overlap_padding = .1, overlap_span_mm = 180))
    metrics <- if (i <= 2) large else extra
    row <- metrics[metrics$view == name, ]
    stopifnot(nrow(row) == 1L)
    list(title = tweaks[[i]][[1]], settings = modifyList(opts, tweaks[[i]][-1]),
         normal = normal, overlaps = row$overlapping_pairs, same = row$same10,
         coords = if (i <= 2) full_pos[[name]] else extra_pos[[name]])
  })
  list(key = "large", views = views)
}

out <- tempfile("atlas-")
dir.create(out)
# The same strips provide both the thumbnails and the comparison frames.
styles <- setNames(lapply(names(graphs), style), names(graphs))
styles$normal <- style("large", TRUE)
styles$columns <- modifyList(styles[["5"]], list(point_size_min = .75, point_size_max = 2.1,
                                                 stroke = .08, fixed_width = .15, linealpha = .14))

render_set <- function(id, series) {
  big <- series$key == "large"
  graph <- graphs[[series$key]]
  n <- length(series$views)
  side <- if (big) 840L else 600L
  png <- tempfile(fileext = ".png")
  on.exit(unlink(png), add = TRUE)
  ragg::agg_png(png, width = side, height = side * n, background = "white",
                res = if (big) 117 else 105)
  device <- dev.cur()
  on.exit(if (device %in% dev.list()) dev.off(device), add = TRUE)
  grid::grid.newpage()
  for (i in seq_len(n)) {
    view <- series$views[[i]]
    if (id %in% position_layouts && view$settings$jitter)
      view$settings$jitter_sd <- .005 * contracted_span
    key <- if (isTRUE(view$normal)) "normal" else series$style %||% series$key
    params <- visual_lab_params(c(view$settings, styles[[key]]), graph)
    result <- suppressMessages(do.call(ggNetView::ggNetView, c(list(graph, return_layout = TRUE), params)))
    d <- result$layout_data$graph_ly_final
    ref <- view$coords
    stopifnot(nrow(d) == igraph::vcount(graph), all(is.finite(c(d$x, d$y))), !anyDuplicated(d$name))
    if (i == 3) contracted_span <- span(d)
    err <- NA_real_
    if (!is.null(ref)) {
      loc <- match(ref$name, d$name)
      stopifnot(!anyNA(loc), nrow(d) == nrow(ref))
      err <- max(abs(d$x[loc] - ref$x), abs(d$y[loc] - ref$y))
    }
    if (!big && i > 1) {
      j <- match(d$name, previous$name)
      view$unchanged <- all(sqrt((d$x - previous$x[j])^2 + (d$y - previous$y[j])^2) <= 1e-8 * span(d))
    }
    previous <- d
    expand <- expansion(mult = if (big) .025 else .04)
    p <- suppressMessages(result$plot + labs(title = NULL, subtitle = NULL) +
      theme(legend.position = "none", plot.margin = margin(0,0,0,0)) +
      scale_x_continuous(expand = expand) + scale_y_continuous(expand = expand))
    if (is.null(ref) || err > 1e-7 * span(d)) {
      points <- Filter(function(z) "shape" %in% names(z), ggplot_build(p)$data)[[1]]
      stopifnot(nrow(points) == nrow(d))
      radii <- (points$size + points$stroke) / 2
      distances <- as.matrix(dist(points[, c("x", "y")])) * view$settings$overlap_span_mm / span(points)
      view$overlaps <- sum(lower.tri(distances) & distances < outer(radii, radii, "+") - 1e-5)
      if (series$key != "tree") {
        groups <- as.character(d$Modularity)
        near <- FNN::get.knn(as.matrix(d[, c("x", "y")]), k = 10)$nn.index
        keep <- if (big) groups != "Others" else rep(TRUE, nrow(d))
        view$same <- 100 * mean((matrix(groups[near], nrow(d)) == groups)[keep, , drop = FALSE])
      }
    }
    print(p, vp = grid::viewport(y = 1 - (i - .5) / n, height = 1 / n, clip = "on"))
    view$coords <- NULL
    series$views[[i]] <- view
    message(id, " / ", series$key, " / ", view$title, " deviation ", signif(err, 3))
  }
  dev.off(device)
  series$image <- paste0(id, if (big) "-large", ".webp")
  stopifnot(system2("cwebp", c("-quiet", "-q", "87", shQuote(png), "-o",
    shQuote(file.path(out, series$image)))) == 0)
  series
}
build <- function(id) {
  item <- list(small = render_set(id, small_set(id)))
  if (id %in% names(extras)) item$large <- render_set(id, large_set(id))
  item
}
# Stage generated files outside the app until all checks have passed.
catalog <- setNames(lapply(layouts, build), layouts)
dir.create("www/atlas", showWarnings = FALSE)
stopifnot(all(file.copy(list.files(out, full.names = TRUE), "www/atlas", overwrite = TRUE)))
saveRDS(list(catalog = catalog, graphs = graphs, styles = styles), "../extdata/layout_atlas.rds",
        compress = "xz")
