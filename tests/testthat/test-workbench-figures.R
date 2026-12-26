for (file in c("app_validation", "app_adapters", "app_graph_builders", "app_compare_environment",
               "app_gallery_presets", "app_report_figures")) {
  sys.source(testthat::test_path("../../R", paste0(file, ".R")), envir = environment())
}
.ggnetview_backend <- asNamespace("ggNetView")

# Capture the mutable ggproto fields directly: a second R binding to the
# same object would mask an in-place edit to a layer or scale.
figure_state <- function(p) {
  list(layers = lapply(p$layers, function(l) list(class(l$geom), l$aes_params, l$data)),
       scales = lapply(p$scales$scales, function(s) list(s$aesthetics, s$name, s$breaks)))
}

test_that("report figures respect page bounds, the chosen image and panel geometry", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(x = mpg, y = wt)) + ggplot2::geom_point()
  q <- p + ggplot2::ggtitle("Second")
  run <- list(kind = "plot", plots = list(first = p, second = q), extras = list(width = 5, height = 8))
  f <- report_figure(run, 2)
  expect_identical(f$plot, q)
  expect_equal(f$width / f$height, 5 / 8)
  for (j in list(NA, 0, 1.1, 3, Inf, c(1, 2), "1")) expect_null(report_figure(run, j))
  expect_null(report_figure(list(kind = "topology")))
  for (kind in c("rmt", "magnify", "topology", "zipi", "attack", "compare", "grouped",
                 "standard", "adaptive", "module", "triple", "unknown")) {
    f <- report_figure(list(kind = kind, plots = list(p)))
    expect_true(f$width > 0 && f$width <= 6.42 && f$height > 0 && f$height <= 5.30 &&
                is.finite(f$scale) && f$scale > 0)
    expect_identical(f$plot, p)
    expect_null(f$note)
  }
  row <- patchwork::wrap_plots(p, p, p, nrow = 1)
  column <- patchwork::wrap_plots(p, p, p, ncol = 1)
  gallery <- list(kind = "gallery", params = list(recipe = "grouped_network_plot"), plots = list(row, column))
  wide <- report_figure(gallery)
  tall <- report_figure(gallery, 2)
  expect_identical(wide$plot, row)
  expect_identical(tall$plot, column)
  expect_gt(wide$width, wide$height)
  expect_lt(tall$width, tall$height)
  expect_lte(tall$height, 5.30)
  expect_equal(wide$width * wide$scale, 10.5)
})

test_that("topology curves require two matched series from one whole network", {
  t <- data.frame(Proportion.removed = rep(c(0.10, 0.50, 1), 2),
    remain.mean = c(0.75, 0.4, 0, 0.70, 0.3, 0), weighted = rep(c("weighted", "unweighted"), each = 3))
  run <- list(kind = "topology", tables = list(unrelated = mtcars, curves = t))
  p <- report_robustness_plot(run)
  expect_s3_class(p, "ggplot")
  expect_equal(p$data$fraction, t$Proportion.removed)
  expect_equal(p$data$remain, t$remain.mean)
  expect_equal(as.character(p$data$weight), rep(c("丰度加权", "不加权"), each = 3))
  expect_identical(run$tables$curves, t)
  expect_null(report_robustness_plot(list(kind = "sample_topology", tables = list(t))))
  expect_null(report_robustness_plot(list(kind = "topology")))
  for (bad in list(t[-1L, ], rbind(t, t), transform(t, Sample = "S1"),
                   transform(t, remain.mean = NA_real_), transform(t, Proportion.removed = 2))) {
    expect_null(report_robustness_plot(list(kind = "topology", tables = list(bad))))
  }
})

test_that("module labels use actual IDs and only move on a supported circle", {
  circle <- function(names, radius = 1) {
    angle <- seq_along(names) * 2 * pi / length(names)
    d <- data.frame(x = radius * cos(angle), y = radius * sin(angle), name = seq_along(names),
                    Modularity = names, .label_text = paste("Module", names))
    ggplot2::ggplot() +
      ggplot2::geom_point(data = d, ggplot2::aes(x = x, y = y), size = 6) +
      ggrepel::geom_text_repel(data = d, ggplot2::aes(x = x, y = y, label = .label_text))
  }
  figure <- function(p, layout = "circle")
    report_figure(list(kind = "module", params = list(layout = layout), plots = list(p)))
  for (names in list("7", as.character(1:16), c("East", "West", "南", "北"))) {
    p <- circle(names)
    state <- figure_state(p)
    f <- figure(p)
    d <- ggplot2::ggplot_build(f$plot)$data
    expected <- if (all(grepl("^[0-9]+$", names))) paste0("M", names) else names
    expect_identical(d[[3L]]$label, expected)
    expect_equal(d[[1L]]$x, p$layers[[1L]]$data$x)
    expect_identical(figure_state(p), state)
    expect_identical(figure(p, "fr")$plot, p)
  }
  p <- circle(c("A", "B", "C"), c(1, 1, 5))
  expect_identical(figure(p)$plot, p)
  long <- circle(c("Alpine grassland", "Mountain forest"))
  f <- figure(long)
  expect_match(f$note, "字号")
  expect_identical(f$plot$layers[[2L]]$data$.label_text, c("Alpine grassland", "Mountain forest"))
  expect_identical(long$layers[[2L]]$data$.label_text, c("Module Alpine grassland", "Module Mountain forest"))
  angle <- sort(report_module_angles(c(0, 0, 0.01, 2, 2 * pi - 0.02), 0.25) %% (2 * pi))
  expect_gte(min(diff(c(angle, angle[1] + 2 * pi))), 0.25 - 1e-8)
})

test_that("long heatmap labels clear cells and feature points without changing the source", {
  mat <- utils::read.csv(testthat::test_path("../../inst/extdata/phase2_example_matrix.csv"), row.names = 1)
  env <- gallery_environment_fixture(mat)$env
  result <- safe_environment_heatmap(env, t(mat), env_blocks = "Climate: temperature,pH\nWater: moisture",
                                    params = list(orientation = c("top_right", "bottom_right")))
  expect_true(result$ok, info = result$trace)
  p <- result$value$plot
  state <- figure_state(p)
  f <- report_figure(list(kind = "standard", plots = list(p)))
  layers <- f$plot$layers
  names <- Filter(function(l) report_layer_has(l, c("ID", "x_id", "y_id")), layers)
  ids <- Filter(function(l) report_layer_has(l, c("ID", "x", "y", "spec_block")) &&
                    inherits(l$geom, "GeomText"), layers)
  expect_setequal(unlist(lapply(names, function(l) as.character(l$data$ID))), colnames(env))
  expect_equal(names[[1L]]$aes_params$angle, 52)
  expect_lt(ids[[1L]]$aes_params$vjust, 0)
  expect_no_error(ggplot2::ggplot_build(f$plot))
  expect_identical(figure_state(p), state)
})

test_that("triple reports retain small-network labels and every point on crowded networks", {
  mat <- utils::read.csv(testthat::test_path("../../inst/extdata/phase2_example_matrix.csv"), row.names = 1)
  env <- gallery_environment_fixture(mat)$env
  for (n in c(6L, 21L)) {
    g <- igraph::make_ring(n)
    g <- igraph::set_vertex_attr(g, "name", value = paste0("OTU", seq_len(n)))
    g <- igraph::set_vertex_attr(g, "Modularity", value = rep(c("Moss", "Grass", "Tree"), length.out = n))
    g <- igraph::set_edge_attr(g, "weight", value = seq(0.4, 0.8, length.out = n))
    params <- list(feature_count = 2L, link_p_adjust = "BH")
    result <- suppressMessages(safe_environment_triple_heatmap(env, t(mat), g, params))
    expect_true(result$ok, info = result$trace)
    p <- result$value$plot
    state <- figure_state(p)
    run <- list(kind = "gallery", params = c(list(recipe = "triple_environment_heatmap"), params), plots = list(p))
    f <- report_figure(run)
    expect_equal(f$plot$scales$get_scales("linetype")$name, "P value (BH)")
    layers <- f$plot$layers
    nodes <- Filter(function(l) report_layer_has(l, c("node", "annotation")) &&
                      inherits(l$geom, "GeomPoint"), layers)
    expect_identical(nrow(nodes[[1L]]$data), n)
    expect_identical(nodes[[1L]]$data, p$data)
    center <- Filter(function(l) inherits(l$geom, "GeomLabelRepel"), layers)
    expect_setequal(center[[1L]]$data$node, names(result$value$experiment))
    if (n > 12L) {
      expect_match(f$note, "21 个节点.*2 个中心特征")
      expect_length(layers, length(p$layers) - 1L)
    } else {
      expect_null(f$note)
      expect_length(layers, length(p$layers))
    }
    expect_no_error(ggplot2::ggplot_build(f$plot))
    expect_identical(figure_state(p), state)
  }
})
