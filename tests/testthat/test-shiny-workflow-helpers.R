source(testthat::test_path("../../R/app_theme.R"))
source(testthat::test_path("../../R/app_layout_controls.R"))
source(testthat::test_path("../../R/app_analysis_exports.R"))
source(test_path("../../R/app_validation.R"))
source(test_path("../../R/app_registry.R"))
source(test_path("../../inst/app/modules/mod_data_hub.R"))

test_that("example matrix path resolves", {
  path <- app_example_matrix_path()
  expect_true(file.exists(path))
  expect_match(path, "example_matrix[.]csv$")
})

test_that("preview table limits rows and columns", {
  x <- data.frame(a = 1:20, b = 21:40, c = 41:60)
  preview <- preview_table(x, max_rows = 5, max_cols = 2)
  expect_equal(nrow(preview), 5L)
  expect_equal(ncol(preview), 2L)
  expect_equal(names(preview), c("a", "b"))
})

test_that("object names are normalized and made unique", {
  registry <- registry_new()
  registry_add(registry, name = "example_matrix", type = "matrix", data = matrix(1, nrow = 1))
  registry_add(registry, name = "example_matrix_2", type = "matrix", data = matrix(1, nrow = 1))

  expect_equal(normalize_object_name("  ", fallback = "uploaded_matrix"), "uploaded_matrix")
  expect_equal(normalize_object_name("bad name.csv"), "bad_name.csv")
  expect_equal(unique_registry_name(registry, "example_matrix"), "example_matrix_3")
})

test_that("validated upload values reject invalid matrix previews", {
  invalid <- matrix(1:4, nrow = 2, dimnames = list(c("sample", "sample"), c("a", "b")))
  prepared <- validated_upload_value(invalid)

  expect_equal(prepared$type, "matrix")
  expect_false(prepared$validation$ok)
})

source(test_path("../../R/app_graph_builders.R"))
source(test_path("../../inst/app/modules/mod_graph_builder.R"))
source(test_path("../../inst/app/modules/mod_rmt_builder.R"))

test_that("graph builder params match ggNetView matrix workflow", {
  params <- graph_builder_params(
    builder = "matrix",
    method = "cor",
    cor_method = "pearson",
    proc = "none",
    r_threshold = 0.1,
    p_threshold = 1,
    module_method = "Fast_greedy"
  )

  expect_equal(params$transfrom.method, "none")
  expect_equal(params$method, "cor")
  expect_equal(params$cor.method, "pearson")
  expect_equal(params$proc, "none")
  expect_equal(params$r.threshold, 0.1)
  expect_equal(params$p.threshold, 1)
  expect_equal(params$module.method, "Fast_greedy")
})

test_that("graph builder params are empty for edge table builder", {
  params <- graph_builder_params(builder = "edge_table")
  expect_equal(params$module.method, "Fast_greedy")
})

test_that("graph builder params keep module method for supported builders", {
  supported <- c("edge_table", "adjacency", "double_matrix", "multi_matrix", "consensus")

  for (builder in supported) {
    params <- graph_builder_params(builder = builder, module_method = "Walktrap")
    expect_equal(params$module.method, "Walktrap", info = builder)
  }
})

test_that("graph builder registry params keep replay metadata", {
  params <- graph_builder_registry_params(
    builder = "double_matrix",
    params = list(method = "cor"),
    source_ids = c("obj_0001", "obj_0002"),
    module_id = "obj_0003"
  )

  expect_equal(params$builder, "double_matrix")
  expect_equal(params$source_ids, c("obj_0001", "obj_0002"))
  expect_equal(params$module_id, "obj_0003")
  expect_equal(params$method, "cor")
})

test_that("graph builder validates source type matches", {
  expect_equal(
    unname(builder_choices_for_type(NULL)),
    unname(graph_builder_modes())
  )
  expect_true(builder_matches_source_type("matrix", "matrix"))
  expect_false(builder_matches_source_type("matrix_rmt", "matrix"))
  expect_true(builder_matches_source_type("double_matrix", "matrix"))
  expect_true(builder_matches_source_type("multi_matrix", "matrix"))
  expect_true(builder_matches_source_type("adjacency", "adjacency"))
  expect_true(builder_matches_source_type("edge_table", "edge_table"))
  expect_true(builder_matches_source_type("wgcna_tom", "wgcna_tom"))
  expect_true(builder_matches_source_type("consensus", "graph"))
  expect_false(builder_matches_source_type("matrix", "edge_table"))
  expect_false(builder_matches_source_type("edge_table", "matrix"))
  expect_false(builder_matches_source_type("Louvain", "matrix"))
})

test_that("RMT builder owns RMT graph parameters", {
  params <- rmt_builder_params(
    method = "WGCNA",
    cor_method = "spearman",
    proc = "BH",
    r_threshold = 0.7,
    p_threshold = 0.05,
    module_method = "Walktrap",
    transform_method = "scale"
  )

  expect_equal(params$method, "WGCNA")
  expect_equal(params$cor.method, "spearman")
  expect_equal(params$proc, "BH")
  expect_equal(params$r.threshold, 0.7)
  expect_equal(params$p.threshold, 0.05)
  expect_equal(params$module.method, "Walktrap")
  expect_equal(params$transfrom.method, "scale")
})

source(test_path("../../inst/app/modules/mod_topology_results.R"))

test_that("topology robustness table extracts optional robustness payload", {
  robustness <- data.frame(step = 1:3, score = c(1, 0.7, 0.2))
  payload <- list(
    topology = data.frame(metric = "nodes", value = 3),
    Robustness = robustness
  )

  expect_equal(topology_robustness_table(payload), robustness)
  expect_equal(topology_robustness_table(data.frame(a = 1)), data.frame())
})

test_that("empty result table is safe for stale topology clearing", {
  empty <- empty_result_table()
  expect_s3_class(empty, "data.frame")
  expect_equal(nrow(empty), 0L)
})

source(test_path("../../inst/app/modules/mod_visual_lab.R"))

source(test_path("../../inst/app/modules/mod_landing.R"))
visual_fixture <- readRDS(test_path("../../inst/extdata/workbench_demo.rds"))$graph

test_that("Visual Lab sends v0.5.0 native mappings, scales and scoped geometry", {
  settings <- list(layout = "WGCNA", group_by = "Modularity", node_size = "Degree",
    layout_module = "adjacent", show_labels = TRUE, label_layout = "label_circle",
    label_wrap_width = 24, label_outer_pad = 0.6, bandwidth_scale = 1.2,
    point_size_min = 2, point_size_max = 12, add_group_outer = TRUE,
    seed = 42, node_add = 9, layout_r = 1.5, shrink = 0.8, inner_shrink = 0.65, k_nn = 6,
    push_others_delta = 0.25, jitter = TRUE, jitter_sd = 0.03, plot_line = TRUE, curve = TRUE,
    curvature = 0.35, linealpha = 0, edge_color = "corr_direction", edge_width = "weight",
    pointlabel = "top3", pointlabelsize = 4, angle = 5, module_outline = TRUE, outline_method = "kde")
  params <- visual_lab_params(settings, visual_fixture)
  expect_true(all(names(params) %in% names(formals(ggNetView::ggNetView))))
  expect_true(all(c("layout_module", "node_size_range", "module_outline_method", "edge_color") %in% names(params)))
  expect_equal(params$node_size_range, c(2, 12))
  expect_equal(params$module_label_layout, "label_circle")
  expect_equal(params$module_outline_bandwidth, 1.2)
  expect_equal(params$module_label_pad, 0.6)
  expect_equal(params$module_label_wrap, 24)
  expect_true(params$module_label)
  expect_true(params$network_outline)
  expect_true(params$node_jitter)
  expect_equal(params$node_jitter_sd, 0.03)
  expect_equal(params$angle, 5 * pi / 180)
  expect_equal(params$edge_curvature, 0.35)
  expect_equal(params$edge_alpha, 0)
  expect_equal(params$edge_color, "corr_direction")
  expect_equal(params$edge_width, "weight")
  expect_equal(params$node_label, "top3")
  expect_equal(params$node_label_size, 4)
  for (key in c("layout", "layout_module", "seed", "node_add", "shrink", "inner_shrink", "k_nn", "push_others_delta"))
    expect_equal(params[[key]], settings[[key]])
})

test_that("invalid node ranges, labels and colors produce useful errors", {
  expect_error(visual_lab_params(list(point_size_min = 4, point_size_max = 1), visual_fixture), "尺寸")
  expect_error(visual_lab_params(list(pointlabel = "top0"), visual_fixture), "topN")
  expect_error(visual_lab_params(list(linecolor = "not_a_color"), visual_fixture), "颜色")
  expect_equal(visual_lab_plot_dimension(Inf, 9), 9)
  expect_equal(visual_lab_plot_dimension(999, 9), 30)
})

test_that("layout constraints and exported script preserve actual arguments", {
  params <- visual_lab_params(list(layout = "multirings", layout_module = "random", node_size = "Degree"), visual_fixture)
  expect_equal(params$layout_module, "order")
  expr <- parse(text = visual_lab_code(params))
  expect_equal(eval(expr[[2]]), Filter(Negate(is.null), params))
  expect_equal(length(params$node_fill_values), length(unique(igraph::V(visual_fixture)$Modularity)))
})

test_that("visual lab exposes manual layout families", {
  choices <- visual_lab_layout_choices()
  flattened <- unname(unlist(choices))

  expect_true(all(c(
    "gephi",
    "circle_outline",
    "square2",
    "rectangle_outline",
    "rightiso_layers",
    "diamond",
    "circular_modules_gephi_layout",
    "circular_modules_equal_petal_layout",
    "circular_modules_star_layout",
    "consensus_module_equal_gephi",
    "bipartite_gephi_layout",
    "tripartite_equal_gephi_layout",
    "WGCNA"
  ) %in% flattened))
})

source(test_path("../../R/app_exports.R"))
source(test_path("../../inst/app/modules/mod_export_center.R"))

test_that("registry manifest captures export metadata", {
  registry <- registry_new()
  registry_add(registry, name = "m", type = "matrix", data = matrix(1, nrow = 1), source = "unit")
  registry_add(registry, name = "g", type = "graph", data = list(), source = "obj_1", params = list(builder = "matrix"))

  manifest <- registry_manifest(registry)

  expect_true(all(c("id", "name", "type", "source", "created_at") %in% names(manifest)))
  expect_equal(nrow(manifest), 2L)
})

test_that("registry manifest keeps empty schema", {
  manifest <- registry_manifest(registry_new())

  expect_equal(names(manifest), c("id", "name", "type", "source", "created_at"))
  expect_equal(nrow(manifest), 0L)
})

test_that("plot downloads are limited to plot objects", {
  expect_true(is_plot_item(list(type = "plot")))
  expect_false(is_plot_item(list(type = "matrix")))
  expect_false(is_plot_item(NULL))

  expect_null(plot_download_controls(list(type = "matrix")))
  expect_s3_class(plot_download_controls(list(type = "plot")), "shiny.tag.list")
})

test_that("object download controls use explicit selected-object labels", {
  controls <- object_download_controls()
  text <- paste(capture.output(print(controls)), collapse = "\n")

  expect_s3_class(controls, "shiny.tag.list")
  expect_match(text, "当前对象")
  expect_match(text, "download_rds")
  expect_match(text, "对象 RDS")
  expect_match(text, "download_csv")
  expect_match(text, "表格 CSV")
  expect_match(text, "download_params")
  expect_match(text, "参数 JSON")
})

test_that("type download controls expose graph exports", {
  controls <- type_download_controls(list(type = "graph"))
  text <- paste(capture.output(print(controls)), collapse = "\n")

  expect_s3_class(controls, "shiny.tag.list")
  expect_match(text, "网络数据")
  expect_match(text, "download_nodes_csv")
  expect_match(text, "节点 CSV")
  expect_match(text, "download_edges_csv")
  expect_match(text, "连边 CSV")
  expect_match(text, "download_adjacency_csv")
  expect_match(text, "邻接矩阵 CSV")
})

test_that("type download controls group plot exports separately", {
  controls <- type_download_controls(list(type = "plot"))
  text <- paste(capture.output(print(controls)), collapse = "\n")

  expect_s3_class(controls, "shiny.tag.list")
  expect_match(text, "图形文件")
  expect_match(text, "download_png")
  expect_match(text, "PNG")
  expect_match(text, "download_pdf")
  expect_match(text, "PDF")
})

test_that("workflow download controls use workflow-level labels", {
  controls <- workflow_download_controls()
  text <- paste(capture.output(print(controls)), collapse = "\n")

  expect_s3_class(controls, "shiny.tag.list")
  expect_match(text, "会话与工作流")
  expect_match(text, "download_manifest")
  expect_match(text, "对象清单 CSV")
  expect_match(text, "download_workflow_manifest")
  expect_match(text, "工作流 JSON")
})

test_that("export center summarizes the selected object and formats", {
  item <- list(
    id = "obj_0009",
    name = "gallery_matrix_graph",
    type = "graph",
    source = "gallery_matrix",
    summary = list(nodes = 6L, edges = 4L),
    params = list(builder = "matrix", recipe = "network_plot_circle")
  )

  summary <- export_object_summary(item)
  expect_true(all(c("field", "value") %in% names(summary)))
  expect_true(any(summary$field == "Type" & summary$value == "graph"))
  expect_true(any(summary$field == "Source" & summary$value == "gallery_matrix"))
  expect_true(any(summary$field == "Formats" & grepl("Nodes CSV", summary$value, fixed = TRUE)))
  expect_true(any(summary$field == "Parameters" & grepl("builder", summary$value, fixed = TRUE)))

  empty_summary <- export_object_summary(NULL)
  expect_equal(nrow(empty_summary), 0L)
})

test_that("ForceAtlas2 arguments are scoped and can be rerun with fixed or automatic spacing", {
  s <- list(layout = "forceatlas2", module_strength = 0.25, iterations = 60,
    gravity = 0.125, scaling_ratio = 3, linlog = TRUE, strong_gravity = TRUE,
    prevent_overlap = TRUE, overlap_padding = 0.25, overlap_mode = "fixed", overlap_span_mm = 175)
  params <- visual_lab_params(s, visual_fixture)
  keys <- setdiff(names(s), "overlap_mode")
  expect_equal(params[keys], s[keys])
  expect_identical(eval(parse(text = visual_lab_code(params))[[2]]), Filter(Negate(is.null), params))
  expect_true(all(names(params) %in% names(formals(ggNetView::ggNetView))))
  s$overlap_mode <- "auto"
  expect_null(visual_lab_params(s, visual_fixture)$overlap_span_mm)
  s$prevent_overlap <- FALSE
  s$gravity <- NA_real_
  for (layout in c("fr", "fr1", "fr2", "kk", "stress", "WGCNA", "gephi", "circle", "pack")) {
    s$layout <- layout
    p <- visual_lab_params(s, visual_fixture)
    expect_false(any(c("gravity", "strong_gravity", "linlog", "scaling_ratio",
                       "overlap_padding", "overlap_span_mm") %in% names(p)))
    expect_equal(p$iterations, if (layout %in% c("fr", "fr1", "fr2", "kk", "stress", "WGCNA")) 60L)
    expect_equal(p$module_strength, 0.25)
  }
  expect_equal(network_layout_params(s, "fr", pie = TRUE), list())
  expect_error(network_layout_params(s, "forceatlas2", pie = TRUE), "饼图")
  expect_null(network_layout_params(list(iterations = NA_real_), "fr")$iterations)
  expect_error(network_layout_params(list(iterations = 1.25), "kk"), "正整数")
  expect_error(network_layout_params(list(module_strength = -0.1), "gephi"), "模块吸引")
  expect_error(network_layout_params(list(gravity = NA_real_), "forceatlas2"), "重力")
  expect_error(network_layout_params(list(scaling_ratio = 0), "forceatlas2"), "斥力")
  expect_error(network_layout_params(list(prevent_overlap = TRUE, overlap_padding = -1), "circle"), "净距")
  expect_error(network_layout_params(list(prevent_overlap = TRUE, overlap_mode = "fixed",
                                          overlap_span_mm = 0), "circle"), "长轴")
  expect_identical(network_layout_params(list(full_iterations = 12, sub_iterations = 40),
                                         "forceatlas2", "sub_")$iterations, 40L)
})
