# Load the same adapters and graph data as the app, without the historical package.
v05 <- new.env(parent = globalenv())
withr::with_dir(testthat::test_path("../../inst/app"), sys.source("global.R", envir = v05))
v05_graphs <- setNames(v05$layout_atlas()$graphs[c("2", "3")], c("A", "B"))
v05_matrix <- withr::with_seed(3, matrix(runif(12 * 18), 12,
    dimnames = list(paste0("v", 1:12), paste0("s", 1:18))))

test_that("the three grouped layouts accept their own selector and share the atlas", {
  g <- v05$workbench_demo$graph
  selectors <- c(multipartite_linear = "node_order", circular_modules_centered = "center_module",
                 core_periphery = "core_by")
  settings <- list(node_order = "name", center_module = "5", core_by = "Strength",
                   group_by = "Modularity", pointlabel = "top1", label_by = "Degree",
                   label_overlap = TRUE, label_layout = "above", show_labels = TRUE)
  expect_setequal(unname(v05$position_layouts), names(selectors))
  for (key in names(selectors)) {
    expect_length(v05$layout_atlas()$catalog[[key]]$small$views, 5)
    params <- v05$visual_lab_params(c(list(layout = key), settings), g)
    expect_identical(intersect(names(params), selectors), selectors[[key]])
    expect_identical(params$node_label_size, "Degree")
    expect_true(params$node_label_check_overlap)
    expect_identical(params$module_label_layout, "above")
    expect_equal(nrow(v05$visual_coordinates(v05$visual_plot_result(g, params))), igraph::vcount(g))
    cmp <- suppressMessages(v05$safe_multi_network_compare(v05_graphs, list(layout = key, layout_module = "order")))
    expect_true(cmp$ok, info = cmp$trace)
  }
  expect_error(v05$network_layout_params(settings, "core_periphery", pie = TRUE), "饼图")
})

test_that("named positions survive filtering, density rendering and both R exports", {
  g <- v05_graphs[[2]]
  saved <- v05$visual_plot_result(g, list(layout = "core_periphery"))
  coords <- v05$visual_coordinates(saved)
  reference <- coords[rev(seq_len(nrow(coords))), ]
  settings <- list(layout = "core_periphery", core_by = "Strength", layout_reference = reference,
                   plot_type = "density", grid_size = 32L, density_weight = "Degree",
                   density_nodes = TRUE, density_edges = TRUE, plot_line = TRUE)
  params <- v05$visual_lab_params(settings, g)
  expect_length(intersect(c("layout", "core_by", "node_jitter", "prevent_overlap"), names(params)), 0)
  result <- v05$visual_plot_result(g, params)
  actual <- v05$visual_coordinates(result)
  expect_equal(actual[match(coords$name, actual$name), ]$x, coords$x)
  expect_equal(actual[match(coords$name, actual$name), ]$y, coords$y)
  expect_equal(nrow(result$density_data), 32^2)
  code <- parse(text = v05$visual_lab_code(params))
  graph <- g
  for (i in 2:5) eval(code[[i]])
  expect_equal(density_grid, result$density_data, tolerance = 1e-12)
  inputs <- list(g)
  eval(parse(text = v05$analysis_step_lines(list(kind = "plot", params = params))))
  expect_identical(outputs$density_grid, result$density_data)
  cmp <- suppressMessages(v05$safe_multi_network_compare(v05_graphs, list(layout_reference = coords)))
  expect_true(cmp$ok, info = cmp$trace)
  expect_error(v05$visual_reference_params(list(), coords[-1, ], g), "缺少")
  path <- tempfile(fileext = ".csv")
  writeLines(c("name,x,y", "001,3,5", "002,6,1"), path)
  expect_identical(v05$read_layout_reference(path)$name, c("001", "002"))
  writeLines(c("name,x,y", "001,3,5", "001,6,1"), path)
  expect_error(v05$read_layout_reference(path), "重复")
})

test_that("builder settings retain per-edge statistics and adaptive attacks return breakpoints", {
  reg <- v05$registry_new()
  shiny::isolate({
    id <- v05$registry_add(reg, "mat", "matrix", v05_matrix)$id
    request <- v05$builder_request(list(builder = "matrix", source_id = id, keep_stats = TRUE,
      method = "cor", cor_method = "pearson", proc = "BH", r_threshold = .4, p_threshold = .9,
      module_method = "Fast_greedy", transform_method = "none", seed = 123, top_modules = 15), reg)
    built <- suppressMessages(v05$safe_graph_builder("matrix", request$inputs, request$params))
    expect_true(built$ok, info = built$trace)
    expect_true(all(c("n_obs", "p_adjusted", "p_value") %in% igraph::edge_attr_names(built$value)))
  })
  result <- v05$safe_network_perturbation(v05_graphs[[1]], list(
    strategy = "targeted", adaptive = TRUE, fraction_step = .25, critical_threshold = .5))
  expect_true(result$ok, info = result$trace)
  expect_true(all(c("fraction", "status", "metric") %in% names(result$value$critical)))
})

test_that("comparison, paired multi-group tests and removal analyses work in the script environment", {
  groups <- data.frame(Sample = colnames(v05_matrix), Group = rep(c("A","B","C"), each = 6), Patient = rep(1:6, 3))
  settings <- list(first_reference = TRUE, role_plot = "flow", test_zi = 2.5, test_pi = .62,
    min_overlap = .5, min_shared = 1, target_nodes = igraph::V(v05_graphs[[1]])$name[1:2],
    module_col = "Modularity", return_survivors = TRUE, group_seed = 1115,
    loss_metric = "Natural_connectivity", loss_value = "loss", keep_isolates = TRUE,
    cutoffs = "0.3，0.5", test_cor = "pearson", test_proc = "BH", test_p = .05, test_seed = 1115,
    test_transform = "none", test_method = "cor", test_partition = "Fast_greedy", test_r = .7,
    stability_draws = 4, sample_fraction = .8, confidence = .95, stability_metric = "edges",
    block = "Patient", paired = TRUE, contrasts = "planned", planned = "A,B\nA,C", diff_draws = 0,
    permutations_test = 3, diff_plot = "scatter", inner_draws = 0, topology_proc = "BH", topology_p = .05)
  for (key in names(v05$network_test_names)) {
    params <- v05$network_test_settings(key, settings)
    inputs <- switch(key, differential = , topology_diff = list(v05_matrix, groups),
      sensitivity = , stability = list(v05_matrix), robustness = v05_graphs[1], v05_graphs)
    lines <- v05$analysis_step_lines(list(kind = "network_test", params = params))
    outputs <- eval(parse(text = lines), envir = list(params = params, inputs = inputs), enclos = v05)
    expect_true(any(vapply(outputs, is.data.frame, logical(1))), info = key)
    if (key %in% c("group", "stability", "sensitivity", "roles", "differential", "topology_diff"))
      expect_true(inherits(outputs$figure, "ggplot"), info = key)
    if (key %in% c("differential", "topology_diff"))
      expect_true(any(startsWith(names(outputs), "pairwise_")), info = key)
  }
  expect_error(v05$network_test_settings("differential", list(paired = TRUE)), "配对")
  expect_error(v05$network_test_settings("sensitivity", list(cutoffs = "0.3 1.2")), "阈值")
})

test_that("sample groups can share positions while preserving independent network inference", {
  groups <- v05$gallery_grouped_fixture()
  ids <- rownames(groups$matrix)
  coords <- data.frame(name = ids, x = seq_along(ids), y = sin(seq_along(ids)))
  params <- list(layout_reference = coords, method = "cor", r.threshold = .5, p.threshold = .99)
  grouped <- function(p) suppressMessages(v05$safe_multi_group_network(groups$matrix, groups$sample_metadata, p))
  result <- grouped(params)
  expect_true(result$ok, info = result$trace)
  params$layout_reference$name <- paste0("absent_", ids)
  expect_false(grouped(params)$ok)
  options <- v05$network_test_settings("group", list(module_col = "Modularity", exclude_groups = "Otros， Others"))
  expect_identical(options$options$exclude, c("Otros", "Others"))
})

test_that("the comparison examples use stable object IDs and any selected reference graph", {
  shiny::isolate({
    reg <- v05$registry_new()
    old <- v05$registry_add(reg, "original", "graph", v05_graphs[[1]])
    ids <- suppressMessages(v05$network_comparison_example(reg, TRUE))
    expect_identical(ids, v05$network_comparison_example(reg, TRUE))
    expect_identical(reg$active_graph, old$id)
    graphs <- setNames(lapply(reg$items[ids], `[[`, "data"), c("WT", "KO", "OE"))
    for (key in c("overlap", "rewiring", "preservation", "roles")) {
      p <- v05$network_test_settings(key, list(reference_graph = "2", min_overlap = .5, min_shared = 1,
        test_zi = 2.5, test_pi = .62, role_plot = "flow"))
      o <- v05$run_network_test(graphs, p)
      expect_true(inherits(o$plot, "ggplot"), info = key)
      expect_true(all(o$tables[[1]]$group_a == "KO"))
      expect_setequal(unique(o$tables[[1]]$group_b), c("WT","OE"))
      expect_true(length(ggplot2::ggplot_build(o$plot)$data) > 0)
    }
    pair <- v05$network_comparison_example(reg, FALSE)
    expect_identical(pair, v05$network_comparison_example(reg, FALSE))
    expect_identical(dim(reg$items[[pair[1]]]$data), c(20L,12L))
    expect_identical(unique(as.character(reg$items[[pair[2]]]$data$Group)), c("WT","KO"))
    expect_identical(colnames(reg$items[[pair[1]]]$data), reg$items[[pair[2]]]$data$Sample)
  })
})

test_that("the saved stability view changes without creating another draw or report step", {
  reg <- v05$registry_new()
  item <- v05$registry_add(reg, "sample", "matrix", v05_matrix)
  shiny::testServer(v05$mod_network_stability_server, args = list(registry = reg), {
    session$setInputs(matrix_method = "stability", multi_matrix_id = item$id,
      test_method = "cor", test_cor = "pearson", test_proc = "BH", test_p = 1, test_r = .05,
      test_seed = 1115, stability_draws = 3, sample_fraction = .8, stability_metric = "edges",
      stability_topology = TRUE, confidence = .95, inner_draws = 0, topology_fields = c("Degree","Edge"))
    session$setInputs(run_test = 1L)
    expect_length(reg$runs, 1)
    step <- reg$runs[[1]]
    samples <- step$output_items[[step$outputs[["summary"]]]]$data
    expect_identical(step$params$display$topology, c("Degree","Edge"))
    session$setInputs(stability_metric = "rank", rank_nodes = 4)
    expect_length(reg$runs, 1)
    updated <- reg$runs[[1]]
    expect_identical(updated$params$display, list(metric = "rank", top_n = 4L))
    replayed <- v05$run_network_test(list(v05_matrix), updated$params)
    expect_identical(samples, replayed$tables$summary)
    expect_equal(replayed$plot$data, updated$plots[[1]]$data)
    expect_equal(replayed$plot$data, reg$items[[updated$outputs[["figure"]]]]$data$data)
    session$setInputs(stability_metric = "topology")
    expect_identical(reg$runs[[1]]$params$display$topology, c("Degree","Edge"))
  })
})

test_that("view selection reuses each contrast without changing the overall test", {
  groups <- data.frame(Sample = colnames(v05_matrix), Group = rep(c("A","B","C"), each = 6))
  params <- list(key = "differential", options = list(permutations = 3L, comparisons = "all", seed = 32),
    display = list(type = "scatter", top_n = 3L))
  fit <- v05$run_network_test(list(v05_matrix, groups), params)$fit
  params$pair <- 2L
  view <- v05$network_test_figure(fit, params)
  expect_match(view$note, paste(fit$pairwise[[2]]$groups, collapse = " → "), fixed = TRUE)
  expect_true(inherits(view$plot, "ggplot"))
  expect_s3_class(v05$dt_table(fit$overall, toolbar = FALSE), "datatables")
})
