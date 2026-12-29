# Exercise the Shiny adapters against the installed release, even when this
# checkout contains a historical copy of the ggNetView implementation.
metrics_env <- new.env(parent = globalenv())
metrics_root <- testthat::test_path("../..")
metrics_env$.ggnetview_backend <- asNamespace("ggNetView")
for (file in c("adapters", "exports", "graph_inspect", "network_tests", "perturbation_adapters",
               "registry", "replay_metrics", "task_feedback", "topology_adapters", "topology_readings", "ui_helpers", "validation")) {
  sys.source(file.path(metrics_root, "R", paste0("app_", file, ".R")), envir = metrics_env)
}
for (file in c("data_hub", "graph_explorer", "topology_results", "zipi_results", "network_tests", "perturbation")) {
  sys.source(file.path(metrics_root, "inst/app/modules", paste0("mod_", file, ".R")), envir = metrics_env)
}

metrics_case <- function() {
  testthat::skip_if_not(identical(as.character(getNamespaceVersion("ggNetView")), "0.5.0"))
  fixture <- function(name, ...) {
    utils::read.csv(file.path(metrics_root, "inst/extdata", paste0("phase2_example_", name, ".csv")), ...)
  }
  modules <- fixture("modules")
  names(modules)[2] <- "Modularity"
  modules$Block <- rep(c("X", "Y"), 3)
  g <- suppressMessages(ggNetView::build_graph_from_module(fixture("edges"), modules))
  mat <- as.matrix(fixture("matrix", row.names = 1))
  reg <- metrics_env$registry_new()
  metrics_env$registry_add(reg, "example", "graph", g)
  metrics_env$registry_add(reg, "mat", "matrix", mat)
  list(g = g, mat = mat, registry = reg)
}

# Replay after testServer has shut down. No module functions, Shiny session
# or registry are available to the generated code.
metrics_check_replay <- function(registry, kinds) {
  runs <- shiny::isolate(registry$runs)
  expect_identical(unname(vapply(runs, function(run) run$kind, character(1))), kinds)
  offline <- new.env(parent = globalenv())
  offline$.ggnetview_backend <- asNamespace("ggNetView")
  for (file in c("adapters", "graph_builders", "perturbation_adapters", "replay_metrics",
                 "topology_adapters", "validation")) {
    sys.source(file.path(metrics_root, "R", paste0("app_", file, ".R")), envir = offline)
  }
  offline$checked <- function(result) {
    if (!result$ok) stop(result$message)
    result$value
  }
  for (run in runs) {
    expect_true(length(run$insights) > 0 && all(vapply(run$insights,
      function(x) is.character(x$lead) && !inherits(x, "shiny.tag"), logical(1))))
    expect_true(length(run$tables) > 0 && all(vapply(run$tables, is.data.frame, logical(1))))
    step <- list2env(list(inputs = lapply(run$input_items, function(x) x$data),
                          params = run$params, extras = run$extras), parent = offline)
    eval(parse(text = offline$metrics_replay_lines(run)), envir = step)
    expect_identical(names(step$outputs), names(run$outputs))
    for (key in names(run$outputs)) {
      actual <- step$outputs[[key]]
      expected <- run$output_items[[run$outputs[[key]]]]$data
      if (inherits(expected, "igraph")) {
        expect_equal(igraph::as_data_frame(actual, what = "both"), igraph::as_data_frame(expected, what = "both"))
      } else if (inherits(expected, "ggplot")) {
        expect_equal(actual$data, expected$data)
      } else expect_equal(actual, expected, info = paste(run$kind, key))
    }
    if (run$kind == "attack") expect_equal(step$attack_plot$data, run$plots[[1L]]$data)
  }
  invisible(runs)
}

test_that("module edits preserve input, follow explicit ordering, and keep selected sample statistics", {
  env <- metrics_env
  x <- metrics_case()
  renamed <- env$safe_module_edit(x$g, c("A", "B"), "Merged", levels = c("C", "Merged"))
  expect_true(renamed$ok, info = renamed$trace)
  expect_equal(unname(env$graph_module_choices(renamed$value)), c("C", "Merged"))
  expect_setequal(unname(env$graph_module_choices(x$g)), c("A", "B", "C"))
  changed <- env$safe_module_edit(x$g, column = "Block")
  expect_setequal(unname(env$graph_module_choices(changed$value)), c("X", "Y"))
  expect_false(env$safe_module_edit(x$g, column = "absent")$ok)
  expect_false(env$safe_module_edit(x$g, modules = "A", new_name = "  ")$ok)
  selected <- env$safe_sample_subgraph(x$g, x$mat, c("S2", "S3"), selected_only = TRUE)
  expect_equal(selected$value$stat_sample$Sample, c("S2", "S3"))
  expect_equal(igraph::vcount(selected$value$sub_graph_select), 6L)
})

test_that("0.3 topology summary and Zi-Pi quadrants use the actual API payload", {
  env <- metrics_env
  x <- metrics_case()
  topology <- env$safe_topology(x$g, list(bootstrap = 0))
  expect_true(topology$ok, info = topology$trace)
  expect_equal(env$topology_metric_value(topology$value$topology, "Degree"), 2)
  expect_false(env$topology_has_simulations(topology$value$Robustness))
  expect_false(env$topology_matrix(x$g, unname(x$mat))$ok)
  result <- env$safe_zipi(x$g, module_col = "Block")
  expect_true(result$ok, info = result$trace)
  expect_s3_class(result$plot, "ggplot")
  expect_equal(nrow(result$value), 6)
  ref <- ggNetView::ggnetview_zipi(ggNetView::get_graph_nodes(x$g), ggNetView::get_graph_adjacency(x$g), "Block", "Degree")
  expect_equal(result$value$type, ref$data$type)
  probe <- new.env(parent = env)
  probe$called <- FALSE
  probe$adjacency_from_graph <- function(...) { probe$called <- TRUE }
  run <- env$safe_zipi
  environment(run) <- probe
  expect_false(run(x$g, module_col = "absent")$ok)
  expect_false(probe$called)
})

test_that("graph explorer saves independent module and sample networks", {
  env <- metrics_env
  x <- metrics_case()
  shiny::testServer(env$mod_graph_explorer_server, args = list(registry = x$registry), {
    session$setInputs(graph_id = "obj_0001", matrix_id = "obj_0002", module = c("A", "C"))
    session$setInputs(register_module_subgraph = 1)
    expect_equal(registry$items$obj_0003$summary$nodes, 4)
    session$setInputs(sample_ids = c("S1", "S2"), min_abundance = 0, combine = "union", register_sample_subgraph = 1)
    expect_equal(registry$items$obj_0004$summary$nodes, 6)
    session$setInputs(edit_mode = "column", module_column = "Block", edit_graph = 1)
    expect_equal(registry$items$obj_0005$params$column, "Block")
  })
})

test_that("topology runs only on demand and exposes augmented networks and simulations", {
  env <- metrics_env
  x <- metrics_case()
  shiny::testServer(env$mod_topology_results_server, args = list(registry = x$registry), {
    session$setInputs(graph_id = "obj_0001", matrix_id = "obj_0002")
    expect_equal(length(registry$items), 2)
    session$setInputs(calculate = 1)
    expect_equal(nrow(tables$topology), 24)
    expect_equal(nrow(tables$robustness), 0)
    session$setInputs(calculate = 2, use_matrix = TRUE, topology_bootstrap = 2)
    expect_true(metrics_env$topology_has_simulations(tables$robustness))
    session$setInputs(calculate_sample_topology = 1, sample_bootstrap = 2)
    expect_equal(nrow(tables$sample_stats), 5)
    session$setInputs(measures = c("PageRank", "Harmonic"), save_centrality_graph = TRUE, calculate_centrality = 1)
    expect_true(all(c("PageRank", "Harmonic") %in% names(tables$node_metrics)))
    expect_false("Betweenness" %in% names(tables$node_metrics))
    expect_true("PageRank" %in% igraph::vertex_attr_names(registry$items[[registry$active_graph]]$data))
  })
  runs <- metrics_check_replay(x$registry, c("topology", "topology", "sample_topology", "centrality"))
  expect_identical(runs[[2L]]$inputs, c("obj_0001", "obj_0002"))
  expect_named(runs[[2L]]$outputs, c("topology", "robustness"))
  expect_named(runs[[3L]]$outputs, c("sample_topology", "sample_robustness", "sample_stats"))
  expect_named(runs[[4L]]$outputs, c("node_metrics", "graph"))
})

test_that("IVI and its optional network are recorded in one replayable operation", {
  skip_if_not_installed("influential")
  x <- metrics_case()
  shiny::testServer(metrics_env$mod_topology_results_server, args = list(registry = x$registry), {
    session$setInputs(graph_id = "obj_0001", save_ivi_graph = TRUE, ivi_distance = 2)
    session$setInputs(calculate_ivi = 1)
    expect_true("IVI" %in% names(tables$node_metrics))
  })
  runs <- metrics_check_replay(x$registry, "ivi")
  expect_named(runs[[1L]]$outputs, c("node_metrics", "graph"))
})

test_that("Zi-Pi retains both chart and table with classification thresholds", {
  x <- metrics_case()
  shiny::testServer(metrics_env$mod_zipi_results_server, args = list(registry = x$registry), {
    session$setInputs(graph_id = "obj_0001", module_col = "Modularity", zi_threshold = 2.5, pi_threshold = 0.62)
    session$setInputs(calculate_zipi = 1)
    expect_equal(registry$items$obj_0003$type, "result")
    expect_equal(registry$items$obj_0004$type, "plot")
    expect_equal(registry$items$obj_0003$params$pi_threshold, 0.62)
    expect_true(output$ready)
    expect_match(output$role_insight$html, "6 个已分类节点")
    session$setInputs(pi_threshold = 0.8)
    expect_match(output$role_insight$html, "Pi ≥ 0.62", fixed = TRUE)
    session$setInputs(pi_threshold = 2, calculate_zipi = 2)
    expect_false(output$ready)
    expect_null(reading())
    expect_null(output$role_insight)
  })
  runs <- metrics_check_replay(x$registry, "zipi")
  expect_named(runs[[1L]]$outputs, c("zipi", "plot"))
  expect_equal(runs[[1L]]$params$pi_threshold, 0.62)
  expect_s3_class(runs[[1L]]$plots[[1L]], "ggplot")
})

test_that("attack comparisons, influence and Press use actual inputs and cached curves", {
  x <- metrics_case()
  shiny::testServer(metrics_env$mod_perturbation_server, args = list(registry = x$registry), {
    session$setInputs(attack_graph_id = "obj_0001", influence_graph_id = "obj_0001", press_graph_id = "obj_0001")
    session$setInputs(strategy = "targeted", decreasing = FALSE, fraction_step = 0.25, run_attack = 1)
    expect_setequal(unique(attack()$curve$metric), unname(metrics_env$perturbation_curve_metrics()))
    expect_true(is.finite(attack()$index$R_index))
    expect_false(registry$items$obj_0003$params$decreasing)
    expect_match(output$attack_insight$html, "degree 从低到高")
    expect_match(output$index_insight$html, "R_index")
    session$setInputs(strategy = "random", bootstrap = 2, run_attack = 2)
    session$setInputs(compare_id = "obj_0003", curve_metric = "Density")
    expect_equal(length(unique(curves()$strategy)), 2)
    expect_match(output$attack_insight$html, "历史对比")
    expect_match(output$attack_insight$html, "密度")
    expect_s3_class(curve_plot(), "ggplot")
    expect_equal(length(registry$items), 6L)
    expect_length(registry$runs, 2L)
    expect_identical(registry$runs[[2L]]$inputs, c("obj_0001", "obj_0003"))
    expect_identical(registry$runs[[2L]]$extras$metric, "Density")
    expect_match(registry$runs[[2L]]$insights[[1L]]$lead, "密度")
    session$setInputs(mode = "influence", influence_source = "OTU1", save_graph = TRUE, run_influence = 1)
    expect_equal(nrow(influence()), 6L)
    expect_match(output$influence_insight$html, "5 个有效响应")
    session$setInputs(influence_source = "OTU2")
    expect_match(output$influence_insight$html, "源节点 OTU1")
    session$setInputs(influence_source = NULL, run_influence = 2)
    expect_null(output$influence_insight)
    session$setInputs(mode = "press", press_input_type = "graph", press_source = "OTU1", run_press = 1)
    expect_true(press()$meta$stable)
    expect_equal(nrow(press()$response), 6L)
    expect_match(output$press_insight$html, "源节点 OTU1")
    session$setInputs(press_source = NULL, run_press = 2)
    expect_match(output$press_insight$html, "30 个有效节点对")
    session$setInputs(press_input_type = "matrix", press_matrix_id = "obj_0002", run_press = 3)
    expect_null(press())
    expect_null(output$press_insight)
    session$setInputs(attack_graph_id = "")
    expect_null(output$attack_insight)
    expect_null(output$index_insight)
  })
  runs <- metrics_check_replay(x$registry, c("attack", "attack", "influence", "press", "press"))
  expect_named(runs[[3L]]$outputs, c("influence", "graph"))
  expect_named(runs[[4L]]$outputs, c("net_effect", "response"))
  expect_named(runs[[5L]]$outputs, "net_effect")
})

test_that("matrix Press preserves direction, original input and automatic self-regulation", {
  x <- metrics_case()
  mat <- matrix(c(0, -.5, 0, 0), nrow = 2, dimnames = list(c("U", "V"), c("U", "V")))
  item <- metrics_env$registry_add(x$registry, "effects", "matrix", mat)
  shiny::testServer(metrics_env$mod_perturbation_server, args = list(registry = x$registry), {
    session$setInputs(press_input_type = "matrix", press_matrix_id = item$id, press_source = "U",
                      press_self_regulation = NA_real_)
    session$setInputs(run_press = 1)
  })
  runs <- metrics_check_replay(x$registry, "press")
  expect_false(runs[[1L]]$extras$is_graph)
  expect_true(is.na(runs[[1L]]$params$self_regulation))
  expect_equal(runs[[1L]]$tables[[1L]]$self_regulation, -1)
})

test_that("Zi-Pi counts unique candidates, excludes missing scores and reports ties", {
  params <- list(module_col = "Block", zi_threshold = 2.5, pi_threshold = 0.62)
  tb <- data.frame(name = c("A", "B", "C", "D"), Block = c("X", "Y", "X", "X"),
    within_module_connectivities = c(2.5, 2.5, 0, NA),
    among_module_connectivities = c(0.62, 0.3, 0.2, 1),
    type = c("Network hubs", "Module hubs", "Peripherals", NA))
  reading <- metrics_env$zipi_insight_data(tb, params, "demo", directed = TRUE)
  expect_match(reading$lead, "3 个已分类节点中，2 个达到至少一项阈值（66.7%），分布在 2 个模块", fixed = TRUE)
  expect_match(reading$details[["模块内连接"]], "并列")
  expect_match(reading$details[["双项达标"]], "A，为网络枢纽")
  expect_match(reading$note, "出边")
  tb$type <- NA_character_
  expect_match(metrics_env$zipi_insight_data(tb, params, "demo")$lead, "均缺少有效分类")
})

test_that("removal interpretation compares only observed points and actual node counts", {
  read <- metrics_env$perturb_attack_insight
  strategy <- list(strategy = "targeted", centrality = "degree", decreasing = TRUE)
  d <- data.frame(fraction = c(0, .25, .5, .75, 1), value = c(.5, .4, .2, .2, 0), metric = "LCC_fraction")
  run <- list(params = strategy, n = 10, source = "one", network = "demo", directed = TRUE, curve = d)
  other <- list(source = "one", name = "old", data = transform(d, value = c(.5, .5, .5, .25, 0)))
  reading <- read(run, "LCC_fraction", other)
  expect_match(reading$lead, "最大弱连通分量占比从 40% 降至 20%")
  expect_match(reading$lead, "2 处并列")
  expect_match(reading$details[["半数界线"]], "移除前")
  expect_match(reading$details[["历史对比"]], "本次低 30 个百分点")
  other$data <- other$data[c(1L, 5L), ]
  expect_match(read(run, "LCC_fraction", other)$details[["历史对比"]], "没有共同")
  other$source <- "two"
  expect_false("历史对比" %in% names(read(run, "LCC_fraction", other)$details))
  run$curve <- transform(d, metric = "Density", value = c(.05, NA_real_, .95, .96, 0))
  expect_match(read(run, "Density")$lead, "从 0.95 升至 0.96", fixed = TRUE)
  run$params <- list(strategy = "manual", target = c("A", "B"))
  run$curve <- data.frame(metric = "LCC_fraction", fraction = c(0, .2), value = c(.7, .4))
  expect_match(read(run, "LCC_fraction")$lead, "移除 2 个节点（20%）后")
  expect_match(read(run, "LCC_fraction")$lead, "30 个百分点")
})

test_that("influence excludes sources and preserves signed tied responses", {
  params <- list(source = c("U", "V"), signed = TRUE, drop_source = FALSE, alpha = 0.5, delta = -1)
  tb <- data.frame(name = c("U", "V", "A", "B", "C", "D"), Influence = c(-1, -2, .2, -.2, 0, NA))
  reading <- metrics_env$perturb_response_insight(tb, params, "demo")
  expect_match(reading$lead, "3 个有效响应中，正值 1 个，负值 1 个，零值 1 个")
  expect_match(reading$lead, "另有 1 个")
  expect_match(reading$details[["绝对值最大"]], "A（0.2）、B（-0.2），共 2 个并列", fixed = TRUE)
  expect_null(metrics_env$perturb_response_insight(tb[1:2, ], params, "demo")$details)
  tb$Influence[] <- 0
  expect_null(metrics_env$perturb_response_insight(tb, params, "demo")$details)
})

test_that("Press uses pressed columns and responding rows, and omits unstable rankings", {
  env <- metrics_env
  mat <- matrix(c(0, -.5, 0, 0), nrow = 2, dimnames = list(c("U", "V"), c("U", "V")))
  result <- env$safe_press_perturbation(cor_mat = mat)
  expect_true(result$ok)
  reading <- env$perturb_press_insight(result$value, list(), "demo")
  expect_match(reading$lead, "U → V，净效应为 -0.5", fixed = TRUE)
  expect_match(reading$note, "自动")
  params <- list(self_regulation = 1, source = "U")
  result <- suppressWarnings(env$safe_press_perturbation(cor_mat = mat, params = params))
  expect_true(result$ok)
  expect_false(result$value$meta$stable)
  reading <- env$perturb_press_insight(result$value, params, "demo")
  expect_match(reading$lead, "未通过稳定性检查")
  expect_null(reading$details)
})
