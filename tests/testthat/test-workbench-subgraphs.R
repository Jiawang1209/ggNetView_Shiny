subgraph_env <- new.env(parent = globalenv())
subgraph_env$.ggnetview_backend <- asNamespace("ggNetView")
for (file in c("validation", "adapters", "registry", "ui_helpers", "layout_controls", "task_feedback", "graph_inspect", "perturbation_adapters")) {
  sys.source(testthat::test_path("../../R", paste0("app_", file, ".R")), envir = subgraph_env)
}
for (file in c("data_hub", "graph_explorer")) {
  sys.source(testthat::test_path("../../inst/app/modules", paste0("mod_", file, ".R")), envir = subgraph_env)
}

subgraph_case <- function() {
  fixture <- function(name) {
    subgraph_env$read_user_table(testthat::test_path("../../inst/extdata", paste0("phase2_example_", name, ".csv")))
  }
  modules <- fixture("modules")
  names(modules)[2] <- "Modularity"
  graph <- suppressMessages(ggNetView::build_graph_from_module(fixture("edges"), modules))
  registry <- subgraph_env$registry_new()
  item <- subgraph_env$registry_add(registry, "network", "graph", graph)
  mat <- subgraph_env$registry_add(registry, "abundance", "matrix", as.matrix(fixture("matrix")))
  list(registry = registry, item = item, mat = mat)
}

test_that("module comparisons count eligible edges, separate arcs and skip large edge scans", {
  describe <- subgraph_env$explorer_module_interpretation
  edge <- data.frame(from = c("a", "b", "a", "b", "a", "c"), to = c("b", "c", "c", "a", "d", "e"))
  nodes <- data.frame(name = letters[1:5], Modularity = c("A", "B", "B", "Others", NA))
  graph <- igraph::graph_from_data_frame(edge, directed = TRUE, vertices = nodes)
  item <- list(data = graph, name = "directed")
  text <- describe(item)
  expect_match(text$lead, "模块 B.*40%")
  expect_match(text$details[["跨模块连接"]], "4 条边中，3 条跨模块（75%），1 条")
  expect_match(text$details[["模块间连边"]], "A → B.*2 条")
  expect_match(text$note, "2 个节点")
  expect_match(describe(item, edge_limit = 1L)$details[["跨模块连接"]], "仅比较模块规模")
  item$data <- igraph::as_undirected(graph, mode = "each")
  expect_match(describe(item)$details[["模块间连边"]], "3 条.*100%")
  item$data <- igraph::make_empty_graph(2)
  expect_match(describe(item)$lead, "缺少")
  item$data <- igraph::set_vertex_attr(item$data, "Modularity", value = c("a", "b"))
  expect_match(describe(item)$details[["跨模块连接"]], "没有边")
  expect_match(describe(item)$lead, "并列")
  item$data <- igraph::make_empty_graph(0)
  expect_match(describe(item)$lead, "没有节点")
})

test_that("sample interpretations compare true induced graphs against the source", {
  x <- subgraph_case()
  interpretation <- function(rule, cutoff) {
    result <- suppressWarnings(subgraph_env$safe_sample_subgraph(
      x$item$data, x$mat$data, c("S1", "S2"), cutoff, rule, selected_only = TRUE))
    expect_true(result$ok, info = result$trace)
    subgraph_env$explorer_sample_interpretation(x$item, x$mat, list(combine = rule, min_abundance = cutoff),
                                                result$value$stat_sample, result$value$sub_graph_select)
  }
  both <- interpretation("intersect", 6)
  expect_match(both$lead, "交集.*33.3%.*16.7%")
  any_sample <- interpretation("union", 6)
  expect_match(any_sample$lead, "并集.*66.7%.*4 条")
  expect_match(any_sample$details[["共同节点"]], "2 个节点.*50%")
  expect_match(any_sample$details[["逐样本比较"]], "不完全相同")
  expect_match(interpretation("intersect", 8)$lead, "交集为空")
  expect_match(interpretation("union", 9)$lead, "没有丰度超过阈值")
})

test_that("explorer clears stale sample summaries after edits, failures, or graph changes", {
  x <- subgraph_case()
  shiny::testServer(subgraph_env$mod_graph_explorer_server, args = list(registry = x$registry), {
    session$setInputs(graph_id = x$item$id, matrix_id = x$mat$id, results = "nodes")
    expect_match(output$insight$html, "模块规模与连接")
    session$setInputs(sample_ids = c("S1", "S2"), combine = "union", min_abundance = 6,
                      register_sample_subgraph = 1L, results = "samples")
    expect_match(output$insight$html, "占并集的 50%")
    session$setInputs(combine = "intersect")
    expect_null(sample_record())
    expect_null(output$insight)
    session$setInputs(register_sample_subgraph = 2L)
    expect_match(output$insight$html, "交集.*33.3%")
    session$setInputs(sample_ids = "missing", register_sample_subgraph = 3L)
    expect_null(sample_record())
    expect_null(output$insight)
    session$setInputs(results = "modules", graph_id = "obj_0003")
    expect_match(output$insight$html, "保留原网络 66.7% 的节点")
    expect_false(grepl("占并集的", output$insight$html, fixed = TRUE))
    subgraph_env$registry_delete(registry, "obj_0003")
    session$flushReact()
    expect_null(output$insight)
    expect_length(registry$runs, 2L)
    expect_match(registry$runs[[1L]]$insights[[1L]]$lead, "并集.*66.7%")
  })
})

test_that("saved graph information, edits, subgraphs and magnified plots replay without a session", {
  x <- subgraph_case()
  shiny::testServer(subgraph_env$mod_graph_explorer_server, args = list(registry = x$registry), {
    session$setInputs(graph_id = x$item$id, matrix_id = x$mat$id, module = c("A", "C"),
                      full_layout = "circle", sub_layout = "same", show_stats = TRUE)
    session$setInputs(register_info = 1L)
    session$setInputs(register_module_subgraph = 1L)
    session$setInputs(edit_mode = "rename", edit_modules = c("A", "C"), new_name = "new 'group'",
                      module_order = "B, new 'group'", edit_graph = 1L)
    session$setInputs(sample_ids = c("S1", "S2"), combine = "union", min_abundance = 6, register_sample_subgraph = 1L)
    suppressMessages(session$setInputs(render_magnified = 1L))
    session$setInputs(module = "missing", render_magnified = 2L)
  })
  runs <- shiny::isolate(x$registry$runs)
  expect_identical(unname(vapply(runs, function(x) x$kind, "")),
                   c("graph_info", "module_graph", "edit_graph", "sample_graph", "magnify"))
  expect_identical(runs[[1L]]$tables[[2L]], runs[[1L]]$output_items[[1L]]$data$edge_info)
  expect_match(runs[[2L]]$insights[[1L]]$lead, "4 个节点.*66.7%")
  expect_equal(runs[[2L]]$tables[[1L]]$Module, c("A", "C"))
  expect_match(runs[[3L]]$insights[[1L]]$lead, "3 个变为 2 个")
  expect_identical(runs[[4L]]$inputs, c(x$item$id, x$mat$id))
  expect_s3_class(runs[[5L]]$plots[[1L]], "patchwork")

  offline <- new.env(parent = globalenv())
  offline$.ggnetview_backend <- asNamespace("ggNetView")
  for (helper in c("validation", "adapters", "graph_inspect", "perturbation_adapters", "replay_builders")) {
    sys.source(testthat::test_path("../../R", paste0("app_", helper, ".R")), envir = offline)
  }
  offline$checked <- function(x) {
    if (!x$ok) stop(paste(x$message, x$trace))
    x$value
  }
  for (run in runs) {
    code <- offline$builders_replay_lines(run)
    expect_false(any(grepl("new 'group'", code, fixed = TRUE)))
    step <- list2env(list(inputs = lapply(run$input_items, function(x) x$data),
                          params = run$params, extras = run$extras), parent = offline)
    suppressMessages(eval(parse(text = code), envir = step))
    expect_identical(names(step$outputs), names(run$outputs))
    expected <- run$output_items[[1L]]$data
    value <- step$outputs[[1L]]
    if (inherits(expected, "igraph")) {
      expect_equal(igraph::as_data_frame(value, "both"), igraph::as_data_frame(expected, "both"))
    } else if (inherits(expected, "patchwork")) {
      expect_s3_class(value, "patchwork")
      expect_equal(value$data, expected$data)
    } else expect_equal(value, expected)
  }
})

test_that("magnification tracks independent layout controls and discards hidden options", {
  x <- subgraph_case()
  shiny::testServer(subgraph_env$mod_graph_explorer_server, args = list(registry = x$registry), {
    session$setInputs(graph_id = x$item$id, module = c("A", "C"),
                      full_layout = "forceatlas2", full_iterations = 65, full_module_strength = 0.3,
                      full_prevent_overlap = TRUE, sub_layout = "fr", sub_iterations = 45,
                      sub_linlog = TRUE, sub_prevent_overlap = TRUE, sub_overlap_mode = "fixed",
                      sub_overlap_span_mm = 100, render_magnified = 1)
    expect_s3_class(magnified_plot(), "patchwork")
    params <- registry$runs[[1]]$params
    expect_equal(params$full_args$iterations, 65)
    expect_equal(params$full_args$module_strength, 0.3)
    expect_equal(params$sub_args$iterations, 45)
    expect_null(params$sub_args$linlog)
    expect_equal(params$sub_args$overlap_span_mm, 100)
    session$setInputs(full_iterations = 66)
    expect_null(magnified_plot())
    session$setInputs(sub_layout = "same")
    expect_named(zoom_params()$sub_args, "module_outline")
  })
})
