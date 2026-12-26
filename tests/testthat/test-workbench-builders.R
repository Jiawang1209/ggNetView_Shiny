# Exercise the same local package namespace as the running Shiny application.
# Source helpers locally to avoid leaking the backend override into legacy tests.
for (helper in c("validation", "adapters", "registry", "ui_helpers", "task_feedback",
                 "graph_builders", "gallery_presets", "compare_environment", "replay_builders")) {
  source(testthat::test_path("../../R", paste0("app_", helper, ".R")), local = TRUE)
}
for (module in c("data_hub", "graph_builder", "rmt_builder")) {
  source(testthat::test_path("../../inst/app/modules", paste0("mod_", module, ".R")), local = TRUE)
}
.ggnetview_backend <- asNamespace("ggNetView")
workbench_fixture <- function(name) {
  read_user_table(testthat::test_path("../../inst/extdata", paste0("phase2_example_", name, ".csv")))
}

# Reproduce each step from its original inputs after the Shiny session ends.
builder_replay_case <- function(run) {
  offline <- new.env(parent = globalenv())
  offline$.ggnetview_backend <- asNamespace("ggNetView")
  for (helper in c("validation", "adapters", "exports", "graph_builders", "replay_builders")) {
    sys.source(testthat::test_path("../../R", paste0("app_", helper, ".R")), envir = offline)
  }
  offline$inputs <- stats::setNames(lapply(run$input_items, function(x) x$data),
                                   vapply(run$input_items, function(x) x$name, character(1)))
  offline$params <- run$params
  offline$extras <- run$extras
  offline$checked <- function(x) {
    if (!x$ok) stop(paste(x$message, x$trace))
    x$value
  }
  eval(parse(text = offline$builders_replay_lines(run)), envir = offline)
  expect_identical(names(offline$outputs), names(run$outputs))
  expected <- run$output_items[[1L]]$data
  if (run$kind == "rmt") {
    expect_equal(offline$outputs$scan_result$scores, expected$scores)
    expect_identical(offline$outputs$scan_result$chosen_threshold, expected$chosen_threshold)
    expect_equal(offline$scan_plot$data, run$plots[[1L]]$data)
  } else {
    expect_equal(igraph::as_data_frame(offline$outputs$graph_obj, "both"), igraph::as_data_frame(expected, "both"))
  }
}

test_that("uploads preserve identifiers and align square matrices by ID", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("id,002,001", "001,0.42,0", "002,0,0.42"), path)
  aligned <- validated_upload_value(read_user_table(path))
  expect_identical(aligned$type, "adjacency")
  expect_identical(colnames(aligned$validation$value), c("001", "002"))
  expect_equal(unname(diag(aligned$validation$value)), c(0, 0))
  writeLines(c("from,to,weight", "001,002,1", "001,003,-0.5"), path)
  expect_identical(read_user_table(path)$to, c("002", "003"))
  writeLines(c("id,A,A", "a,2,3"), path)
  expect_error(read_user_table(path), "列名重复")
  writeLines(c("feature,A,B", "001,2,3", "002,1,NA"), path)
  expect_false(validated_upload_value(read_user_table(path))$validation$ok)
  writeLines(c("protein_a,protein_b,signal", "001,002,0.7", "001,003,0.8"), path)
  expect_identical(read_user_table(path, requested_type = "stringdb")$protein_a, c("001", "001"))
})

test_that("sample metadata keeps distinct group codes and aligns case-insensitive headers", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("sample,gRoUp,Batch", "002,1,A", "001,001,B"), path)
  metadata <- read_user_table(path)
  expect_identical(names(metadata), c("Sample", "Group", "Batch"))
  expect_identical(metadata$Batch, c("A", "B"))
  expect_identical(metadata$Sample, c("002", "001"))
  expect_identical(metadata$Group, c("1", "001"))
  expect_identical(read_user_table(path, nrows = 1L), metadata[1L, , drop = FALSE])
  mat <- matrix(1:4, nrow = 2, dimnames = list(c("a", "b"), c("001", "002")))
  expect_identical(align_group_info_for_matrix(mat, metadata)$Group, c("001", "1"))
  writeLines(c("sample,Group,GROUP", "001,A,B"), path)
  expect_error(read_user_table(path), "列名重复")
  writeLines(c("id,Site,site", "001,10,11"), path)
  expect_identical(names(read_user_table(path)), c("Site", "site"))
  writeLines(c("node,Module", "01,001", "02,1"), path)
  expect_identical(read_user_table(path)$Module, c("001", "1"))
})

test_that("STRING column names match defaults while preserving custom mappings", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  writeLines(c("Node1,Node2,Combined_Score,Assay", "001,002,0.8,A", "002,003,0.9,B"), path)
  edges <- read_user_table(path)
  expect_identical(names(edges), c("node1", "node2", "combined_score", "Assay"))
  result <- safe_graph_builder("stringdb", list(stringdb = edges), graph_builder_params("stringdb"))
  expect_true(result$ok, info = result$trace)
  expect_setequal(igraph::vertex_attr(result$value, "name"), c("001", "002", "003"))
  expect_setequal(igraph::edge_attr(result$value, "Assay"), c("A", "B"))
  writeLines(c("proteinA,proteinB,Signal", "001,002,0.8", "002,003,0.9"), path)
  custom <- read_user_table(path, requested_type = "stringdb")
  expect_identical(names(custom), c("proteinA", "proteinB", "Signal"))
  result <- safe_graph_builder("stringdb", list(stringdb = custom),
    list(node1_col = "proteinA", node2_col = "proteinB", score_col = "Signal"))
  expect_true(result$ok, info = result$trace)
  writeLines(c("Node1,node1,Node2,Combined_Score", "001,002,003,0.8"), path)
  expect_error(read_user_table(path), "列名重复")
})

test_that("two and multiple matrices pass independent thresholds, transforms and scopes", {
  a <- workbench_fixture("matrix")
  b <- workbench_fixture("matrix_b")
  c_mat <- b
  rownames(c_mat) <- paste0("C", seq_len(nrow(b)))
  params <- graph_builder_params("double_matrix", proc = "BH", r_threshold = NULL, p_threshold = NULL,
                                 transform_method = c("none", "log2"))
  stopifnot(!any(c("r.threshold", "p.threshold") %in% names(params)))
  cross <- safe_graph_builder("double_matrix", list(matrix_a = a, matrix_b = b), params)
  expect_true(cross$ok, info = cross$trace)
  expect_equal(igraph::ecount(cross$value), nrow(a) * nrow(b))
  expect_true(all(c("p_adjusted", "p_value") %in% igraph::edge_attr_names(cross$value)))
  expect_setequal(igraph::vertex_attr(cross$value, "matrix_source"), c("mat1", "mat2"))
  params$edge_scope <- "all"
  params$transfrom.method <- list("none", "log2", "none")
  joint <- safe_graph_builder("multi_matrix", list(matrices = list(a = a, b = b, Extra = c_mat)), params)
  expect_true(joint$ok, info = joint$trace)
  expect_equal(igraph::ecount(joint$value), choose(18, 2))
  expect_true("Extra" %in% igraph::vertex_attr(joint$value, "matrix_source"))
  params <- graph_builder_params("double_matrix", r_threshold = 0.8, p_threshold = NULL)
  filtered <- safe_graph_builder("double_matrix", list(matrix_a = a, matrix_b = b), params)
  expect_true(filtered$ok, info = filtered$trace)
  expect_true(all(abs(igraph::edge_attr(filtered$value, "correlation")) >= 0.8))
  spiec <- graph_builder_params("multi_matrix", method = "SpiecEasi", spiec_method = "glasso")
  expect_identical(spiec$SpiecEasi.method, "glasso")
  expect_false(any(c("proc", "r.threshold", "p.threshold") %in% names(spiec)))
  expect_error(graph_builder_params("matrix", method = "Hmisc", cor_method = "kendall"), "Hmisc")
})

test_that("all supplied-module variants omit unsupported clustering parameters", {
  data <- load_gallery_example_tables(testthat::test_path("../.."))
  modules <- rbind(data$modules, data.frame(node = rownames(data$matrix_b), module = "D"))
  inputs <- list(
    edge_table = list(edge_table = data$edges, module_table = data$modules),
    adjacency = list(adjacency = data$adjacency, module_table = data$modules),
    double_matrix = list(matrix_a = data$matrix, matrix_b = data$matrix_b, module_table = modules)
  )
  for (mode in names(inputs)) {
    result <- safe_graph_builder(mode, inputs[[mode]], list(module.method = "Walktrap"))
    expect_true(result$ok, info = result$trace)
    expect_true("Modularity" %in% igraph::vertex_attr_names(result$value))
  }
  expect_false(safe_graph_builder("wgcna_tom", list(tom = data$tom))$ok)
})

test_that("GO, pie and signed consensus retain expected node and edge fields", {
  go <- data.frame(ONTOLOGY = c("CC", "BP"), ID = c("GO:1", "GO:2"), Count = c(1, 2))
  result <- safe_graph_builder("enrich_go", list(enrich_go = go))
  expect_true(result$ok, info = result$trace)
  expect_equal(igraph::vcount(result$value), 5L)
  expect_true(all(c("name", "node", "node_size", "Modularity") %in% igraph::vertex_attr_names(result$value)))
  nodes <- data.frame(id = paste0("OTU", 1:6), A = 1:6, B = 6:1)
  pie <- safe_graph_builder("pie", list(edge_table = workbench_fixture("edges"), node_table = nodes))
  expect_true(pie$ok, info = pie$trace)
  expect_equal(igraph::vertex_attr(pie$value, "A"), 1:6)
  graph <- safe_graph_builder("edge_table", list(edge_table = workbench_fixture("edges")))$value
  expect_equal(builder_consensus_matrix(graph)["OTU2", "OTU6"], -0.41)
  expect_error(builder_consensus_matrix(igraph::make_ring(3, directed = TRUE)), "无向")
})

test_that("only explicit build actions register graphs, keeping all matrix settings for replay", {
  registry <- registry_new()
  registry_add(registry, "M1", "matrix", workbench_fixture("matrix"))
  registry_add(registry, "M2", "matrix", workbench_fixture("matrix_b"))
  shiny::testServer(mod_graph_builder_server, args = list(registry = registry), {
    session$setInputs(source_id = "obj_0001", source_id_b = "obj_0002", builder = "double_matrix",
      graph_name = "joined", method = "cor", cor_method = "pearson", proc = "BH",
      module_method = "Fast_greedy", filter_r = FALSE, filter_p = FALSE, edge_scope = "cross",
      transform_method = "none", transform_obj_0002 = "log2", seed = 1115, top_modules = 15)
    expect_equal(registry_count(registry), 2L)
    expect_match(output$source_summary$html, "36 对候选关联")
    session$setInputs(build = 1L)
    expect_identical(status(), "")
    item <- registry_get(registry, last_result()$id)
    expect_identical(item$params$transfrom.method, c("none", "log2"))
    expect_identical(item$params$source_ids, c("obj_0001", "obj_0002"))
    expect_equal(item$summary$edges, 36L)
    session$setInputs(edge_scope = "all")
    expect_equal(registry_count(registry), 3L)
    session$setInputs(build = 2L)
    expect_equal(registry_get(registry, last_result()$id)$summary$edges, 66L)
  })
  runs <- shiny::isolate(registry$runs)
  expect_length(runs, 2L)
  expect_identical(runs[[1L]]$inputs, c("obj_0001", "obj_0002"))
  expect_match(runs[[1L]]$insights[[1L]]$details[["推断与筛选"]], "只保留跨矩阵")
  for (run in runs) builder_replay_case(run)
})

test_that("TOM replay includes both the module table and optional node attributes", {
  registry <- registry_new()
  mods <- workbench_fixture("modules")
  registry_add(registry, "TOM", "wgcna_tom", workbench_fixture("tom"))
  registry_add(registry, "labels", "module_table", mods)
  registry_add(registry, "attributes", "node_table", data.frame(name = mods$node, role = paste0("role", 1:6)))
  shiny::testServer(mod_graph_builder_server, args = list(registry = registry), {
    session$setInputs(source_id = "obj_0001", module_id = "obj_0002", annotation_id = "obj_0003",
                      builder = "wgcna_tom", seed = 1115, tom_threshold = 0.2, tom_top_k = 0, graph_name = "tom_graph")
    session$setInputs(build = 1L)
    expect_identical(status(), "")
    session$setInputs(module_id = "", build = 2L)
    expect_match(status(), "模块表")
  })
  runs <- shiny::isolate(registry$runs)
  expect_length(runs, 1L)
  expect_identical(runs[[1L]]$inputs, c("obj_0001", "obj_0002", "obj_0003"))
  expect_true("role" %in% igraph::vertex_attr_names(runs[[1L]]$output_items[[1L]]$data))
  builder_replay_case(runs[[1L]])
})

test_that("RMT results apply only to the scanned matrix and options", {
  registry <- registry_new()
  registry_add(registry, "rmt", "matrix", workbench_fixture("rmt_matrix"))
  shiny::testServer(mod_rmt_builder_server, args = list(registry = registry), {
    session$setInputs(source_id = "obj_0001", method = "cor", cor_method = "pearson",
      transform_method = "none", module_method = "Fast_greedy", graph_name = "rmt_graph",
      proc = "none", p_threshold = 1, seed = 1115, nr_thresholds = 21, min_dim = 40,
      unfold = "gaussian", bandwidth = "nrd0", drop_zeros = TRUE, drop_outliers = TRUE,
      spacing = 3, metric = "auto_score")
    session$setInputs(run_rmt = 1L)
    expect_identical(status(), "")
    chosen <- current_scan()$chosen_threshold
    expect_true(chosen %in% current_scan()$scores$threshold)
    expect_match(output$assessment$html, sprintf("推荐阈值 %.6g", chosen), fixed = TRUE)
    expect_match(output$assessment$html, sprintf("实际评分 %d 个点", nrow(current_scan()$scores)), fixed = TRUE)
    submitted <- if (chosen != 0.5) 0.5 else 0.4
    session$setInputs(r_threshold = submitted, build = 1L)
    expect_identical(registry_get(registry, last_id())$params$r.threshold, submitted)
    session$setInputs(p_threshold = 0.05)
    expect_null(last_id())
    expect_identical(current_scan()$chosen_threshold, chosen)
    session$setInputs(nr_thresholds = 25)
    expect_null(current_scan())
    expect_false(grepl("推荐阈值", output$assessment$html))
    session$setInputs(build = 2L)
    expect_equal(registry_count(registry), 3L)
    session$setInputs(min_dim = 150, run_rmt = 2L)
    expect_null(current_scan())
    expect_match(output$assessment$html, "暂无推荐阈值")
    expect_match(status(), "最小有效维度")
  })
  runs <- shiny::isolate(registry$runs)
  expect_identical(unname(vapply(runs, function(x) x$kind, "")), c("rmt", "rmt_build"))
  expect_identical(runs[[2L]]$inputs, c("obj_0001", "obj_0002"))
  expect_identical(runs[[1L]]$tables[[1L]], runs[[1L]]$output_items[[1L]]$data$scores)
  expect_s3_class(runs[[1L]]$plots[[1L]], "ggplot")
  expect_match(runs[[2L]]$insights[[1L]]$details[["扫描与构网"]], "实际使用 0.[45]")
  for (run in runs) builder_replay_case(run)
})

test_that("RMT interpretation uses the returned point, scored neighbors, boundaries and ties", {
  value <- list(chosen_threshold = 0.5,
    scores = data.frame(threshold = c(0.3, 0.5, 0.7), auto_score = c(1.1, 1.2, 1.2), eff_dim = c(80, 75, 65)),
    meta = list(N = 100, params = list(nr_thresholds = 4L, min.mat.dim = 60L)))
  describe <- function(x) rmt_interpretation(x, "fixture", "cor", "pearson")
  text <- describe(value)
  expect_match(text$lead, "推荐阈值 0.5.*1.2.*并列最高.*75")
  expect_match(text$details[["扫描位置"]], "3 个点.*第 2 个")
  expect_match(text$details[["相邻阈值"]], "0.3.*1.1.*80.*0.7.*1.2.*65")
  expect_match(text$details[["提前结束"]], "4 个点.*60")
  value$chosen_threshold <- 0.7
  expect_match(describe(value)$details[["扫描位置"]], "上边界")
  expect_false(grepl("0.3", describe(value)$details[["相邻阈值"]], fixed = TRUE))
  value$chosen_threshold <- 0.3
  expect_match(describe(value)$details[["扫描位置"]], "下边界")
  expect_false(grepl("最高", describe(value)$lead))
  value$scores <- value$scores[1L, ]
  expect_match(describe(value)$details[["相邻阈值"]], "无法比较")
  value$chosen_threshold <- NA_real_
  expect_null(rmt_recommended_row(value))
  expect_match(describe(value)$title, "暂无推荐")
  expect_match(describe(NULL)$title, "暂无推荐")
})
