# Run with the same installed ggNetView version as inst/app/global.R.
for (file in c("app_validation", "app_adapters", "app_graph_builders", "app_compare_environment", "app_replay_compare",
               "app_registry", "app_task_feedback", "app_ui_helpers", "app_layout_controls", "app_gallery_presets")) {
  sys.source(testthat::test_path("../../R", paste0(file, ".R")), envir = environment())
}
sys.source(testthat::test_path("../../R/app_network_tests.R"), envir = environment())
sys.source(testthat::test_path("../../inst/app/modules/mod_network_tests.R"), envir = environment())
sys.source(testthat::test_path("../../inst/app/modules/mod_compare_environment.R"), envir = environment())
.ggnetview_backend <- asNamespace("ggNetView")
comparison_fixture <- function() {
  mat <- utils::read.csv(testthat::test_path("../../inst/extdata/phase2_example_matrix.csv"), row.names = 1)
  list(mat = mat, env = gallery_environment_fixture(mat)$env)
}

# Evaluate the actual exported lines outside the module environment, with
# the same inputs and helper contract as the standalone R script.
check_comparison_replay <- function(run) {
  replay <- new.env(parent = as.environment("package:stats"))
  for (file in c("app_validation", "app_adapters", "app_graph_builders", "app_compare_environment",
                 "app_replay_compare")) {
    sys.source(testthat::test_path("../../R", paste0(file, ".R")), envir = replay)
  }
  replay$.ggnetview_backend <- asNamespace("ggNetView")
  replay$checked <- function(result) {
    if (!isTRUE(result$ok)) stop(result$message, result$trace)
    result$value
  }
  replay$inputs <- stats::setNames(lapply(run$input_items, "[[", "data"),
                                   vapply(run$input_items, "[[", "", "name"))
  replay$params <- run$params
  replay$extras <- run$extras
  lines <- compare_replay_lines(run)
  suppressMessages(suppressWarnings(eval(parse(text = lines), envir = replay)))
  expect_identical(names(replay$outputs), names(run$outputs))
  for (key in names(run$outputs)) {
    actual <- replay$outputs[[key]]
    saved <- run$output_items[[run$outputs[[key]]]]$data
    if (key == "plot") {
      expect_identical(class(actual), class(saved))
      if (run$kind != "grouped") {
        expect_equal(lapply(actual$layers, function(layer) class(layer$geom)[1]),
                     lapply(saved$layers, function(layer) class(layer$geom)[1]))
      }
    } else expect_equal(actual, saved)
  }
}

test_that("heatmap input orientation and order use exact sample IDs", {
  x <- comparison_fixture()
  indices <- c(4, 1, 3, 5, 2)
  by_row <- align_environment_samples(x$mat, x$env[indices, ])
  by_col <- align_environment_samples(x$mat, t(x$env[indices, ]))
  expect_equal(by_row, by_col)
  expect_equal(rownames(by_col$spec), colnames(x$mat))
  expect_equal(x$env, by_col$env)
  rownames(x$env)[1] <- "S0"
  expect_error(align_environment_samples(x$mat, x$env), "样本 ID")
  expect_error(align_environment_samples(x$mat, x$env[-1, ]), "样本 ID")
})

test_that("heatmap summaries count inclusive raw P and keep a separate BH column", {
  tbl <- data.frame(ID = c("OTU1", "OTU2", "OTU3"), Type = "Moisture",
                    Pvalue = c(0.05, 0.8, NA), Correlation = c(0.8, 0.6, NA),
                    p_signif = c("*", "", NA))
  result <- interpret_environment_links(tbl)
  expect_equal(result$summary$significant_count, 1)
  expect_equal(result$details$Pvalue_BH, stats::p.adjust(tbl$Pvalue, "BH"))
  expect_equal(result$details$Pvalue, tbl$Pvalue)
  expect_true(is.na(interpret_environment_links(tbl[3, ])$summary$strongest_link))
})

test_that("single-column blocks preserve raw correlations and do not change ggNetView", {
  x <- comparison_fixture()
  original <- body(ggNetView::gglink_heatmaps)
  heatmap <- safe_environment_heatmap(x$env, t(x$mat),
    env_blocks = "Climate: temperature,pH\nWater: moisture")
  expect_true(heatmap$ok, info = heatmap$trace)
  stats <- heatmap$value$stats
  one <- stats[stats$Type == "moisture" & stats$ID == "OTU1", ]
  direct <- stats::cor.test(as.numeric(x$mat["OTU1", ]), x$env$moisture)
  expect_equal(one$Correlation, unname(direct$estimate))
  expect_equal(one$Pvalue, direct$p.value)
  expect_identical(body(ggNetView::gglink_heatmaps), original)
})

test_that("grouped fixture and grouped layout support every named sample", {
  grouped <- gallery_grouped_fixture()
  expect_equal(ncol(grouped$matrix), 18L)
  expect_equal(as.integer(table(grouped$sample_metadata$Group)), c(6L, 6L, 6L))
  result <- safe_multi_group_network(grouped$matrix, grouped$sample_metadata,
    params = list(layout = "circle", layout_module = "random", r.threshold = 0.7,
                  p.threshold = 0.05, proc = "none"))
  expect_true(result$ok, info = result$trace)
  expect_true(all(result$value$group_info$included))
  expect_s3_class(result$value$plot, "patchwork")
  summary <- grouped_network_summary(result$value)
  expect_equal(summary$Group, c("KO", "OE", "WT"))
  expect_equal(summary$nodes, c(21L, 19L, 20L))
  expect_equal(summary$edges, c(47L, 21L, 28L))
  expect_equal(summary$density, summary$edges / choose(summary$nodes, 2))
  params <- list(method = "cor", cor.method = "pearson", r.threshold = 0.7, p.threshold = 0.05,
                 proc = "none", group_metadata = "groups")
  insight <- grouped_network_insight(summary, params)
  expect_match(insight$lead, "KO.*22.4%.*OE.*12.3%")
  expect_match(insight$details[["连接筛选"]], "原始 P < 0.05")
  summary$included[1] <- FALSE
  summary$density[2:3] <- 0.5
  params$group_metadata <- NULL
  insight <- grouped_network_insight(summary, params)
  expect_match(insight$lead, "密度均为 50%")
  expect_match(insight$note, "KO.*样本不足.*自动分组")
  expect_equal(filter_function_call_args(ggNetView::ggNetView_multi_link,
                                        list(group_layout = "row"))$group_layout, "row")
})

test_that("column and block Mantel methods match package calls", {
  x <- comparison_fixture()
  spec <- as.data.frame(t(x$mat))
  params <- environment_mantel_params(method = "spearman", alternative = "less", permutations = 9L)
  params$mantel_kind <- "col_vs_col"
  pairwise <- safe_mantel_table(spec[, 1:2], x$env[, 1:2], params)
  expected <- ggNetView::mantel_pairwise(spec[, 1:2], x$env[, 1:2], method = "spearman",
                                         alternative = "less", permutations = 9L, seed = 1115L)
  expect_equal(pairwise$value, expected)
  params$env_blocks <- "Climate: 1,2\nWater: 3"
  params$spec_blocks <- "A: 1,2,3\nB: 4,5,6"
  control <- data.frame(control = c(1, 5, 2, 4, 3), row.names = rownames(spec))
  partial <- safe_mantel_blocks(spec, x$env, params, control = control)
  expected <- ggNetView::mantel_between_blocks(spec, x$env,
    spec_select = list(A = 1:3, B = 4:6), env_select = list(Climate = 1:2, Water = 3),
    test_type = "mantel.partial", env_ctrl = control, method = "spearman",
    spec_dist_method = "bray", env_dist_method = "euclidean", permutations = 9L, seed = 1115L)
  expect_equal(partial$value[, names(expected)], expected)
  expect_equal(partial$value$method, rep("mantel.partial", 4L))
  params$mantel_scope <- "partial"
  description <- environment_association_insight(
    interpret_environment_links(partial$value)$details, params, "偏 Mantel 检验")
  expect_match(description$details[["距离与置换"]], "bray.*euclidean.*控制协变量.*右尾.*9")
  expect_match(description$lead, "样本间距离")
  params$mantel_scope <- "columns"
  expect_match(environment_mantel_text(params, FALSE), "逐列.*左尾.*9")
  expect_match(environment_mantel_text(list(), TRUE), "逐列.*双侧.*999")
})

test_that("parameter changes do not register results and standalone Mantel has no stale plot", {
  x <- comparison_fixture()
  registry <- registry_new()
  mat <- registry_add(registry, "mat", "matrix", x$mat)
  env <- registry_add(registry, "env", "env_matrix", x$env)
  shiny::testServer(mod_compare_environment_server,
    args = list(registry = registry, section = "environment"), {
      session$setInputs(task = "standard", spec_id = mat$id, env_id = env$id, cor_method = "pearson")
      expect_equal(registry_count(registry), 2L)
      suppressWarnings(session$setInputs(run_environment = 1))
      expect_s3_class(latest()$plot, "ggplot")
      expect_equal(latest()$tab, "plot")
      expect_equal(nrow(latest()$tables$stats), 18L)
      expect_match(output$insight$html, "2 对并列最强.*OTU2 与 pH.*负相关")
      expect_match(output$insight$html, "18 项有效检验.*BH 校正 P")
      count <- registry_count(registry)
      session$setInputs(results = "stats")
      expect_match(output$insight$html, "OTU2 与 pH")
      session$setInputs(cor_method = "spearman")
      expect_match(output$insight$html, "请重新运行")
      expect_false(grepl("OTU2", output$insight$html))
      expect_length(registry$runs, 1L)
      expect_identical(registry$runs[[1L]]$params$cor.method, "pearson")
      session$setInputs(task = "mantel", mantel_permutations = 9L, mantel_kind = "block_vs_col")
      expect_equal(registry_count(registry), count)
      session$setInputs(run_mantel = 1)
      expect_null(latest()$plot)
      expect_equal(latest()$tab, "stats")
      expect_equal(nrow(latest()$tables$stats), 3L)
      expect_match(output$insight$html, "样本间距离")
      expect_match(output$insight$html, "右尾.*设为 9")
      registry_delete(registry, env$id)
      session$flushReact()
      expect_match(output$insight$html, "请重新运行")
      session$setInputs(run_mantel = 2L)
      expect_null(latest())
      expect_length(registry$runs, 2L)
    })
  runs <- shiny::isolate(registry$runs)
  expect_identical(runs[[1]]$inputs, c(mat$id, env$id))
  expect_identical(names(runs[[1]]$outputs), c("plot", "stats", "summary", "report"))
  expect_identical(names(runs[[2]]$outputs), c("stats", "summary", "report"))
  expect_length(runs[[2]]$plots, 0L)
  expect_match(runs[[1]]$insights[[1]]$lead, "OTU2 与 pH")
  expect_equal(runs[[1]]$tables[["跨矩阵检验"]][["BH 校正 P"]],
               runs[[1]]$output_items[[runs[[1]]$outputs[["stats"]]]]$data$Pvalue_BH)
  for (run in runs) check_comparison_replay(run)
})

test_that("triple heatmap labels refer to the features actually joined by ID", {
  x <- comparison_fixture()
  graph <- ggNetView::build_graph_from_mat(x$mat, method = "cor", r.threshold = 0.2, p.threshold = 1)
  params <- list(feature_count = 3L, cor.method = "pearson", link_p_adjust = "BH")
  result <- safe_environment_triple_heatmap(x$env, t(x$mat), graph, params = params)
  expect_true(result$ok, info = result$trace)
  expect_true(all(names(result$value$experiment) %in% result$value$nodes$node))
  layers <- ggplot2::ggplot_build(result$value$plot)$data
  labels <- Filter(function(layer) "angle" %in% names(layer) && all(layer$angle == 52), layers)
  expect_true(length(labels) > 0L)
  expect_setequal(as.character(labels[[1L]]$label), names(x$env))
  insight <- triple_association_insight(result$value, params)
  expect_match(insight$lead, "OTU2 与 pH.*BH 校正 P = 0.6356")
  expect_match(insight$details[["检验结果"]], "9 项有效检验")
  expect_false(grepl("原始 P", paste(unlist(insight), collapse = " ")))
})

test_that("intersections use named endpoints, selected groups and graph direction", {
  make_graph <- function(from, to, directed = FALSE) {
    igraph::graph_from_data_frame(data.frame(from, to), directed = directed)
  }
  graphs <- list(A = make_graph(c("a", "b", "b", "c"), c("b", "a", "c", "c")),
                 B = make_graph(c("b", "c"), c("a", "b")),
                 C = make_graph("a", "b", TRUE))
  params <- list(link_level = "Module&Node", sig_by = "FDR")
  result <- list(comparison_pairs = list(c("A", "B")), info = data.frame(overlap = 1L))
  insight <- network_comparison_insight(graphs, result, params)
  expect_match(insight$lead, "共有 3 个.*共有 2 条（100%）")
  expect_match(insight$details[["连接密度"]], "密度均为 66.7%")
  expect_match(insight$details[["模块重叠"]], "BH.*保留 1 个模块对")
  result$comparison_pairs <- NULL
  params$link_level <- "Node"
  insight <- network_comparison_insight(graphs, result, params)
  expect_match(insight$note, "有向和无向")
  expect_false("模块重叠" %in% names(insight$details))
  graphs <- list(C = graphs$C, D = make_graph("b", "a", TRUE))
  expect_match(network_comparison_insight(graphs, result, params)$lead, "共有 0 条")
  graphs$D <- igraph::delete_vertex_attr(graphs$D, "name")
  expect_match(network_comparison_insight(graphs, result, params)$lead, "节点名称")
})

test_that("association insights separate missing, tied and adjusted outcomes", {
  rows <- data.frame(ID = c("A", "B", "C", "D"), Type = "pH", Correlation = c(-0.9, 0.9, 0, NA),
                     Pvalue = c(1e-7, 0.05, 1, NA))
  params <- list(cor.method = "spearman", module_index = "eigengene", drop_nonsig = TRUE)
  describe <- function(df) environment_association_insight(
    interpret_environment_links(df)$details, params, "模块与环境热图")
  insight <- describe(rows)
  expect_match(insight$context, "模块第一主成分.*spearman")
  expect_match(insight$lead, "2 对并列最强.*模块 A.*负相关.*1e-07")
  expect_match(insight$details[["检验结果"]], "3 项检验.*2 项原始 P.*BH.*1 项")
  expect_match(insight$details[["关联方向"]], "1 对为正，1 对为负，1 对为零")
  expect_match(insight$details[["缺失情况"]], "1 对缺少系数，1 对缺少 P 值")
  expect_match(insight$note, "隐藏或合并")
  expect_match(describe(rows[3, ])$lead, "均为 0")
  expect_match(describe(rows[4, ])$lead, "没有可用的相关系数")
  expect_match(describe(rows[0, ])$lead, "没有返回")
  rows$Pvalue <- NA_real_
  expect_match(describe(rows)$lead, "P 值缺失")
})

test_that("network runs preserve named graph inputs and group memberships for offline replay", {
  x <- comparison_fixture()
  graph <- ggNetView::build_graph_from_mat(x$mat, method = "cor", r.threshold = 0.2, p.threshold = 1)
  registry <- registry_new()
  a <- registry_add(registry, "A", "graph", graph)
  b <- registry_add(registry, "B", "graph", graph)
  g <- gallery_grouped_fixture()
  matrix <- registry_add(registry, "特征", "matrix", g$matrix)
  groups <- registry_add(registry, "分组", "sample_metadata", g$sample_metadata)
  shiny::testServer(mod_compare_environment_server, args = list(registry = registry, section = "compare"), {
    session$setInputs(task = "compare", compare_graph_ids = c(b$id, a$id), link_level = "Node",
                      comparison_pairs = "B,A", single_layout = "forceatlas2", layout_module = "random",
                      iterations = 80, module_strength = 0.25, gravity = 0.125, strong_gravity = TRUE,
                      prevent_overlap = TRUE, overlap_padding = 0.15)
    suppressWarnings(session$setInputs(run_compare = 1))
    expect_identical(registry$runs[[1]]$inputs, c(b$id, a$id))
    expect_false(any(c("topology", "overlap") %in% names(registry$runs[[1]]$outputs)))
    session$setInputs(task = "grouped", multi_matrix_id = matrix$id, multi_group_id = groups$id,
                      multi_r = 0.7, multi_p = 0.05, multi_proc = "none", run_multi_group = 1)
    expect_identical(registry$runs[[2]]$inputs, c(matrix$id, groups$id))
    for (run in registry$runs) {
      expect_identical(run$params$layout, "forceatlas2")
      expect_true(run$params$strong_gravity)
      expect_identical(run$params$iterations, 80L)
      expect_equal(run$params$overlap_padding, 0.15)
    }
    expect_equal(registry$runs[[2]]$tables[[1]][["边数"]], c(47L, 21L, 28L))
    expect_match(registry$runs[[2]]$method, "Pearson")
  })
  runs <- shiny::isolate(registry$runs)
  expect_equal(unname(vapply(runs, "[[", "", "kind")), c("compare", "grouped"))
  expect_setequal(unlist(lapply(runs, "[[", "outputs"), use.names = FALSE),
                  setdiff(shiny::isolate(names(registry$items)), c(a$id, b$id, matrix$id, groups$id)))
  for (run in runs) check_comparison_replay(run)
})

test_that("adaptive, module, triple and partial Mantel actions each capture and reproduce one run", {
  x <- comparison_fixture()
  registry <- registry_new()
  mat <- registry_add(registry, "特征", "matrix", x$mat)
  env <- registry_add(registry, "环境", "env_matrix", x$env)
  graph <- registry_add(registry, "网络", "graph",
    ggNetView::build_graph_from_mat(x$mat, method = "cor", r.threshold = 0.2, p.threshold = 1))
  control <- registry_add(registry, "协变量", "env_matrix",
    data.frame(control = c(3, 5, 4, 2, 1), row.names = rev(rownames(x$env))))
  shiny::testServer(mod_compare_environment_server, args = list(registry = registry, section = "environment"), {
    session$setInputs(task = "adaptive", spec_id = mat$id, env_id = env$id, draw_curves = TRUE)
    suppressWarnings(session$setInputs(run_environment_manual = 1))
    suppressWarnings(session$setInputs(task = "module", module_graph_id = graph$id, module_layout = "forceatlas2",
                                       iterations = 70, linlog = TRUE, prevent_overlap = TRUE,
                                       overlap_mode = "fixed", overlap_span_mm = 145, run_module_environment = 1))
    suppressWarnings(session$setInputs(task = "triple", triple_graph_id = graph$id,
                                       triple_link_adjust = "BH", run_environment_triple = 1))
    session$setInputs(task = "mantel", mantel_scope = "partial", control_id = control$id,
                      spec_blocks = "A: 1,2,3\nB: 4,5,6", env_blocks = "Climate: 1,2\nWater: 3",
                      mantel_permutations = 9L, run_mantel = 1)
    expect_length(registry$runs, 4L)
  })
  runs <- shiny::isolate(registry$runs)
  expect_equal(unname(vapply(runs, "[[", "", "kind")), c("adaptive", "module", "triple", "mantel"))
  expect_identical(runs[[2]]$inputs, c(mat$id, env$id, graph$id))
  expect_identical(runs[[2]]$params$layout, "forceatlas2")
  expect_equal(runs[[2]]$params$overlap_span_mm, 145)
  expect_true(runs[[2]]$params$linlog)
  expect_identical(runs[[4]]$inputs, c(mat$id, env$id, control$id))
  expect_true("BH 校正 P" %in% names(runs[[3]]$tables[[1]]))
  expect_match(runs[[4]]$method, "偏 Mantel")
  for (run in runs) check_comparison_replay(run)
})

test_that("report errors do not clear a successful result", {
  isolated <- mod_compare_environment_server
  environment(isolated) <- new.env(parent = environment(mod_compare_environment_server))
  environment(isolated)$analysis_record <- function(...) stop("记录失败")
  x <- comparison_fixture()
  registry <- registry_new()
  mat <- registry_add(registry, "mat", "matrix", x$mat)
  env <- registry_add(registry, "env", "env_matrix", x$env)
  shiny::testServer(isolated, args = list(registry = registry, section = "environment"), {
    session$setInputs(task = "mantel", spec_id = mat$id, env_id = env$id, mantel_permutations = 9L,
                      mantel_kind = "block_vs_col", run_mantel = 1)
    expect_equal(nrow(latest()$tables$stats), 3L)
    expect_match(status(), "记录失败")
    expect_equal(registry_count(registry), 5L)
  })
})
