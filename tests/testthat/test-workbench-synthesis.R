# Use the live recording and snapshot helpers. Only the tiny output tables are
# supplied by hand to cover ties and incompatible scenarios deterministically.
synthesis_env <- new.env(parent = globalenv())
for (file in c("registry", "ui_helpers", "analysis_exports", "report_synthesis")) {
  sys.source(testthat::test_path("../../R", paste0("app_", file, ".R")), envir = synthesis_env)
}

synthesis_case <- function(directed = FALSE) {
  e <- synthesis_env
  reg <- e$registry_new()
  graph <- igraph::graph_from_edgelist(matrix(c("A", "B", "A", "C", "D", "E"), ncol = 2L, byrow = TRUE), directed)
  graph <- igraph::set_vertex_attr(graph, "Degree", value = rep(99, 5L))
  graph <- igraph::set_vertex_attr(graph, "Modularity", value = c("X", "X", "X", "Y", "Y"))
  graph <- igraph::set_edge_attr(graph, "weight", value = c(.8, .5, .6))
  graph <- igraph::set_edge_attr(graph, "correlation", value = c(.8, -.5, .6))
  key <- e$registry_add(reg, "同名网络", "graph", graph)$id
  record <- function(kind, data, params = list(), field = "node_metrics", stable = TRUE, source = key) {
    save <- function(x) e$registry_add(reg, kind, "result", x, source = source)$id
    out <- stats::setNames(save(data), field)
    if (kind == "attack") out["robustness"] <- save(data.frame(R_index = params$area))
    e$analysis_record(reg, kind, kind, source, out, params, "示例",
      tables = list(data.frame(stable = stable, eigen_real_max = if (stable) -1 else 1)),
      extras = list(is_graph = TRUE))
  }
  snapshot <- function() e$analysis_snapshot(reg, key)
  list(reg = reg, graph = graph, key = key, add = record, snapshot = snapshot,
       report = function() e$report_synthesis(snapshot()))
}

test_that("real v0.5.0 scores from a disconnected signed graph retain their roles and signs", {
  skip_if_not_installed("ggNetView", "0.5.0")
  s <- synthesis_case()
  g <- tidygraph::as_tbl_graph(s$graph)
  measures <- c("Betweenness", "PageRank")
  cent <- ggNetView::get_node_centrality(g, measures = measures)
  s$add("centrality", as.data.frame(ggNetView::get_graph_nodes(cent)), list(measures = measures))
  roles <- ggNetView::ggnetview_zipi(ggNetView::get_graph_nodes(g), ggNetView::get_graph_adjacency(g),
                                     modularity_col = "Modularity", degree_col = "Degree")
  s$add("zipi", roles$data, field = "zipi")
  influence <- ggNetView::get_node_influence(g, source = "A", signed = TRUE, delta = 1)
  s$add("influence", as.data.frame(ggNetView::get_graph_nodes(influence)),
        list(source = "A", signed = TRUE, delta = 1), "influence")
  press <- ggNetView::press_perturbation(graph_obj = g, source = "A")
  s$add("press", press$response, list(source = "A"), "response", stable = press$stable)
  result <- s$report()[[1L]]
  expect_identical(result$steps, 1:4)
  expect_match(result$highlights[["候选节点"]], "A 的介数最高")
  expect_match(result$highlights[["响应方向"]], "均为正的有 1 个，均为负的有 1 个，均为零的有 2 个")
  expect_match(result$highlights[["响应极值"]], "B 的正向响应.*C 的负向响应")
  expect_true(all(result$tables[[2L]]$影响值 * result$tables[[2L]]$Press > 0))
})

test_that("node scores are matched by name and only the latest requested measures are ranked", {
  s <- synthesis_case()
  cent <- data.frame(name = LETTERS[1:5], Betweenness = c(0, 5, 2, NA, 1), PageRank = c(0, 0, 0, 0, 1))
  s$add("centrality", cent, list(measures = "PageRank"))
  expect_length(s$report(), 0L)
  s$add("centrality", cent, list(measures = "Betweenness"))
  s$add("ivi", data.frame(name = rev(LETTERS[1:5]), IVI = c(1, 1, 2, 4, 3)))
  s$add("zipi", data.frame(name = LETTERS[1:5], type = rep("Peripherals", 5),
    within_module_connectivities = c(0, .25, 1, 0, 0),
    among_module_connectivities = c(.3, .4, .2, 0, 0)), field = "zipi")
  block <- s$report()[[1L]]
  expect_identical(block$key, s$key)
  expect_identical(block$steps, 2:4)
  expect_match(block$highlights[["候选节点"]], "A 的度最高（2）")
  expect_match(block$highlights[["候选节点"]], "B 的介数最高（5），IVI 也最高（4）")
  expect_match(block$highlights[["记录选择"]], "中心性取第 2 步")
  expect_match(block$highlights[["模块角色"]], "5 个有效节点全部归为外围节点")
  expect_false(any(grepl("PageRank", block$highlights)))
  tab <- block$tables[[1L]]
  expect_equal(tab$IVI[tab$节点 == "B"], 4)
  expect_equal(tab$Pi[tab$节点 == "B"], .4)
  expect_true(all(vapply(block$tables, ncol, integer(1)) <= 6L))
})

test_that("unusable scores, flat metrics and tied peaks never yield an invented unique winner", {
  s <- synthesis_case()
  s$add("centrality", data.frame(name = LETTERS[1:5], PageRank = c(.4, .4, .2, NA, NaN)),
        list(measures = "PageRank"))
  s$add("ivi", data.frame(name = LETTERS[1:5], IVI = c(1, 1, 1, NA, Inf)))
  expect_length(s$report(), 0L)
  s$add("ivi", data.frame(name = c("A", "B", "C", "D", "D"), IVI = c(1, 2, 2, 10, 11)))
  block <- s$report()[[1L]]
  expect_match(block$highlights[["候选节点"]], "A、B 的PageRank并列最高")
  expect_match(block$highlights[["候选节点"]], "B、C 的IVI并列最高")
  s$add("centrality", data.frame(name = LETTERS[1:5], PageRank = rep(NA_real_, 5L)),
        list(measures = "PageRank"))
  expect_length(s$report(), 0L)
})

test_that("input versions cannot be pooled even after restoring the same workspace ID", {
  s <- synthesis_case()
  e <- synthesis_env
  s$add("centrality", data.frame(name = LETTERS[1:5], Betweenness = 5:1), list(measures = "Betweenness"))
  other <- e$registry_add(s$reg, "同名网络", "graph", s$graph)
  s$add("ivi", data.frame(name = LETTERS[1:5], IVI = 1:5), source = other$id)
  e$registry_delete(s$reg, s$key)
  e$registry_add_with_id(s$reg, s$key, "同名网络", "graph", s$graph, created_at = Sys.time() + 3600)
  s$add("ivi", data.frame(name = LETTERS[1:5], IVI = 5:1))
  expect_length(s$report(), 0L)
  s$add("centrality", data.frame(name = LETTERS[1:5], Betweenness = 1:5), list(measures = "Betweenness"))
  result <- s$report()
  expect_identical(names(result), paste0(s$key, "_v2"))
  expect_match(result[[1L]]$highlights[["候选节点"]], "E 的介数最高")
  expect_false("记录选择" %in% names(result[[1L]]$highlights))
})

test_that("only compatible signed models and stable Press runs are compared outside the source", {
  s <- synthesis_case(directed = TRUE)
  influence <- data.frame(name = LETTERS[1:5], Influence = c(99, .2, -.1, 0, 0))
  press <- data.frame(name = rev(LETTERS[1:5]), net_response = c(NA, 0, .2, .1, 999))
  s$add("influence", influence, list(source = "A", signed = TRUE, delta = 1), "influence")
  s$add("press", press, list(source = "B"), "response")
  expect_length(s$report(), 0L)
  s$add("press", press, list(source = "A"), "response", stable = FALSE)
  expect_length(s$report(), 0L)
  s$add("press", press, list(source = "A"), "response")
  result <- s$report()[[1L]]
  expect_match(result$highlights[["响应方向"]], "3 个节点可比较")
  expect_match(result$highlights[["响应方向"]], "方向相反的有 1 个")
  expect_match(result$highlights[["连通范围"]], "弱连通分量之外")
  expect_false(any(result$tables[[1L]]$节点 %in% c("A", "E")))
  s$add("influence", influence, list(source = "A", signed = TRUE, delta = -1), "influence")
  expect_length(s$report(), 0L)
  s$add("influence", influence, list(source = "A", signed = FALSE, delta = 1), "influence")
  expect_length(s$report(), 0L)
})

test_that("attack comparisons use only common observations and restrict area comparisons to equal grids", {
  s <- synthesis_case()
  d <- data.frame(metric = "LCC_fraction", fraction = seq(0, 1, by = .2), value = c(.6, .6, .4, .4, .2, 0))
  p <- list(strategy = "targeted", centrality = "degree", decreasing = FALSE, area = .26)
  s$add("attack", d, list(strategy = "random", area = .38), "curve")
  s$add("attack", transform(d, value = c(.6, .4, .2, .2, .2, 0)), p, "curve")
  result <- s$report()[[1L]]
  expect_match(result$highlights[["移除策略"]], "按度从低到高")
  expect_match(result$highlights[["移除策略"]], "低 20 个百分点（3 处差距并列最大）")
  expect_match(result$highlights[["连通性积分"]], "0.38 和 0.26", fixed = TRUE)
  s$add("attack", transform(d[c(1, 2, 3, 6), ], value = c(.6, NA, .6, 0)), p, "curve")
  partial <- s$report()[[1L]]
  expect_false("连通性积分" %in% names(partial$highlights))
  expect_match(partial$highlights[["移除策略"]], "高 20 个百分点")
  expect_equal(nrow(partial$tables[[1L]]), 1L)
  s$add("attack", transform(d[1:3, ], fraction = c(0, .5, 1), value = c(.6, .4, 0)), p, "curve")
  expect_length(s$report(), 0L)
})
