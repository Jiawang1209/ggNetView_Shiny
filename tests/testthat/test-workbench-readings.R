# Regression cases for data-driven readings. Use true ggNetView output when
# available and hand-checkable micrographs for denominators and missing data.
reading_env <- new.env(parent = globalenv())
withr::with_dir(testthat::test_path("../../inst/app"), sys.source("global.R", envir = reading_env))

test_that("the reading is plain text and small nonzero estimates survive formatting", {
  e <- reading_env
  expect_identical(e$insight_num(c(1.0234, 2, NaN, Inf)), c("1.023", "2", "—", "—"))
  expect_identical(e$insight_pct(c(.42, .569, NA)), c("42%", "56.9%", "—"))
  expect_false(e$insight_num(1e-7) == "0")
  html <- as.character(e$analysis_insight("样本", "<script>", c("A" = "B&1"), context = "<b>"))
  expect_match(html, "&lt;script&gt;", fixed = TRUE)
  expect_match(html, "B&amp;1", fixed = TRUE)
  expect_false(grepl("<b>", html, fixed = TRUE))
})

test_that("reachable pairs, closure, degree and controls use correct populations", {
  e <- reading_env
  g <- igraph::make_graph(c(1,2, 2,3, 1,3, 4,5), directed = FALSE)
  g <- igraph::set_vertex_attr(g, "name", value = LETTERS[1:5])
  g <- igraph::set_edge_attr(g, "correlation", value = c(.8, -.7, .9, .9))
  graph <- list(name = "分离网络", data = g, params = list(method = "Hmisc"))
  result <- e$safe_topology(tidygraph::as_tbl_graph(g), list(bootstrap = 0L))
  expect_true(result$ok, info = result$trace)
  tb <- result$value$topology
  before <- tb
  page <- as.character(e$topology_structure_reading(graph, tb, list(bootstrap = 0), FALSE))
  expect_match(page, "2 个连通分量")
  expect_match(page, "3 个节点（60%）")
  expect_match(page, "40% 可以互相到达")
  expect_match(page, "3 条正相关（75%）")
  expect_false(grepl("对照均值", page))
  expect_identical(tb, before)
  tb$Random_nerwork[tb$Topology == "Transitivity_global"] <- .1
  ref <- as.character(e$topology_structure_reading(graph, tb, list(bootstrap = 3), FALSE))
  expect_match(ref, "高于对照均值 0.1", fixed = TRUE)
  expect_match(ref, "不能用于判断统计显著性")
  expect_false(grepl("显著高于", ref))
  graph$data <- igraph::make_graph(c(1,2, 2,3, 3,1, 3,1), directed = TRUE)
  page <- as.character(e$topology_structure_reading(graph, tb, list(bootstrap = 0), FALSE))
  expect_match(page, "忽略边的方向")
  expect_match(page, "重边")
  expect_false(grepl("形成三角形", page))
})

test_that("node readings only rank requested metrics and keep ties", {
  e <- reading_env
  tb <- data.frame(name = c("A", "B", "<C>"), IVI = c(1, 10, 100),
                   Betweenness = c(1,1,NaN), PageRank = c(0.4,0.4,0.2))
  params <- list(measures = "PageRank", weighted = FALSE)
  card <- as.character(e$topology_nodes_reading(tb, "node_centrality", params, "网"))
  expect_match(card, "A、B 并列第一")
  expect_false(grepl("IVI|&lt;C&gt;", card))
  params$measures <- "Betweenness"
  flat <- as.character(e$topology_nodes_reading(tb, "node_centrality", params, "网"))
  expect_match(flat, "无法据此区分")
  expect_match(flat, "1 个非有限值")
  ivi <- as.character(e$topology_nodes_reading(tb, "node_ivi", list(d=3), "网"))
  expect_match(ivi, "&lt;C&gt; 排名第一")
  expect_false(grepl("PageRank", ivi))
})

test_that("sample and random-removal readings respect failures and comparable data", {
  e <- reading_env
  item <- list(name = "全网", data = igraph::make_ring(5))
  stats <- data.frame(Sample = LETTERS[1:4], Node = c(5,4,0,2), Edge = c(5,3,0,1),
                      Status = c("OK","OK","No present OTUs in graph","Failed: x"))
  text <- as.character(e$topology_samples_reading(stats, item, "矩阵"))
  expect_match(text, "4 个样本中有 2 个成功")
  expect_match(text, "B 仅覆盖部分节点")
  expect_match(text, "C 的非零特征")
  expect_match(text, "D 未进入汇总")
  stats$Status <- "Failed"
  expect_match(as.character(e$topology_samples_reading(stats, item, "矩阵")), "0 个成功")
  tb <- data.frame(Proportion.removed = c(.5,.5,.5,1), remain.mean = c(.35,.4,NA,0),
                   weighted = c("weighted","unweighted","weighted","weighted"), Sample = c("A","A","B","A"))
  card <- as.character(e$topology_removal_reading(tb, list(bootstrap = 4), "示例"))
  expect_match(card, "1 个样本")
  expect_match(card, "35% 和 40%")
  expect_match(card, "低了 5 个百分点")
  expect_null(e$topology_removal_reading(tb[4,], list(bootstrap = 1), "示例"))
})

test_that("readings keep the completed settings, disappear on switching and leave raw values intact", {
  e <- reading_env
  reg <- e$registry_new()
  g <- igraph::set_vertex_attr(igraph::make_star(6, mode = "undirected"), "name", value = LETTERS[1:6])
  e$registry_add(reg, "star", "graph", tidygraph::as_tbl_graph(g))
  e$registry_add(reg, "ring", "graph", tidygraph::as_tbl_graph(igraph::make_ring(5)))
  shiny::testServer(e$mod_topology_results_server, args = list(registry = reg), {
    session$setInputs(graph_id = "obj_0001", topology_bootstrap = 0)
    session$setInputs(calculate = 1)
    initial <- output$topology_insight$html
    expect_match(initial, "A 的度最高（5）")
    session$setInputs(topology_bootstrap = 10)
    expect_identical(output$topology_insight$html, initial)
    expect_equal(tables$topology$Target_network[tables$topology$Topology == "Edge"], 5)
    session$setInputs(graph_id = "obj_0002")
    expect_equal(nrow(tables$topology), 0L)
    expect_null(output$topology_insight)
  })
})
