# This report pass must only read saved values. No app, backend or Shiny session.
source(testthat::test_path("../../R/app_report_networks.R"), local = TRUE)

network_report_case <- function(directed = FALSE) {
  # Delimiter-based keys could conflate the first and fourth edges.
  nodes <- data.frame(name = c("A|", "B", "A", "|B", "C"), Modularity = c("M", "M", "M", "N", "N"))
  edges <- data.frame(from = nodes$name[c(1, 1, 2, 3, 2, 4)], to = nodes$name[c(2, 3, 3, 4, 4, 5)],
                      correlation = c(.92, -.84, .72, -.75, .78, .70))
  edges$weight <- abs(edges$correlation)
  g <- igraph::graph_from_data_frame(edges, directed = directed, vertices = nodes)
  sub <- edges[2:1, ]
  if (!directed) sub[c("from", "to")] <- sub[c("to", "from")]
  h <- igraph::graph_from_data_frame(sub, directed = directed, vertices = nodes[3:1, ])
  item <- function(name, data) list(name = name, data = data, type = "graph")
  params <- list(method = "Hmisc", cor.method = "pearson", proc = "BH", p.threshold = .05,
                 transfrom.method = "none", r.threshold = .7)
  a <- list(kind = "build", params = params, extras = list(builder = "matrix"),
            input_keys = "x", output_keys = c(graph_obj = "g"))
  scan <- list(kind = "rmt", input_keys = "x", output_keys = c(scan_result = "scan"))
  b <- list(kind = "rmt_build", params = utils::modifyList(params, list(method = "cor", r.threshold = .8)),
            extras = list(builder = "matrix_rmt"), input_keys = c("x", "scan"), output_keys = c(graph_obj = "h"))
  list(graph_key = "g", runs = list(first = a, scan = scan, second = b),
       items = list(x = list(type = "matrix"), scan = list(type = "result", data = list(chosen_threshold = .8)),
                    g = item("主图", g), h = item("RMT", h), unused = item("示例", h)))
}

test_that("network findings count internal edges, match signed endpoints and verify an RMT threshold", {
  s <- network_report_case()
  out <- report_network_findings(s)
  expect_length(out, 2L)
  expect_named(out[[1L]], c("key", "name", "highlights", "tables", "steps"))
  expect_identical(out[[1L]]$key, "g")
  expect_identical(out[[1L]]$steps, 1L)
  expect_match(out[[1L]]$highlights[[1L]], "模块 M.*3/5.*3/6.*100.0%")
  expect_match(out[[1L]]$highlights[["跨模块连接"]], "4 条.*2 条.*100.0%")
  expect_equal(out[[1L]]$tables[[1L]]$跨模块边, c(2, 2))
  expect_identical(out[[2L]]$key, "h")
  expect_identical(out[[2L]]$steps, 1:3)
  expect_match(out[[2L]]$highlights[[1L]], "Pearson.*RMT 推荐.*3/5.*2/6")
  expect_match(out[[2L]]$highlights[["方向保留"]], "正相关保留 1/4.*负相关保留 1/2")
  expect_match(out[[2L]]$highlights[["逐边核对"]], "Hmisc 和 cor.*完全一致")
  expect_equal(out[[2L]]$tables[[1L]]$负相关, c(2, 1))
  s$graph_key <- "h"
  reverse <- report_network_findings(s)
  expect_identical(reverse[[2L]]$key, "g")
  expect_identical(reverse[[2L]]$highlights, out[[2L]]$highlights)
  s$items$scan$data$chosen_threshold <- .799
  edited <- report_network_findings(s)[[2L]]
  expect_identical(edited$steps, c(1L, 3L))
  expect_false(grepl("推荐", edited$highlights[[1L]]))
})

test_that("unrelated graph versions, filters and induced graphs cannot pass as threshold contrasts", {
  for (change in list(list(method = "SpiecEasi"), list(cor.method = "spearman"), list(proc = "none"),
                      list(p.threshold = .1), list(r.threshold = .7), list(transfrom.method = "scale"),
                      list(proc = NULL), list(r.threshold = NA_real_))) {
    s <- network_report_case()
    s$runs$second$params <- utils::modifyList(s$runs$second$params, change)
    expect_length(report_network_findings(s), 1L)
  }
  s <- network_report_case()
  s$items$x_v2 <- s$items$x
  s$runs$second$input_keys[1L] <- "x_v2"
  expect_length(report_network_findings(s), 1L)
  s <- network_report_case()
  s$runs$second$kind <- "module_graph"
  expect_length(report_network_findings(s), 1L)
  s <- network_report_case()
  s$runs$second$extras$builder <- "double_matrix"
  expect_length(report_network_findings(s), 1L)
  s <- network_report_case()
  s$graph_key <- "unused"
  s$runs <- c(s$runs, rep(s$runs, 100L))
  results <- report_network_findings(s)
  expect_length(results, 2L)
  expect_identical(results[[1L]]$key, "g")
  expect_identical(results[[2L]]$steps, 1:3)
  s$runs <- list(list(kind = "graph_info", input_keys = "h"))
  expect_identical(report_network_findings(s)[[1L]]$key, "h")
  expect_identical(report_network_findings(list()), list())
})

test_that("direction, weight-only graphs and unmatched edges are not treated as equal signed associations", {
  s <- network_report_case(TRUE)
  directed <- report_network_findings(s)
  expect_match(directed[[1L]]$highlights[[1L]], "50.0%")
  expect_equal(directed[[1L]]$tables[[1L]]$内部密度, c("50.0%", "50.0%"))
  s$items$h$data <- igraph::reverse_edges(s$items$h$data, igraph::E(s$items$h$data)[1])
  reversed <- report_network_findings(s)[[2L]]$highlights
  expect_match(reversed[["阈值比较"]], "1/6")
  expect_match(reversed[["逐边核对"]], "不能将差异")
  s$items$h$data <- igraph::as_undirected(s$items$h$data)
  expect_length(report_network_findings(s), 1L)
  s <- network_report_case()
  s$items$h$data <- igraph::set_edge_attr(s$items$h$data, "correlation", value = c(.84, .92))
  flipped <- report_network_findings(s)[[2L]]$highlights
  expect_match(flipped[["方向保留"]], "负相关保留 0/2.*1 条共有边的相关方向反转")
  expect_match(flipped[["逐边核对"]], "不能将差异")
  for (key in c("g", "h")) s$items[[key]]$data <- igraph::delete_edge_attr(s$items[[key]]$data, "correlation")
  weighted <- report_network_findings(s)
  expect_false("相关方向" %in% names(weighted[[1L]]$highlights))
  expect_false("方向保留" %in% names(weighted[[2L]]$highlights))
  expect_false("正相关" %in% names(weighted[[2L]]$tables[[1L]]))
  expect_match(weighted[[2L]]$highlights[["逐边核对"]], "不能将差异")
})

test_that("ambiguous vertex IDs, unknown labels, loops, isolates and large networks degrade safely", {
  s <- network_report_case()
  s$items$g$data <- igraph::delete_vertex_attr(s$items$g$data, "name")
  expect_length(report_network_findings(s), 1L)
  s$items$g$data <- igraph::set_vertex_attr(s$items$g$data, "Modularity", value = c("A", "B", "Others", NA, ""))
  main <- report_network_findings(s)[[1L]]
  expect_match(main$highlights[["未归类节点"]], "3 个节点.*5 条边")
  expect_match(main$highlights[["最大模块"]], "并列")
  expect_equal(main$tables[[1L]]$内部密度, c("—", "—"))
  s$items$g$data <- igraph::add_edges(s$items$g$data, c(1L, 1L))
  expect_false("内部密度" %in% names(report_network_findings(s)[[1L]]$tables[[1L]]))
  for (size in c(0, 2, 250001)) {
    s$items$g$data <- igraph::make_empty_graph(size)
    out <- report_network_findings(s)
    expect_length(out, 1L)
    expect_false(any(grepl("NA|NaN|Inf", out[[1L]]$highlights)))
  }
  expect_match(out[[1L]]$highlights[["统计范围"]], "未展开")
})
