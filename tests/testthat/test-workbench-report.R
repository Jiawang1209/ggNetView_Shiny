report_app <- new.env(parent = globalenv())
withr::with_dir(test_path("../../inst/app"), sys.source("global.R", envir = report_app))

test_that("history captures only executed steps and protects past inputs from replacement", {
  with(report_app, shiny::isolate({
    reg <- registry_new()
    g <- registry_add(reg, "original", "graph", igraph::make_ring(4))
    ignored <- registry_add(reg, "unused", "matrix", matrix(123))
    expect_length(reg$runs, 0)
    for (i in 1:2) {
      out <- registry_add(reg, "info", "result", data.frame(x = i))
      analysis_record(reg, "graph_info", "网络信息", g$id, c(graph_info = out$id),
        list(), "提取节点与边。", list(analysis_insight("结果", paste("分析", i))))
      if (i == 1) {
        reg$items[[g$id]] <- NULL
        replacement <- registry_add_with_id(reg, g$id, "new", "graph", igraph::make_ring(6),
                                           created_at = g$created_at + 1)
      }
    }
    snap <- analysis_snapshot(reg, g$id)
    result <- analysis_results(snap)
    expect_length(result$runs, 2)
    expect_identical(result$runs[[1]]$insights[[1]]$lead, "分析 1")
    expect_identical(result$runs[[2]]$insights[[1]]$lead, "分析 2")
    expect_false(ignored$id %in% names(result$objects))
    expect_false(identical(snap$runs[[1]]$input_keys, snap$runs[[2]]$input_keys))
    expect_equal(igraph::vcount(result$graph_obj), 6)
    expect_equal(igraph::vcount(result$inputs[[snap$runs[[1]]$input_keys]]), 4)
    expect_identical(analysis_literal(0.7), "0.7")
    expect_identical(eval(parse(text = analysis_literal(pi))), pi)
  }))
})

test_that("Word, graph_obj and self-contained replay have native data and no unrelated input", {
  for (pkg in c("officer", "flextable", "ragg", "zip")) skip_if_not_installed(pkg)
  with(report_app, shiny::isolate({
    reg <- registry_new()
    graph <- registry_add(reg, 'A & B <test> "a"\n# example', "graph", workbench_demo$graph)
    registry_add(reg, "not used", "matrix", matrix(1))
    info <- safe_graph_info(graph$data)
    expect_true(info$ok)
    saved <- registry_add(reg, "info", "result", info$value)
    tab <- data.frame(label = paste0("id_", seq_len(8)), value = seq_len(8) / 11)
    plot <- rmt_score_plot(list(scores = data.frame(threshold = 1:5, auto_score = 2:6), chosen_threshold = 3))
    analysis_record(reg, "graph_info", "网络信息", graph$id, c(graph_info = saved$id), list(),
      "读取网络属性。", insights = list(analysis_insight("结果解读", "检测到 262 个节点。", c("标记" = "<A & B>"))),
      tables = list(样本 = tab), plots = list(示意 = plot))
    snapshot <- analysis_snapshot(reg, graph$id)
    folder <- tempfile()
    archive <- tempfile(fileext = ".zip")
    write_analysis_bundle(snapshot, archive, TRUE, "演示 & 复现", 5L)
    utils::unzip(archive, exdir = folder)
    paths <- list.files(folder)
    expect_true(all(c("analysis.R", "inputs.rds", "graph_obj.rds", "analysis_results.rds",
                      "analysis_report.docx", "sessionInfo.txt", "R") %in% paths))
    expect_identical(names(readRDS(file.path(folder, "inputs.rds"))), graph$id)
    expect_equal(igraph::as_data_frame(readRDS(file.path(folder, "graph_obj.rds"))),
                 igraph::as_data_frame(graph$data))
    expect_length(readRDS(file.path(folder, "analysis_results.rds"))$runs, 1L)
    doc <- file.path(folder, "analysis_report.docx")
    summary <- officer::docx_summary(officer::read_docx(doc))
    expect_true(any(grepl("演示 & 复现", summary$text, fixed = TRUE)))
    expect_true(any(grepl("<A & B>", summary$text, fixed = TRUE)))
    expect_true(any(grepl("前 5 行，共 8 行", summary$text, fixed = TRUE)))
    expect_true(any(summary$content_type == "table cell"))
    expect_false("id_6" %in% summary$text)
    expect_length(grep("^word/media/.*png$", utils::unzip(doc, list = TRUE)$Name), 1)
    # Remove all precomputed outputs before sourcing the exported script.
    unlink(file.path(folder, c("graph_obj.rds", "analysis_results.rds", "analysis_report.docx")))
    target <- new.env(parent = globalenv())
    invisible(capture.output(source(file.path(folder, "analysis.R"), local = target, chdir = TRUE)))
    expect_equal(target$results$run_0001$graph_info, info$value)
    expect_equal(igraph::ecount(target$graph_obj), 701)
    unlink(c(folder, archive), recursive = TRUE)
  }))
})

test_that("both report formats include the active spacing mode and force parameters", {
  with(report_app, {
    run <- list(kind = "plot", params = list(layout = "forceatlas2", iterations = 800L, gravity = 0.125,
      strong_gravity = TRUE, module_strength = 0.25, prevent_overlap = TRUE, overlap_padding = 0.25))
    for (describe_settings in list(report_settings, report_parameters)) {
      expect_match(describe_settings(run), "迭代次数 = 800")
      expect_match(describe_settings(run), "模块吸引强度 = 0.25")
      expect_match(describe_settings(run), "节点避让 = 自动")
      fixed <- run
      fixed$params$overlap_span_mm <- 155
      expect_match(describe_settings(fixed), "固定长轴（mm） = 155")
      expect_false(grepl("节点避让 = 自动", describe_settings(fixed)))
    }
  })
})
