topics_app <- new.env(parent = globalenv())
withr::with_dir(test_path("../../inst/app"), sys.source("global.R", envir = topics_app))

test_that("topics pair only matching graph versions and include every original step exactly once", {
  with(topics_app, {
    r <- function(kind, input, output = NULL) list(kind = kind, title = kind, params = list(),
      input_keys = input, output_keys = if (length(output)) c(graph_obj = output))
    runs <- list(r("build", "m", "g"), r("module_graph", "g", "sub"),
      r("plot", "g_v2"), r("plot", "sub"), r("plot", "g"), r("plot", "g"))
    chapters <- report_chapters(runs)
    expect_equal(chapters[[1L]]$steps, c(1L, 5L))
    expect_equal(chapters[[length(chapters)]]$steps, c(2L, 4L))
    expect_equal(sort(unlist(lapply(chapters, `[[`, "steps"))), seq_along(runs))
    expect_equal(report_step_ids(c(8, 4, 3, 1)), "01、03–04、08")
    expect_length(report_chapters(list()), 0L)
    expect_equal(nrow(report_guide(chapters)), 2L)
  })
})

test_that("cross-matrix summaries distinguish adjusted P, missing pairs and unmatched settings", {
  with(topics_app, {
    tab <- data.frame(特征分块 = c("A", "B", "C"), 环境分块 = "X", 系数 = c(0.8, -0.9, 0.95),
      "原始 P" = c(.02, .03, .99), "BH 校正 P" = c(.05, .06, .99), check.names = FALSE)
    a <- list(kind = "mantel", tables = list(检验 = tab), params = list(mantel_scope = "blocks", seed = 3L),
              input_keys = c("a", "b"))
    b <- a
    b$params$mantel_scope <- "partial"
    b$input_keys <- c("a", "b", "c")
    expect_true(report_mantel_pair(a, b))
    expect_length(report_chapters(list(a, b)), 1L)
    b$params$seed <- 2L
    expect_false(report_mantel_pair(a, b))
    b$params$seed <- 3L
    b$input_keys[1] <- "a_v2"
    expect_false(report_mantel_pair(a, b))
    b$input_keys[1] <- "a"
    b$tables[[1L]]$系数[3] <- NA_real_
    expect_false(report_mantel_pair(a, b))
    module <- list(kind = "module", tables = list(检验 = tab))
    names(module$tables[[1]])[1:2] <- c("模块", "环境变量")
    expect_match(report_environment(module)$title, "涉及 3 个模块中的 1 个")
    expect_equal(report_evidence(module, 10L)[[1L]]$模块, "A")
    info <- report_environment(b)
    expect_equal(info$n, 2L)
    expect_equal(info$count, 1L)
    expect_match(info$summary, "B 与 X")
    expect_match(info$title, "BH 校正")
    expect_equal(report_evidence(b, 10L)[[1L]]$特征分块, c("B", "A", "C"))
    b$tables[[1L]] <- tab[3:5]
    expect_false(grepl("与 X|最大的配对", report_environment(b)$summary))
    b$tables[[1L]]$系数 <- "—"
    expect_null(report_environment(b))
    expect_identical(report_evidence(b, 10L), b$tables)
  })
})

test_that("ranked previews respect edge semantics and the active curve from an overlay", {
  with(topics_app, {
    g <- list(kind = "graph_info", input_items = list(list(params = list(builder = "stringdb"))),
      tables = list(节点属性 = data.frame(name = c("A", "B"), Degree = 1),
                    边信息 = data.frame(from = "A", to = "B", correlation = 990)))
    expect_true("STRING 分数" %in% names(report_evidence(g, 5L)[[2L]]))
    g$input_items <- NULL
    expect_false("相关系数" %in% names(report_evidence(g, 5L)[[2L]]))
    r <- list(kind = "attack", params = list(strategy = "targeted"), extras = list(curve_id = "id1"),
      tables = list(当前曲线指标 = data.frame(strategy = rep(c("targeted id1", "targeted id2"), each = 3L),
          metric = "LCC_fraction", fraction = c(0, 0.1, 0.2), value = c(1, 0.5, 0.1, 1, 0.8, 0.4))))
    expect_equal(report_evidence(r, 5L)[[1L]]$指标值, c(1, 0.5, 0.1))
  })
})

test_that("Word defaults to themes but supports complete chronological reports without extra analyses", {
  for (pkg in c("officer", "flextable", "zip")) skip_if_not_installed(pkg)
  with(topics_app, shiny::isolate({
    reg <- registry_new()
    input <- registry_add(reg, "m", "matrix", matrix(1:4, 2L))
    for (kind in c("standard", "grouped")) {
      out <- registry_add(reg, kind, "result", list())
      analysis_record(reg, kind, paste0("标题", kind), input$id, c(stats = out$id),
        list(seed = 32), paste("计算", kind), list(analysis_insight("结果", paste("成功", kind))))
    }
    s <- analysis_snapshot(reg)
    dir <- tempfile()
    dir.create(dir)
    path <- file.path(dir, "report.docx")
    read <- function(path) paste(officer::docx_summary(officer::read_docx(path))$text, collapse = " ")
    write_analysis_word(s, path)
    text <- read(path)
    expect_match(text, "阅读索引")
    expect_match(text, "专题 01.*步骤 02")
    expect_false(grepl("跨模块对照|网络稳健性", text))
    archive <- tempfile(fileext = ".zip")
    write_analysis_bundle(s, archive, TRUE, layout = "chronological")
    utils::unzip(archive, "analysis_report.docx", exdir = dir)
    text <- read(file.path(dir, "analysis_report.docx"))
    expect_false(grepl("阅读索引|专题 01", text))
    expect_match(text, "成功 standard.*成功 grouped")
    expect_false(any(grepl("app_report_", utils::unzip(archive, list = TRUE)$Name)))
    unlink(dir, recursive = TRUE)
    unlink(archive)
  }))
})
