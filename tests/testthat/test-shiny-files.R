# Exercise the rendered workbench instead of asserting exact English button
# captions, bslib widths or how functions are split across R files.
workbench <- new.env(parent = globalenv())
withr::with_dir(test_path("../../inst/app"), {
  for (path in c("global.R", "ui.R", "server.R")) sys.source(path, envir = workbench)
})
pages <- workbench$workbench_pages
shell <- as.character(workbench$ui)
module_html <- function(id) {
  withr::with_dir(test_path("../../inst/app"), {
    as.character(get(paste0("mod_", id, "_ui"), envir = workbench)(id))
  })
}

test_that("five groups expose distinct routes and each page has a working UI", {
  expect_length(unique(pages$group), 5L)
  expect_length(unique(pages$key), 14L)
  expect_length(unique(pages$id), nrow(pages))
  expect_true(all(c("Introduction", "Data Hub", "Gallery", "Graph Builder", "RMT Builder",
    "Graph Explorer", "Visual Lab", "Topology", "Zi-Pi", "Perturbation", "Network Compare",
    "Environment Links", "Export", "Manual") %in% pages$key))
  for (id in pages$id) {
    expect_match(shell, paste0('href="#', id, '"'), fixed = TRUE)
    if (id != "manual") {
      expect_true(is.function(get(paste0("mod_", id, "_server"), envir = workbench)))
      expect_match(module_html(id), paste0('id="', id, '-'), fixed = TRUE)
    }
  }
  expect_match(shell, "color_mode")
  expect_match(shell, "landing-canvas")
  expect_false(grepl("graph_builder-source_id|<iframe|<table|<pre>", shell))
  expect_true(file.exists(test_path("../../inst/app/www/icons.svg")))
  expect_match(module_html("manual"), "manual/index.html|ggNetView-manual/")
})

test_that("runtime and layout catalog use the installed release", {
  expect_identical(workbench$backend_version, "0.3.0")
  for (fn in c("ggNetView", "build_graph_from_multi_mat", "get_network_topology", "gglink_heatmaps"))
    expect_identical(workbench$resolve_ggnetview_function(fn), getExportedValue("ggNetView", fn))
  layouts <- unlist(workbench$visual_lab_layout_choices(), use.names = FALSE)
  expect_setequal(layouts, sub("^create_layout_", "", ls(asNamespace("ggNetView"), pattern = "^create_layout_")))
  expect_equal(length(layouts), 64)
  expect_setequal(layouts, workbench$visual_layout_smoke_cases()$layout)
  g <- workbench$workbench_demo$graph
  expect_s3_class(g, "igraph")
  expect_equal(igraph::vcount(g), 262)
  expect_equal(igraph::ecount(g), 701)
  expect_setequal(names(workbench$workbench_demo$positions), unname(workbench$preview_layouts))
  for (xy in workbench$workbench_demo$positions) {
    expect_equal(dim(xy), c(igraph::vcount(g), 2L))
    expect_true(all(is.finite(xy)))
  }
})

test_that("the drawing default matches the workbench and the previous palette is selectable", {
  g <- workbench$workbench_demo$graph
  groups <- workbench$preview_groups(g)
  branded <- workbench$visual_lab_params(list(palette = "logo"), g)$node_fill_values
  default <- workbench$visual_lab_params(list(), g)$node_fill_values
  expect_identical(default, workbench$preview_palette(groups))
  expect_identical(branded, default)
  original <- workbench$visual_lab_params(list(palette = "workbench"), g)$node_fill_values
  expect_identical(original, workbench$preview_palette(groups, logo = FALSE))
  expect_identical(unname(original[1]), "#7055E5")
  expect_false(identical(original, default))
  expect_identical(branded, workbench$preview_palette(groups, logo = TRUE))
  expect_identical(unname(branded[["Others"]]), "#919BAD")
  demo <- workbench$preview_payload(g, workbench$workbench_demo$positions$circlepack, "circlepack")
  expect_identical(as.character(demo$colors), unname(branded[groups]))
})

test_that("upload preview switches files without importing or losing the main matrix", {
  paths <- c(withr::local_tempfile(), withr::local_tempfile())
  writeLines(c("ASV,KO1,WT1", "001,2,4", "002,1,5"), paths[1])
  writeLines(c("sample,group", "KO1,001", "WT1,002"), paths[2])
  files <- data.frame(name = c("asv.csv", "groups.csv"), datapath = paths, size = file.size(paths))
  store <- workbench$registry_new()
  shiny::testServer(workbench$mod_data_hub_server, args = list(registry = store), {
    session$setInputs(file = files, upload_type = "auto", object_name = "")
    expect_identical(selected()$type, "matrix")
    expect_identical(workbench$hub_preview_table(selected())$ID, c("001", "002"))
    session$setInputs(preview_file = "2")
    expect_identical(selected()$type, "sample_metadata")
    expect_identical(selected()$data$Group, c("001", "002"))
    expect_equal(workbench$registry_count(registry), 0L)
    session$setInputs(register = 1L)
    expect_equal(workbench$registry_count(registry), 2L)
    expect_true(all(vapply(receipt(), function(x) x$ok, logical(1))))
    expect_identical(selected()$id, registry$builder_source)
    expect_identical(selected()$type, "matrix")
  })
})

test_that("large upload samples never replace full validation", {
  path <- withr::local_tempfile()
  writeLines(c("ASV,X,Y", sprintf("%03d,1,2", 1:10), "011,NA,1"), path)
  files <- data.frame(name = "matrix.csv", datapath = path, size = 9 * 1024^2)
  store <- workbench$registry_new()
  shiny::testServer(workbench$mod_data_hub_server, args = list(registry = store), {
    session$setInputs(file = files, upload_type = "auto", object_name = "")
    expect_true(selected()$sampled)
    expect_identical(workbench$hub_preview_table(selected())$ID, sprintf("%03d", 1:10))
    session$setInputs(register = 1L)
    expect_false(receipt()[[1]]$ok)
    expect_match(receipt()[[1]]$message, "有限数值")
    expect_equal(workbench$registry_count(registry), 0L)
  })
})

test_that("the topology guide distinguishes skipped estimates from undefined values", {
  raw <- data.frame(Topology = c("Node", "Closeness", "Cohension_Positive", "Stability"),
                    Target_network = c(85, NaN, NA, NA), Random_nerwork = c(85, NA, NA, NA))
  view <- workbench$topology_reading_table(raw, 0, FALSE)
  expect_identical(view$目标网络, c("85", "未定义", "未计算", "未计算"))
  expect_false("随机网络均值" %in% names(view))
  estimate <- workbench$topology_reading_table(raw, 10, TRUE)
  expect_identical(estimate$随机网络均值, c("85", "未定义", "未计算", "未计算"))
  expect_true(all(nzchar(estimate$指标含义)))
  expect_true(is.numeric(raw$Target_network))
})

test_that("workflow controls and results are attached to the appropriate page", {
  ids <- list(data_hub = c("file", "register", "objects", "preview"),
    graph_builder = c("source_id", "builder", "edge_scope", "build"),
    graph_explorer = c("graph_id", "render_magnified"),
    visual_lab = c("graph_id","layout","draw","node_fill","edge_width","module_outline","inner_shrink",
                   "plot_width","plot_height","download_png","download_pdf","download_code","download_graph"),
    topology_results = c("calculate","calculate_sample_topology","calculate_centrality","calculate_ivi"),
    zipi_results = c("calculate_zipi","zipi"), perturbation = c("run_attack","run_press","run_influence"),
    network_compare = c("run_compare", "run_multi_group"), environment_links = c("run_mantel", "run_environment"),
    export_center = c("object_id","download_workflow_manifest", "run_replay_recipes"))
  for (id in names(ids)) {
    html <- module_html(id)
    for (control in ids[[id]]) expect_match(html, paste0('id="', id, '-', control, '"'), fixed = TRUE)
  }
  expect_false(grepl("run_rmt", module_html("graph_builder"), fixed = TRUE))
  expect_false(grepl("calculate_zipi", module_html("topology_results"), fixed = TRUE))
})
