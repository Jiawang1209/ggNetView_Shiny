replay_app <- new.env(parent = globalenv())
withr::with_dir(test_path("../../inst/app"), sys.source("global.R", envir = replay_app))
test_that("renamed matrix pairs replay against restored data with metadata and exact thresholds", {
  shiny::isolate(with(replay_app, {
    target <- registry_new()
    source <- registry_new()
    tables <- load_gallery_example_tables()
    a <- registry_add(source, "mat_a", "matrix", tables$matrix)
    b <- registry_add(source, "mat_b", "matrix", tables$matrix_b)
    annotation <- data.frame(ID = c(rownames(a$data), rownames(b$data)), tag = "test")
    labels <- registry_add(source, "labels", "annotation", annotation)
    settings <- list(edge_scope = "all", transfrom.method = c("none", "log2"), p.threshold = 0.987654321,
                     r.threshold = 0.2, proc = "BH", method = "cor")
    graph <- safe_graph_builder("double_matrix", list(matrix_a = a$data, matrix_b = b$data,
                                                      annotation = annotation), settings)
    expect_true(graph$ok, info = graph$trace)
    replay <- graph_builder_registry_params("double_matrix", settings, c(a$id, b$id), annotation_id = labels$id)
    registry_add(source, "paired", "graph", graph$value, params = replay)
    path <- tempfile()
    write_workflow_manifest(source, path)
    manifest <- read_workflow_manifest(path)
    existing <- registry_add(target, "unrelated", "matrix", matrix(1))
    restored <- workflow_restore_manifest_inputs(target, manifest)
    expect_true(restored$ok)
    expect_equal(restored$value$conflicts, 1L)
    result <- workflow_replay_graph_builders(target, manifest, restored$value$id_map)[[1L]]
    expect_true(result$ok, info = result$trace)
    expect_identical(registry_get(target, existing$id)$name, "unrelated")
    expect_equal(result$value$params$p.threshold, settings$p.threshold, tolerance = 1e-10)
    expect_equal(igraph::as_data_frame(result$value$data), igraph::as_data_frame(graph$value))
    expect_identical(igraph::V(result$value$data)$tag, igraph::V(graph$value)$tag)
  }))
})

test_that("signed adjacency, row IDs, and graph-specific export schemas are preserved", {
  with(replay_app, {
    paths <- tempfile(pattern = c("matrix", "graph"))
    m <- data.frame(s = 3:4, row.names = c("ASV_1", "ASV_2"))
    write_registry_table(m, paths[1])
    expect_equal(utils::read.csv(paths[1])$id, rownames(m))
    g <- igraph::graph_from_data_frame(data.frame(a = "n1", b = "n2", weight = 0.4, correlation = -0.4),
                                       directed = FALSE)
    write_graph_adjacency_csv(g, paths[2])
    expect_equal(utils::read.csv(paths[2], row.names = 1)["n1", "n2"], -0.4)
    for (type in c("node_table", "enrich_go", "stringdb", "env_matrix", "sample_metadata")) {
      expect_true(type %in% workflow_snapshot_types())
      expect_true("csv" %in% export_formats_for_type(type))
    }
  })
})
