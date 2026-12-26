if (!exists("%||%", mode = "function")) {
  `%||%` <- function(x, y) {
    if (is.null(x)) y else x
  }
}

write_registry_table <- function(data, path) {
  if (is.matrix(data) || (is.data.frame(data) && .row_names_info(data, 1L) > 0L && !identical(rownames(data), as.character(seq_len(nrow(data)))))) {
    ids <- rownames(data)
    if (is.null(ids)) {
      ids <- seq_len(nrow(data))
    }
    data <- data.frame(id = ids, data, check.names = FALSE)
  }
  utils::write.csv(data, path, row.names = FALSE)
  invisible(path)
}

write_registry_object <- function(data, path) {
  saveRDS(data, path)
  invisible(path)
}

export_json_params <- function(params) {
  lapply(params, function(x) if (is.atomic(x) && length(names(x))) as.list(x) else x)
}

write_registry_params <- function(params, path) {
  jsonlite::write_json(export_json_params(params), path, pretty = TRUE, auto_unbox = TRUE, null = "null", digits = NA)
  invisible(path)
}

workflow_snapshot_types <- function() {
  c(
    "graph",
    "plot",
    "matrix",
    "adjacency",
    "edge_table",
    "node_table",
    "stringdb",
    "enrich_go",
    "module_table",
    "annotation",
    "wgcna_tom",
    "sample_metadata",
    "env_matrix",
    "result"
  )
}

workflow_item_has_replay_metadata <- function(item) {
  params <- item$params %||% list()
  recipe <- params$recipe %||% ""
  recipe <- if (length(recipe)) as.character(recipe[[1]]) else ""
  if (nzchar(recipe) && !identical(recipe, "manual_starter")) {
    return(TRUE)
  }

  builder <- params$builder %||% ""
  builder <- if (length(builder)) as.character(builder[[1]]) else ""
  identical(item$type %||% "", "graph") && builder %in% workflow_replay_builder_modes()
}

workflow_snapshot_max_bytes <- function() {
  2 * 1024^2
}

workflow_data_snapshot_supported <- function(item) {
  data <- item$data
  if (is.matrix(data) || is.data.frame(data)) {
    return(TRUE)
  }
  if (identical(item$type %||% "", "graph") && inherits(data, "igraph")) {
    return(TRUE)
  }
  if (identical(item$type %||% "", "plot") && inherits(data, "ggplot")) {
    return(TRUE)
  }
  FALSE
}

workflow_item_data_snapshot <- function(item) {
  if (!item$type %in% workflow_snapshot_types()) {
    return(NULL)
  }
  if (workflow_item_has_replay_metadata(item)) {
    return(NULL)
  }

  data <- item$data
  if (!workflow_data_snapshot_supported(item)) {
    return(NULL)
  }

  if (isTRUE(utils::object.size(data) > workflow_snapshot_max_bytes()) && !inherits(data, "ggplot")) return(NULL)
  serialized <- serialize(data, NULL, version = 3)
  if (length(serialized) > workflow_snapshot_max_bytes()) {
    return(NULL)
  }

  list(
    format = "rds-base64",
    type = item$type,
    class = class(data),
    bytes = length(serialized),
    value = jsonlite::base64_enc(serialized)
  )
}

workflow_decode_data_snapshot <- function(snapshot) {
  if (is.null(snapshot) || is.null(snapshot$value)) {
    return(NULL)
  }
  if (!identical(snapshot$format %||% "", "rds-base64")) {
    stop("Unsupported workflow data snapshot format.", call. = FALSE)
  }
  unserialize(jsonlite::base64_dec(snapshot$value))
}

workflow_manifest <- function(registry) {
  items <- shiny::isolate(registry$items)
  item_records <- if (length(items)) {
    data.frame(
      id = vapply(items, `[[`, character(1), "id"),
      name = vapply(items, `[[`, character(1), "name"),
      type = vapply(items, `[[`, character(1), "type"),
      source = vapply(items, function(item) item$source %||% "", character(1)),
      created_at = vapply(items, function(item) format(item$created_at, "%Y-%m-%dT%H:%M:%OS%z"), character(1)),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      id = character(),
      name = character(),
      type = character(),
      source = character(),
      created_at = character(),
      stringsAsFactors = FALSE
    )
  }
  item_records$summary <- I(lapply(items, function(item) item$summary %||% list()))
  item_records$params <- I(lapply(items, function(item) export_json_params(item$params %||% list())))
  item_records$warnings <- I(lapply(items, function(item) item$warnings %||% character()))
  item_records$data_snapshot <- I(lapply(items, workflow_item_data_snapshot))

  list(
    app = "ggNetView Shiny",
    backend = as.character(getNamespaceVersion("ggNetView")),
    generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%OS%z"),
    item_count = nrow(item_records),
    items = item_records
  )
}

write_workflow_manifest <- function(registry, path) {
  jsonlite::write_json(
    workflow_manifest(registry),
    path, digits = NA,
    pretty = TRUE,
    auto_unbox = TRUE,
    null = "null"
  )
  invisible(path)
}

read_workflow_manifest <- function(path) {
  manifest <- jsonlite::read_json(path, simplifyVector = FALSE)
  if (!is.list(manifest) || !identical(manifest$app, "ggNetView Shiny")) {
    stop("Workflow manifest is not a ggNetView Shiny manifest.", call. = FALSE)
  }
  if (is.null(manifest$items) || !is.list(manifest$items)) {
    stop("Workflow manifest is missing item records.", call. = FALSE)
  }
  manifest
}

manifest_param_value <- function(item, key, default = "") {
  params <- item$params
  if (is.null(params) || is.null(params[[key]])) {
    return(default)
  }
  value <- params[[key]]
  if (length(value) == 0) {
    return(default)
  }
  paste(as.character(value), collapse = ",")
}

manifest_param_raw <- function(item, key, default = NULL) {
  params <- item$params
  if (is.null(params) || is.null(params[[key]])) {
    return(default)
  }
  params[[key]]
}

manifest_param_vector <- function(item, key, default = character()) {
  value <- manifest_param_raw(item, key, default = default)
  if (is.null(value)) {
    return(default)
  }
  value <- unlist(value, use.names = FALSE)
  value <- as.character(value)
  value[nzchar(value)]
}

workflow_replay_builder <- function(item) {
  builder <- manifest_param_value(item, "builder")
  if (!nzchar(builder)) {
    return("")
  }
  builder
}

workflow_replay_source_ids <- function(item) {
  source_ids <- manifest_param_vector(item, "source_ids")
  if (length(source_ids)) {
    return(unique(source_ids))
  }

  source <- item$source %||% ""
  source <- unlist(strsplit(as.character(source), ",", fixed = TRUE), use.names = FALSE)
  source <- trimws(source)
  unique(source[nzchar(source)])
}

workflow_replay_builder_modes <- function() {
  if (exists("graph_builder_modes", mode = "function", inherits = TRUE)) {
    return(unname(graph_builder_modes()))
  }
  c("matrix", "matrix_rmt", "edge_table", "adjacency", "double_matrix", "multi_matrix", "wgcna_tom", "consensus")
}

is_workflow_replay_builder_item <- function(item) {
  identical(item$type %||% "", "graph") &&
    workflow_replay_builder(item) %in% workflow_replay_builder_modes()
}

workflow_replay_plan <- function(manifest) {
  items <- manifest$items %||% list()
  if (!length(items)) {
    return(data.frame(
      step = integer(),
      id = character(),
      name = character(),
      type = character(),
      source = character(),
      recipe = character(),
      builder = character(),
      status = character(),
      replay_reason = character(),
      stringsAsFactors = FALSE
    ))
  }

  records <- lapply(seq_along(items), function(i) {
    item <- items[[i]]
    recipe <- manifest_param_value(item, "recipe")
    has_recipe <- nzchar(recipe) && !identical(recipe, "manual_starter")
    builder <- workflow_replay_builder(item)
    has_builder <- is_workflow_replay_builder_item(item)
    status <- if (has_recipe) {
      "recipe-output-needs-rerun"
    } else if (has_builder) {
      "builder-output-needs-rerun"
    } else {
      "input-or-existing-object"
    }
    replay_reason <- if (has_recipe) {
      "gallery recipe can be rerun"
    } else if (has_builder) {
      "graph builder params and source IDs are present"
    } else {
      "manifest does not include a supported replay recipe or graph builder"
    }
    data.frame(
      step = i,
      id = item$id %||% "",
      name = item$name %||% "",
      type = item$type %||% "",
      source = item$source %||% "",
      recipe = recipe,
      builder = builder,
      status = status,
      replay_reason = replay_reason,
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, records)
}

workflow_restore_plan <- function(registry, manifest) {
  items <- manifest$items %||% list()
  if (!length(items)) {
    return(data.frame(
      step = integer(),
      id = character(),
      name = character(),
      type = character(),
      restore_status = character(),
      conflict = logical(),
      snapshot_bytes = numeric(),
      restore_reason = character(),
      stringsAsFactors = FALSE
    ))
  }

  records <- lapply(seq_along(items), function(i) {
    item <- items[[i]]
    snapshot <- item$data_snapshot
    has_snapshot <- !is.null(snapshot) && !is.null(snapshot$value)
    existing <- !is.null(workflow_replay_registry_get(registry, item$id %||% ""))
    snapshot_type <- if (!is.null(snapshot)) snapshot$type %||% "" else ""
    supported <- has_snapshot && item$type %in% workflow_snapshot_types() && identical(snapshot_type, item$type %||% "")
    status <- if (!has_snapshot) {
      "no-snapshot"
    } else if (!supported) {
      "unsupported-snapshot"
    } else if (existing) {
      "snapshot-conflict"
    } else {
      "snapshot-restorable"
    }
    reason <- switch(status,
      `no-snapshot` = "No embedded data snapshot; replay or current registry sources are required.",
      `unsupported-snapshot` = "Snapshot format or object type is not supported for restore.",
      `snapshot-conflict` = "A registry object with this manifest ID already exists.",
      `snapshot-restorable` = "Embedded data snapshot can be restored.",
      ""
    )
    data.frame(
      step = i,
      id = item$id %||% "",
      name = item$name %||% "",
      type = item$type %||% "",
      restore_status = status,
      conflict = existing && supported,
      snapshot_bytes = as.numeric(snapshot$bytes %||% NA_real_),
      restore_reason = reason,
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, records)
}

workflow_filter_replay_plan <- function(plan, selected_steps = NULL) {
  if (is.null(plan) || !nrow(plan)) {
    return(plan)
  }
  if (is.null(selected_steps) || !length(selected_steps)) {
    return(plan[0, , drop = FALSE])
  }
  selected_steps <- suppressWarnings(as.integer(selected_steps))
  selected_steps <- selected_steps[!is.na(selected_steps)]
  plan[plan$step %in% selected_steps, , drop = FALSE]
}

workflow_filter_manifest_items <- function(manifest, selected_plan) {
  items <- manifest$items %||% list()
  if (is.null(selected_plan) || !nrow(selected_plan) || !length(items)) {
    filtered <- manifest
    filtered$items <- list()
    return(filtered)
  }
  selected_ids <- as.character(selected_plan$id)
  filtered <- manifest
  filtered$items <- Filter(function(item) (item$id %||% "") %in% selected_ids, items)
  filtered
}

workflow_replay_builder_items <- function(manifest) {
  items <- manifest$items %||% manifest
  if (!length(items)) {
    return(list())
  }
  Filter(is_workflow_replay_builder_item, items)
}

workflow_restore_manifest_inputs <- function(registry, manifest, conflict = c("rename", "skip", "replace")) {
  conflict <- match.arg(conflict)
  items <- manifest$items %||% list()
  if (!length(items)) {
    return(app_success(
      list(restored = 0L, skipped = 0L, conflicts = 0L, restored_ids = character(), skipped_ids = character()),
      message = "No workflow items to restore."
    ))
  }

  # Reserve imported IDs so that a single conflict cannot cascade through
  # every later row. Dependent objects follow the remapping on replay.
  if (identical(conflict, "rename")) {
    ids <- vapply(items, function(item) item$id %||% "", "")
    numbers <- suppressWarnings(as.integer(sub("^obj_", "", ids[grepl("^obj_[0-9]+$", ids)])))
    registry$counter <- max(c(shiny::isolate(registry$counter), numbers), na.rm = TRUE)
  }
  restored <- 0L
  skipped <- 0L
  conflicts <- 0L
  restored_ids <- character()
  id_map <- character()
  skipped_ids <- character()
  for (item in items) {
    snapshot <- item$data_snapshot
    if (is.null(snapshot) || !item$type %in% workflow_snapshot_types()) {
      skipped <- skipped + 1L
      skipped_ids <- c(skipped_ids, item$id %||% "")
      next
    }

    existing <- workflow_replay_registry_get(registry, item$id %||% "")
    restore_id <- item$id %||% ""
    if (!is.null(existing)) {
      conflicts <- conflicts + 1L
      if (identical(conflict, "skip")) {
        skipped <- skipped + 1L
        skipped_ids <- c(skipped_ids, restore_id)
        next
      }
      if (identical(conflict, "rename")) {
        restore_id <- ""
      }
    }

    data <- tryCatch(
      workflow_decode_data_snapshot(snapshot),
      error = function(e) e
    )
    if (inherits(data, "error")) {
      return(app_failure(
        sprintf("Could not restore workflow object '%s'.", item$name %||% item$id),
        trace = conditionMessage(data)
      ))
    }

    if (identical(conflict, "replace") && !is.null(existing)) registry_delete(registry, restore_id)
    params <- item$params %||% list()
    params$restored_from_manifest_id <- item$id %||% ""
    warnings <- c(
      item$warnings %||% character(),
      "Restored from workflow manifest data snapshot."
    )
    restored_item <- registry_add_with_id(
      registry,
      id = restore_id,
      name = item$name %||% item$id %||% "restored_object",
      type = item$type,
      data = data,
      source = item$source %||% "workflow_manifest",
      params = params,
      warnings = warnings
    )
    restored <- restored + 1L
    restored_ids <- c(restored_ids, restored_item$id)
    id_map[item$id] <- restored_item$id
  }

  app_success(
    list(
      restored = restored,
      skipped = skipped,
      conflicts = conflicts,
      restored_ids = restored_ids,
      id_map = id_map,
      skipped_ids = skipped_ids,
      conflict = conflict
    ),
    message = sprintf(
      "Restored %s workflow object(s), skipped %s, conflicts %s.",
      restored,
      skipped,
      conflicts
    )
  )
}

workflow_replay_recipes <- function(plan, known_recipes) {
  if (is.null(plan) || !nrow(plan) || !"recipe" %in% names(plan)) {
    return(character())
  }
  recipes <- unique(as.character(plan$recipe))
  recipes <- recipes[nzchar(recipes)]
  recipes <- setdiff(recipes, "manual_starter")
  recipes[recipes %in% known_recipes]
}

workflow_replay_graph_builder_params <- function(item) {
  params <- item$params %||% list()
  params$builder <- NULL
  params$source_ids <- NULL
  params$module_id <- NULL
  params$node_id <- NULL
  params$annotation_id <- NULL
  params$restored_from_manifest_id <- NULL
  for (key in c("weights", "transfrom.method")) {
    if (is.list(params[[key]])) params[[key]] <- unlist(params[[key]], use.names = FALSE)
  }
  params$recipe <- NULL
  params
}

workflow_replay_graph_builder_inputs <- function(builder, source_items, module_item = NULL) {
  source_data <- lapply(source_items, `[[`, "data")
  source_names <- vapply(source_items, function(item) item$name %||% item$id, character(1))

  inputs <- switch(builder,
    matrix = list(matrix = source_data[[1]]),
    matrix_rmt = list(matrix = source_data[[1]]),
    edge_table = list(edge_table = source_data[[1]]),
    pie = , node_edge = list(edge_table = source_data[[1]],
                             node_table = if (length(source_data) >= 2L) source_data[[2]]),
    enrich_go = list(enrich_go = source_data[[1]]),
    stringdb = list(stringdb = source_data[[1]]),
    igraph = list(graph = source_data[[1]]),
    adjacency = list(adjacency = source_data[[1]]),
    double_matrix = list(matrix_a = source_data[[1]], matrix_b = source_data[[2]]),
    multi_matrix = {
      names(source_data) <- source_names
      list(matrices = source_data)
    },
    wgcna_tom = list(tom = source_data[[1]]),
    consensus = {
      values <- lapply(source_data, builder_consensus_matrix)
      names(values) <- make.unique(source_names)
      list(graphs_or_adjacency = values)
    },
    list()
  )

  if (!is.null(module_item)) {
    inputs$module_table <- module_item$data
  }
  inputs
}

workflow_replay_registry_get <- function(registry, id) {
  shiny::isolate(registry_get(registry, id))
}

workflow_replay_graph_builder <- function(registry, item) {
  builder <- workflow_replay_builder(item)
  source_ids <- workflow_replay_source_ids(item)
  if (!length(source_ids)) {
    return(app_failure(sprintf("Graph builder replay for '%s' has no source IDs.", item$name %||% item$id)))
  }

  source_items <- lapply(source_ids, function(id) workflow_replay_registry_get(registry, id))
  missing <- source_ids[vapply(source_items, is.null, logical(1))]
  if (length(missing)) {
    return(app_failure(sprintf(
      "Graph builder replay for '%s' cannot run because source object is not available: %s",
      item$name %||% item$id,
      paste(missing, collapse = ", ")
    )))
  }

  module_id <- manifest_param_value(item, "module_id")
  module_item <- if (nzchar(module_id)) workflow_replay_registry_get(registry, module_id) else NULL
  if (nzchar(module_id) && is.null(module_item)) {
    return(app_failure(sprintf(
      "Graph builder replay for '%s' cannot run because module object is not available: %s",
      item$name %||% item$id,
      module_id
    )))
  }

  inputs <- workflow_replay_graph_builder_inputs(builder, source_items, module_item)
  annotation_id <- manifest_param_value(item, "annotation_id")
  if (nzchar(annotation_id)) {
    annotation <- workflow_replay_registry_get(registry, annotation_id)
    if (is.null(annotation)) return(app_failure(paste("缺少节点注释", annotation_id)))
    inputs$annotation <- annotation$data
  }
  params <- workflow_replay_graph_builder_params(item)
  result <- safe_graph_builder(builder, inputs = inputs, params = params)
  if (!isTRUE(result$ok)) {
    return(app_failure(
      sprintf("Graph builder replay failed for '%s'.", item$name %||% item$id),
      trace = result$trace %||% result$message
    ))
  }
  if (!inherits(result$value, "igraph")) {
    return(app_failure(sprintf("Graph builder replay for '%s' did not return an igraph object.", item$name %||% item$id)))
  }

  replay_params <- item$params %||% list()
  replay_params$builder <- builder
  replay_params$source_ids <- source_ids
  if (nzchar(module_id)) {
    replay_params$module_id <- module_id
  }
  replayed <- registry_add(
    registry,
    name = paste0(item$name %||% item$id, "_replay"),
    type = "graph",
    data = result$value,
    source = paste(source_ids, collapse = ","),
    params = replay_params,
    warnings = c(item$warnings %||% character(), "Replayed from workflow manifest using current registry sources.")
  )
  app_success(replayed, message = paste("Replayed graph builder output:", replayed$name))
}

workflow_replay_graph_builders <- function(registry, manifest_or_items, id_map = character()) {
  items <- workflow_replay_builder_items(manifest_or_items)
  # Resolve renamed inputs and upstream builder results before each dependent step.
  remap <- function(ids) {
    hit <- ids %in% names(id_map)
    ids[hit] <- unname(id_map[ids[hit]])
    ids
  }
  lapply(items, function(item) {
    item$params$source_ids <- remap(workflow_replay_source_ids(item))
    for (key in c("module_id", "annotation_id", "node_id")) {
      id <- manifest_param_value(item, key)
      if (nzchar(id)) item$params[[key]] <- remap(id)
    }
    result <- tryCatch(workflow_replay_graph_builder(registry, item),
                       error = function(e) app_failure(conditionMessage(e)))
    if (isTRUE(result$ok) && length(item$id)) id_map[item$id] <<- result$value$id
    result
  })
}

export_formats_for_type <- function(type) {
  switch(type,
    graph = c("rds", "nodes_csv", "edges_csv", "adjacency_csv", "params_json"),
    plot = c("rds", "png", "pdf", "params_json"),
    sample_metadata = , node_table = , stringdb = , enrich_go = , env_matrix = ,
    result = c("csv", "rds", "params_json"),
    matrix = c("csv", "rds", "params_json"),
    adjacency = c("csv", "rds", "params_json"),
    edge_table = c("csv", "rds", "params_json"),
    module_table = c("csv", "rds", "params_json"),
    annotation = c("csv", "rds", "params_json"),
    wgcna_tom = c("csv", "rds", "params_json"),
    c("rds", "params_json")
  )
}

write_graph_nodes_csv <- function(graph, path) {
  nodes <- igraph::as_data_frame(graph, what = "vertices")
  utils::write.csv(nodes, path, row.names = FALSE)
  invisible(path)
}

write_graph_edges_csv <- function(graph, path) {
  edges <- igraph::as_data_frame(graph, what = "edges")
  utils::write.csv(edges, path, row.names = FALSE)
  invisible(path)
}

write_graph_adjacency_csv <- function(graph, path) {
  attrs <- igraph::edge_attr_names(graph)
  edge_value <- if ("correlation" %in% attrs) "correlation" else if ("weight" %in% attrs) "weight"
  adjacency <- as.matrix(igraph::as_adjacency_matrix(graph, attr = edge_value, sparse = FALSE))
  utils::write.csv(adjacency, path)
  invisible(path)
}

write_plot_png <- function(plot, path, width = 8, height = 6, dpi = 300) {
  ggplot2::ggsave(filename = path, plot = plot, width = width, height = height, dpi = dpi, device = "png")
  invisible(path)
}

write_plot_pdf <- function(plot, path, width = 8, height = 6) {
  ggplot2::ggsave(filename = path, plot = plot, width = width, height = height, device = "pdf")
  invisible(path)
}
