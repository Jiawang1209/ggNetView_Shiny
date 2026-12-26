registry_new <- function() {
  shiny::reactiveValues(items = list(), counter = 0L, log = list(), active_graph = NULL, runs = list())
}

# One entry per successful action, even when several objects were produced.
# Keep references to the original R values (copy on modification). A workflow
# restore can otherwise make an old step point at a different input with the same ID.
analysis_capture <- function(registry, run) {
  items <- shiny::isolate(registry$items)
  capture <- function(ids) {
    stopifnot(all(ids %in% names(items)))
    items[unname(ids)]
  }
  run$input_items <- capture(run$inputs)
  run$output_items <- capture(run$outputs)
  run$insights <- Filter(Negate(is.null), lapply(run$insights, function(x) {
    if (inherits(x, "shiny.tag")) attr(x, "ggnv_insight") else x
  }))
  run
}

analysis_record <- function(registry, kind, title, inputs, outputs, params, method,
                            insights = list(), tables = list(), plots = list(), extras = list()) {
  runs <- shiny::isolate(registry$runs)
  id <- sprintf("run_%04d", length(runs) + 1L)
  run <- list(id = id, kind = kind, title = title, created_at = Sys.time(), inputs = inputs,
              outputs = outputs, params = params, method = method, insights = insights,
              tables = tables, plots = plots, extras = extras)
  runs[[id]] <- analysis_capture(registry, run)
  registry$runs <- runs
  invisible(id)
}

analysis_update <- function(registry, run_id, ...) {
  runs <- shiny::isolate(registry$runs)
  if (!length(run_id) || is.null(runs[[run_id]])) return(invisible(NULL))
  changes <- list(...)
  run <- runs[[run_id]]
  run[names(changes)] <- changes
  if ("inputs" %in% names(changes)) {
    original <- run$input_items
    current <- shiny::isolate(registry$items)
    run$input_items <- c(original, current)[unname(run$inputs)]
    if (any(vapply(run$input_items, is.null, logical(1)))) return(invisible(NULL))
  }
  if ("insights" %in% names(changes)) {
    run$insights <- lapply(run$insights, function(x) {
      if (inherits(x, "shiny.tag")) attr(x, "ggnv_insight") else x
    })
  }
  runs[[run_id]] <- run
  registry$runs <- runs
  invisible(run_id)
}

registry_next_id <- function(registry) {
  counter <- shiny::isolate(registry$counter) + 1L
  registry$counter <- counter
  sprintf("obj_%04d", counter)
}

registry_summarize <- function(data, type) {
  if (is.matrix(data) || is.data.frame(data)) {
    return(list(
      rows = nrow(data),
      cols = ncol(data),
      colnames = head(colnames(data), 20),
      rownames = head(rownames(data), 20)
    ))
  }

  if (inherits(data, "igraph")) {
    return(list(
      nodes = igraph::vcount(data),
      edges = igraph::ecount(data),
      directed = igraph::is_directed(data)
    ))
  }

  list(class = class(data), type = type)
}

registry_add <- function(registry, name, type, data, source = NULL, params = list(), warnings = character(),
                         activate = TRUE) {
  id <- registry_next_id(registry)
  item <- list(
    id = id,
    name = name,
    type = type,
    data = data,
    summary = registry_summarize(data, type),
    created_at = Sys.time(),
    source = source,
    params = params,
    warnings = warnings
  )

  items <- shiny::isolate(registry$items)
  items[[id]] <- item
  registry$items <- items
  if (identical(type, "graph") && isTRUE(activate)) registry$active_graph <- id
  item
}

registry_add_with_id <- function(registry, id, name, type, data, source = NULL,
                                 params = list(), warnings = character(),
                                 created_at = NULL) {
  if (is.null(id) || !nzchar(as.character(id))) {
    return(registry_add(registry, name, type, data, source, params, warnings))
  }

  items <- shiny::isolate(registry$items)
  if (!is.null(items[[id]])) {
    return(registry_add(registry, name, type, data, source, params, warnings))
  }

  if (is.null(created_at)) {
    created_at <- Sys.time()
  }
  item <- list(
    id = id,
    name = name,
    type = type,
    data = data,
    summary = registry_summarize(data, type),
    created_at = created_at,
    source = source,
    params = params,
    warnings = warnings
  )

  items[[id]] <- item
  registry$items <- items

  if (identical(type, "graph")) registry$active_graph <- id
  id_number <- suppressWarnings(as.integer(sub("^obj_0*", "", id)))
  if (!is.na(id_number)) {
    registry$counter <- max(shiny::isolate(registry$counter), id_number)
  }
  item
}

registry_get <- function(registry, id) {
  registry$items[[id]]
}

registry_delete <- function(registry, id) {
  items <- shiny::isolate(registry$items)
  items[[id]] <- NULL
  registry$items <- items
  if (identical(shiny::isolate(registry$active_graph), id)) {
    graphs <- Filter(function(item) identical(item$type, "graph"), items)
    registry$active_graph <- if (length(graphs)) tail(names(graphs), 1L) else NULL
  }
  invisible(TRUE)
}

registry_count <- function(registry) {
  length(registry$items)
}

registry_list <- function(registry, type = NULL) {
  items <- registry$items
  if (!is.null(type)) {
    items <- Filter(function(x) identical(x$type, type), items)
  }

  if (!length(items)) {
    return(data.frame(
      id = character(),
      name = character(),
      type = character(),
      created_at = as.POSIXct(character()),
      stringsAsFactors = FALSE
    ))
  }

  data.frame(
    id = vapply(items, `[[`, "", "id"),
    name = vapply(items, `[[`, "", "name"),
    type = vapply(items, `[[`, "", "type"),
    created_at = as.POSIXct(vapply(items, function(item) as.numeric(item$created_at), 0),
                            origin = "1970-01-01"),
    stringsAsFactors = FALSE
  )
}

# A page can override the shared selection. Only a change of the active graph
# should replace its selection, never a newly registered plot or result.
common_graph_selection <- function(registry, choices, current = NULL) {
  active <- registry$active_graph
  session <- shiny::getDefaultReactiveDomain()
  key <- if (!is.null(session)) paste0("ggnv_graph_", session$ns("graph_id"))
  previous <- if (!is.null(session)) session$userData[[key]]
  if (!is.null(session)) session$userData[[key]] <- active
  if (identical(previous, active) && length(current) && current %in% choices) return(current)
  if (length(active) && active %in% choices) return(active)
  if (length(current) && current %in% choices) return(current)
  if (length(choices)) unname(choices[[1L]]) else character()
}

registry_choices <- function(registry, type = NULL) {
  listed <- registry_list(registry, type = type)
  if (!nrow(listed)) {
    return(stats::setNames(character(), character()))
  }
  stats::setNames(listed$id, paste0(listed$name, " [", listed$type, "]"))
}

registry_choices_by_type <- function(registry, types) {
  listed <- registry_list(registry)
  listed <- listed[listed$type %in% types, , drop = FALSE]
  if (!nrow(listed)) {
    return(stats::setNames(character(), character()))
  }
  stats::setNames(listed$id, paste0(listed$name, " [", listed$type, "]"))
}

registry_log_error <- function(registry, context, error) {
  entry <- list(context = context, message = conditionMessage(error), created_at = Sys.time())
  log <- shiny::isolate(registry$log)
  log[[length(log) + 1L]] <- entry
  registry$log <- log
  entry
}
