# Keep a user's choice across unrelated registry writes. The choice vectors
# contain IDs, never graph data. Re-populating selectize can clear selections
# and trigger a chain of expensive dependent renders.
analysis_selectors <- function(input, session, registry, groups) {
  previous <- list()
  active <- NULL
  shiny::observe({
    for (type in names(groups)) {
      choices <- registry_choices_by_type(registry, strsplit(type, ",", fixed = TRUE)[[1]])
      activate <- identical(type, "graph") && !identical(active, registry$active_graph)
      if (activate) active <<- registry$active_graph
      if (!activate && identical(previous[[type]], choices)) next
      previous[[type]] <<- choices
      for (id in groups[[type]]) {
        selected <- shiny::isolate(input[[id]])
        if (identical(type, "graph") && (activate || !length(selected)) && length(active) && active %in% choices) {
          selected <- active
        }
        if (!length(selected) || !selected %in% choices) selected <- unname(head(choices, 1))
        shiny::updateSelectInput(session, id, choices = choices, selected = selected)
      }
    }
  })
  # A derived graph becomes the default on other pages. Keep the input
  # selection on the originating page so its new result stays visible.
  function() active <<- shiny::isolate(registry$active_graph)
}

analysis_item <- function(registry, id) {
  if (!shiny::isTruthy(id)) return(NULL)
  registry_get(registry, id)
}

analysis_error <- function(status, result) {
  status(paste(c(result$message, result$trace), collapse = " · "))
  notify(result$message, type = "error")
  invisible(NULL)
}

# The available width also depends on the collapsible app navigation and
# parameter sidebar. A grid based on container width stays compact on phones.
analysis_summary <- function(...) {
  shiny::div(style = paste("display:grid;gap:12px;margin-bottom:16px;",
    "grid-template-columns:repeat(auto-fit,minmax(min(128px,100%),1fr));"), ...)
}

analysis_graph_prompt <- function() {
  ui_empty_state(
    icon = "diagram-3", title = "先选择一个网络",
    hint = "从数据构建网络，或载入示例后再继续。",
    action = workbench_link("Graph Builder", "前往构网")
  )
}

# Dense calculations are always user-initiated. Report the cost of a single
# matrix, not an unsupported claim about peak process memory.
analysis_dense_note <- function(n) {
  if (!length(n) || n < 2000) return(NULL)
  shiny::div(class = "alert alert-warning",
    sprintf("%s 个节点的单个双精度方阵约占 %.0f MiB。计算可能需要多个矩阵，建议先提取子图。",
            format(n, big.mark = ","), n^2 * 8 / 1024^2))
}

safe_graph_info <- function(graph) {
  if (!inherits(graph, "igraph")) return(app_failure("请选择一个网络。"))
  fn <- resolve_ggnetview_function("get_info_from_graph")
  safe_call(fn(tidygraph::as_tbl_graph(graph)), "无法提取网络信息。")
}

graph_module_values <- function(graph) {
  if (!inherits(graph, "igraph")) return(character())
  fields <- intersect(c("Modularity", "modularity3", "modularity2", "modularity", "module"),
                      igraph::vertex_attr_names(graph))
  if (!length(fields)) return(character())
  igraph::vertex_attr(graph, fields[[1]])
}

normalize_graph_modularity_factor <- function(graph) {
  modularity <- graph_module_values(graph)
  if (!length(modularity)) return(graph)
  if (!is.factor(modularity)) modularity <- factor(as.character(modularity))
  igraph::set_vertex_attr(graph, "Modularity", value = droplevels(modularity))
}

graph_module_choices <- function(graph) {
  values <- graph_module_values(graph)
  modules <- if (is.factor(values)) levels(droplevels(values)) else sort(unique(as.character(values)))
  modules <- modules[!is.na(modules) & nzchar(modules)]
  stats::setNames(modules, modules)
}

safe_module_edit <- function(graph, modules = NULL, new_name = NULL, column = NULL, levels = NULL) {
  if (!inherits(graph, "igraph")) return(app_failure("请选择一个网络。"))
  graph <- tidygraph::as_tbl_graph(graph)
  if (!is.null(column)) {
    if (!length(column) || !column %in% igraph::vertex_attr_names(graph)) {
      return(app_failure("请选择一个已有的节点属性。"))
    }
    fn <- resolve_ggnetview_function("update_graph_modules2")
    return(safe_call(fn(graph, modules_new = column, levels = levels), "无法按节点属性重新分组。"))
  }
  new_name <- trimws(as.character(new_name))
  if (!length(modules) || !length(new_name) || is.na(new_name) || !nzchar(new_name)) {
    return(app_failure("请选择要更改的模块并填写新名称。"))
  }
  graph <- normalize_graph_modularity_factor(graph)
  rules <- stats::setNames(rep(new_name, length(modules)), modules)
  fn <- resolve_ggnetview_function("update_graph_modules")
  safe_call(fn(graph, modules = rules, levels = levels), "无法更新模块名称。")
}

safe_module_subgraph <- function(graph, select_module = NULL) {
  if (!inherits(graph, "igraph")) return(app_failure("请选择一个网络。"))
  fn <- resolve_ggnetview_function("get_subgraph")
  graph <- normalize_graph_modularity_factor(tidygraph::as_tbl_graph(graph))
  if (length(setdiff(select_module, graph_module_choices(graph)))) {
    return(app_failure("所选模块已发生变化，请重新选择。"))
  }
  safe_call(suppressMessages(fn(graph, select_module = select_module)), "无法提取模块子图。")
}

safe_sample_subgraph <- function(graph, matrix, select_sample = NULL, min_abundance = 0,
                                 combine = "union", selected_only = FALSE) {
  if (!inherits(graph, "igraph")) return(app_failure("请选择一个网络。"))
  fn <- resolve_ggnetview_function("get_sample_subgraph")
  # get_sample_subgraph() computes an induced graph for every input column.
  # Unselected samples do not enter the requested union/intersection.
  if (selected_only && length(select_sample)) {
    if (length(setdiff(select_sample, colnames(matrix)))) return(app_failure("找不到所选样本。"))
    matrix <- matrix[, select_sample, drop = FALSE]
  }
  if (!isTRUE(is.finite(min_abundance))) return(app_failure("请填写有效的丰度阈值。"))
  safe_call(fn(graph_obj = tidygraph::as_tbl_graph(graph), mat = matrix,
               select_sample = select_sample, min_abundance = min_abundance,
               combine = combine), "无法提取样本子图。")
}

subgraph_selected_graph <- function(result) {
  if (is.list(result) && inherits(result$sub_graph_select, "igraph")) result$sub_graph_select
}

subgraph_stat_table <- function(result, stat_name = c("stat_module", "stat_sample")) {
  stat_name <- match.arg(stat_name)
  if (!is.list(result) || is.null(result[[stat_name]])) return(data.frame())
  as.data.frame(result[[stat_name]], check.names = FALSE)
}
