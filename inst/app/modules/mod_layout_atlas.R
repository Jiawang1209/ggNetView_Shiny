# Embedded in Visual Lab. Keep reference networks out of the workspace until
# one is explicitly loaded, and the figures out of the initial page request.
layout_atlas <- local({
  value <- NULL
  function() {
    if (is.null(value)) value <<- readRDS(file.path(app_root, "inst/extdata/layout_atlas.rds"))
    value
  }
})

atlas_sample_name <- function(key) {
  switch(key, tree = "GO 层级树", large = "大网络", paste0(key, " 模块网络"))
}

atlas_sample <- function(registry, key) {
  graph <- layout_atlas()$graphs[[key]]
  for (item in registry$items) {
    if (identical(item$params$atlas_key, key) && identical(item$data, graph)) return(item)
  }
  name <- paste("图册", atlas_sample_name(key), sep = " · ")
  registry_add(registry, unique_registry_name(registry, name), "graph", graph,
    params = list(atlas_key = key), activate = FALSE)
}

atlas_incompatible <- function(graph, layout, grouping) {
  if (identical(grouping, "pie")) return("饼图节点使用独立布局，可载入示例查看效果。")
  if (layout == "dendrogram") {
    if (!igraph::is_directed(graph) || !igraph::is_tree(graph, mode = "all")) return("树形布局需要有向树。")
  } else if (!"Modularity" %in% igraph::vertex_attr_names(graph)) {
    return("当前网络缺少 Modularity 分组。")
  } else if (grepl("partite", layout) && layout != "multipartite_linear") {
    needed <- as.integer(layout_atlas()$catalog[[layout]]$small$key)
    actual <- length(unique(igraph::vertex_attr(graph, "Modularity")))
    if (actual != needed) return(sprintf("该布局需要 %d 个分区，当前网络有 %d 个。", needed, actual))
  }
  NULL
}

atlas_current_settings <- function(graph, current, series, view) {
  preset <- view$settings
  problem <- atlas_incompatible(graph, preset$layout, current$group_by)
  if (!is.null(problem)) stop(problem, call. = FALSE)
  preset$k_nn <- min(preset$k_nn, max(1, igraph::vcount(graph) - 1))
  # The reference SD is in coordinate units, not a percentage. Recompute the
  # reference span on the target graph (before the four adjustments for large
  # networks, after attraction and contraction for the small examples).
  if (preset$jitter) {
    big <- series$key == "large"
    # The same graph may now have different grouping or filtering controls.
    reference <- series$views[[if (big) 1 else 3]]$settings
    reference$k_nn <- preset$k_nn
    params <- visual_lab_params(utils::modifyList(current, reference), graph)
    pos <- do.call(ggNetView::ggNetView, c(list(graph, return_layout = TRUE), params))$layout_data$graph_ly_final
    preset$jitter_sd <- max(diff(range(pos$x)), diff(range(pos$y))) * if (big) .0015 else .005
  }
  preset
}

atlas_panel <- function(ns, series, layout, problem) {
  graph <- layout_atlas()$graphs[[series$key]]
  big <- series$key == "large"
  views <- series$views
  n <- length(views)
  first <- if (big) 2 else n
  pos <- function(i) sprintf("%.7f%%", 100 * (i - 1) / (n - 1))
  steps <- c("未调整", "强度 0.5", "缩放 0.9", "长轴的 0.5%", "净距 0.28 mm")
  step <- function(i) {
    v <- views[[i]]
    p <- v$settings
    note <- if (!big) steps[i] else if (i == 1) "未调整" else if (i == 2) "含 0.15% 抖动" else
      if (isTRUE(v$normal)) "重力 1 · 点径 1–5" else if (p$linlog) "减弱长边拉力" else
      if (p$module_strength > 0) paste("吸引强度", p$module_strength) else
      if (p$prevent_overlap) paste("净距", p$overlap_padding, "mm") else "缩放 0.9"
    if (isTRUE(v$unchanged)) note <- paste(note, "· 位置不变")
    tags$button(type = "button", class = "atlas-step", `data-step` = i,
      `aria-pressed` = if (i == first) "true" else "false",
      tags$span(class = "atlas-image", style = paste0("--frame:", pos(i))),
      tags$span(tags$strong(v$title), tags$small(note)))
  }
  caption <- function(i) {
    v <- views[[i]]
    p <- v$settings
    settings <- c(
      if (layout == "forceatlas2") paste0(if (p$strong_gravity) "强重力 " else "重力 ", p$gravity,
                                        if (p$linlog) " · LinLog"),
      if (p$layout_module == "adjacent") paste("相邻排列", p$k_nn),
      if (p$module_strength > 0) paste("吸引", p$module_strength),
      if (p$shrink != 1) paste("收缩", p$shrink),
      if (p$inner_shrink != 1) paste("内部收缩", p$inner_shrink),
      if (p$jitter) paste("抖动", if (big) "0.15%" else "0.5%"),
      if (p$prevent_overlap) paste("净距", p$overlap_padding, "mm"))
    div(class = "atlas-caption", hidden = if (i != first) NA,
      tags$strong(paste0("重叠 ", format(v$overlaps, big.mark = ","), " 对")),
      if (is.finite(v$same)) tags$span(sprintf("同模块近邻 %.1f%%", v$same)),
      tags$small(paste(c(settings, paste("长轴", p$overlap_span_mm, "mm")), collapse = " · ")))
  }
  div(class = "layout-atlas", `data-layout-id` = layout, `data-source` = series$key,
      style = sprintf("--strip:url('atlas/%s')", series$image),
    div(class = "atlas-head",
      tags$strong(if (layout == "forceatlas2") "ForceAtlas2" else layout),
      tags$span(sprintf("%s · %s 个节点 · %s 条边", atlas_sample_name(series$key),
        format(igraph::vcount(graph), big.mark = ","), format(igraph::ecount(graph), big.mark = ",")))),
    div(class = "atlas-compare",
      div(class = "atlas-figure",
          div(class = "atlas-image atlas-main", style = paste0("--frame:", pos(first)),
              role = "img", `aria-label` = paste(layout, views[[first]]$title)),
          div(`aria-live` = "polite", lapply(seq_len(n), caption))),
      div(class = "atlas-list",
          tags$strong(if (big) "参数对照" else "逐步叠加"),
          div(class = "atlas-steps", lapply(seq_len(n), step)))),
    div(class = "atlas-actions",
        tags$small(problem %||% "套用时保留当前网络的节点与连边样式。"),
        tags$button(type = "button", id = ns("atlas_sample"), class = "btn wb-secondary", `data-apply` = "sample",
                    title = "加入示例网络，使用图册中的节点和连边样式预览", "载入示例"),
        tags$button(type = "button", id = ns("atlas_current"), class = "btn btn-primary", `data-apply` = "current",
                    disabled = if (!is.null(problem)) NA, "套用到当前网络")),
    tags$details(class = "atlas-note",
      tags$summary("如何读图"),
      "指标只描述示例。重叠按圆形节点、描边与标注的长轴估算，未计入文字和连边。",
      if (series$key != "tree") paste0("同模块近邻是每个节点最近的 10 个节点中同组节点的平均占比。",
        if (big) "大网络只统计 15 个主要模块的 1,640 个中心节点。",
        "它会随布局变化，不能独立验证模块划分。"),
      if (big) "四项调整依次加入吸引、收缩、抖动和避让。",
      if (big && layout == "forceatlas2") "普通重力示例同时增大了点径与画幅。",
      "更换网络后，抖动幅度按新坐标范围换算。"))
}

# Use the same input bindings for the README shortcut and the atlas.
update_visual_inputs <- function(session, preset) {
  for (key in names(preset)) {
    value <- preset[[key]]
    if (key == "plot_type") updateRadioButtons(session, key, selected = value)
    else if (is.logical(value)) updateCheckboxInput(session, key, value = value)
    else if (is.numeric(value)) {
      text <- if (is.na(value)) "" else if (key == "jitter_sd") sprintf("%.17g", value) else value
      updateNumericInput(session, key, value = text)
    } else if (key %in% c("border_color", "linecolor", "custom_palette", "pointlabel")) {
      updateTextInput(session, key, value = value)
    } else updateSelectInput(session, key, selected = value)
  }
}

# This replaces the editing controls while browsing. The existing searchable
# dropdown remains the only layout input, including for thumbnail clicks.
atlas_index <- function(layouts) {
  div(class = "atlas-index",
    lapply(names(layouts), function(group) {
      div(tags$strong(group), div(class = "atlas-grid",
        lapply(unname(layouts[[group]]), function(id) {
          label <- sub("_layout$", "", sub("^circular_modules_", "", id))
          if (id == "forceatlas2") label <- "ForceAtlas2"
          if (id %in% position_layouts) label <- names(position_layouts)[match(id, position_layouts)]
          tags$button(type = "button", title = id, `data-atlas-id` = id,
            tags$span(tags$img(loading = "lazy", src = paste0("atlas/", id, ".webp"), alt = "")),
            tags$small(gsub("_", " ", label)))
        })))
    }))
}
