# Native Word paragraphs, captions and tables. Plot rendering is deferred
# until download and uses the stored plot, never the analysis function.
report_text <- function(x) {
  x <- enc2utf8(as.character(x))
  x[is.na(x)] <- "—"
  gsub("[[:cntrl:]]+", " ", x)
}

report_layout_fields <- function(p) {
  c("node_order", "center_module", "core_by", "iterations", "gravity", "scaling_ratio",
    if (isTRUE(p$linlog)) "linlog", if (isTRUE(p$strong_gravity)) "strong_gravity",
    if (isTRUE(p$module_strength > 0)) "module_strength",
    if (isTRUE(p$shrink != 1)) "shrink", if (isTRUE(p$node_jitter)) "node_jitter_sd",
    if (isTRUE(p$prevent_overlap)) c("prevent_overlap", "overlap_padding", "overlap_span_mm"))
}

report_parameters <- function(run) {
  params <- Filter(function(x) length(x) > 0L, run$params)
  if (run$kind == "network_test") {
    params <- Filter(function(x) length(x) > 0L, c(params$options, params$display))
  }
  if (is.data.frame(params$layout_reference)) {
    params$layout <- paste0("共用坐标（", nrow(params$layout_reference), " 个参考节点）")
    params$layout_reference <- NULL
  }
  if (run$kind == "plot") {
    params <- c(params[intersect(c("layout", "layout_module", "group_by", "node_fill", "node_size",
      "node_size_range", "node_label_size", "node_label_check_overlap", "module_label_layout",
      "weight", "bandwidth", "grid_size", "show_edges", "edge_color", "edge_width", "node_label", "seed",
      report_layout_fields(params)), names(params))],
      run$extras[intersect(c("width", "height", "dpi"), names(run$extras))])
  }
  # A zoom can use two different engines. Keep the two sets distinct.
  if (run$kind == "magnify") {
    for (key in c("full_args", "sub_args")) {
      opts <- params[[key]]
      keep <- intersect(c(report_layout_fields(opts), if (isTRUE(opts$module_outline)) "module_outline"), names(opts))
      params[[key]] <- if (length(keep)) opts[keep]
    }
  }
  if (!length(params)) return(NULL)
  fields <- c(score_col = "评分字段", score_threshold = "评分下限", directed = "有向图",
    edge_scope = "连边范围", top_k = "保留数", threshold = "阈值", weights = "权重",
    node_handling = "节点处理", min_methods = "最少支持数", binarize = "二值化方式",
    binarize_topk = "保留数", binarize_threshold = "投票权重下限", use_existing_modules = "沿用模块",
    SpiecEasi.method = "SpiecEasi 方法", sparcc_R = "SparCC 重采样次数", nr_thresholds = "计划阈值数", min.mat.dim = "最低维度", unfold.method = "展开方法",
    modules = "原模块", new_name = "新名称", column = "字段", full_layout = "全图布局",
    sub_layout = "子图布局", select_module = "选定模块", combine = "合并方式", min_abundance = "丰度下限",
    selected_only = "仅选定节点", feature_count = "中心特征数", drop_nonsig = "隐藏不显著关联",
    spec_collapse = "合并特征", module_index = "模块指标", abundance_type = "丰度类型", link_level = "连线层级",
    module.method = "模块划分", transfrom.method = "数据转换", method = "方法",
    cor.method = "相关系数", proc = "多重校正", r.threshold = "相关阈值", p.threshold = "P 阈值",
    seed = "随机种子", top_modules = "保留模块数上限", bootstrap = "重复次数",
    parallel_api = "并行接口", parallel = "并行计算", n_workers = "进程数",
    module_col = "模块字段", zi_threshold = "Zi 阈值", pi_threshold = "Pi 阈值",
    adaptive = "逐次重排", critical_threshold = "临界点基线比例", paired = "配对",
    block = "置换区组", permutations = "置换次数", groups = "样本组", comparisons = "比较对",
    fraction = "重采样比例", replace = "有放回", conf.level = "置信水平", topology = "包含拓扑分析",
    topology.bootstrap = "移除模拟次数", topology.proc = "拓扑校正", topology.p.threshold = "拓扑 P 阈值",
    null_model = "随机对照", match_bins = "丰度分层数", abundance_col = "丰度字段",
    keep_isolates = "保留孤立节点", return_graph = "保留剩余图", target = "移除目标",
    update_centrality = "更新度数与强度", recompute_modules = "重新划分模块", strategy = "策略",
    metric = "图示指标", top_n = "图示数量", type = "图示类型", hub_col = "枢纽节点字段",
    exclude = "排除类别", reference = "参照网络序号", min_overlap = "最小保留比例", min_shared = "最少共享节点",
    include_others = "包括 Others", role_col = "角色字段", alpha = "显著性阈值",
    node_order = "列内排序", center_module = "中心分组", core_by = "核心评分", keep_stats = "保留统计量",
    weight = "节点权重", bandwidth = "密度带宽", grid_size = "每轴网格数",
    node_label_size = "节点字号", node_label_check_overlap = "隐藏重叠文字", module_label_layout = "模块标签位置",
    iterations = "迭代次数", gravity = "重力", scaling_ratio = "斥力系数", linlog = "LinLog",
    strong_gravity = "强重力", module_strength = "模块吸引强度", shrink = "组内缩放",
    node_jitter_sd = "抖动标准差", prevent_overlap = "节点避让", overlap_padding = "节点净距（mm）",
    overlap_span_mm = "固定长轴（mm）", full_args = "全图参数", sub_args = "放大区域参数",
    layout = "布局", layout_module = "模块布局", group_by = "分组", node_fill = "节点填色",
    node_size = "节点大小", node_size_range = "大小范围", show_edges = "显示边", edge_color = "边颜色",
    edge_width = "边宽", node_label = "节点标签", width = "宽度（英寸）", height = "高度（英寸）",
    dpi = "分辨率", label_size = "标签字号", bg_alpha = "背景透明度")
  values <- vapply(seq_along(params), function(i) {
    v <- params[[i]]
    value <- if (is.list(v)) jsonlite::toJSON(v, auto_unbox = TRUE, digits = 8L) else
      paste(utils::head(as.character(v), 10L), collapse = ", ")
    if (nchar(value) > 130L || length(v) > 10L) value <- paste0(substr(value, 1, 130), "…")
    key <- names(params)[i]
    if (!length(key) || is.na(key)) key <- paste("参数", i)
    if (key %in% names(fields)) key <- fields[[key]]
    if (is.numeric(v) && length(v) == 1L && is.finite(v)) value <- insight_num(v, 6L)
    if (identical(v, TRUE)) value <- "是"
    if (identical(v, FALSE)) value <- "否"
    if (identical(names(params)[i], "prevent_overlap") && isTRUE(v) && is.null(params$overlap_span_mm))
      value <- "自动"
    paste(key, "=", value)
  }, "")
  paste0(if (run$kind == "plot") "主要绘图参数　" else "参数　", paste(values, collapse = "　"))
}

report_preview_table <- function(value, limit) {
  # Subset before conversion, particularly for square matrices.
  tab <- value[seq_len(min(limit, nrow(value))), seq_len(min(6L, ncol(value))), drop = FALSE]
  rows <- rownames(tab)
  tab <- as.data.frame(tab, stringsAsFactors = FALSE)
  if (is.matrix(value) && length(rows)) tab <- data.frame(行名 = rows, tab, check.names = FALSE)
  labels <- report_text(names(tab))
  labels[!nzchar(labels)] <- "变量"
  names(tab) <- paste0("col", seq_along(tab))
  numeric <- vapply(tab, is.numeric, logical(1))
  tab[] <- lapply(tab, function(x) {
    v <- if (is.numeric(x)) insight_num(x, 4L) else report_text(x)
    ifelse(nchar(v) > 180L, paste0(substr(v, 1L, 177L), "…"), v)
  })
  # Limit the effect of unusually long IDs on adjacent numeric columns.
  widths <- vapply(seq_along(tab), function(i) {
    w <- nchar(c(labels[i], tab[[i]]), type = "width")
    max(8, min(43, max(w) + 1))
  }, numeric(1))
  widths <- 6.45 * widths / sum(widths)
  ft <- flextable::flextable(tab)
  ft <- flextable::set_header_labels(ft, values = stats::setNames(labels, names(tab)))
  ft <- flextable::theme_booktabs(ft)
  line <- officer::fp_border(color = "#B1A7AE", width = 0.55)
  ft <- flextable::hline_top(ft, border = line, part = "header")
  ft <- flextable::hline_bottom(ft, border = line, part = "header")
  ft <- flextable::hline_bottom(ft, border = line, part = "body")
  ft <- flextable::bg(ft, bg = "#F3F1F3", part = "header")
  ft <- flextable::font(ft, fontname = "Times New Roman", eastasia.family = "宋体", part = "all")
  ft <- flextable::fontsize(ft, size = 10, part = "all")
  ft <- flextable::padding(ft, padding.top = 1.8, padding.bottom = 1.8, padding.left = 4, padding.right = 4, part = "all")
  ft <- flextable::align(ft, align = "left", part = "all")
  if (any(numeric)) ft <- flextable::align(ft, j = which(numeric), align = "right", part = "all")
  # Keep percentages aligned with adjacent numerical columns.
  pct <- vapply(tab, function(x) all(grepl("(%|—)$", x)), logical(1))
  if (any(pct)) ft <- flextable::align(ft, j = which(pct), align = "right", part = "all")
  ft <- flextable::line_spacing(ft, space = 1, part = "all")
  ft <- flextable::width(ft, j = seq_along(tab), width = widths)
  ft <- flextable::set_table_properties(ft, layout = "fixed", opts_word = list(split = FALSE, repeat_headers = TRUE))
  # Keep compact tables intact. Long text and large tables flow over pages.
  compact <- nrow(tab) <= 10L && all(vapply(tab, function(x) max(nchar(x, type = "width")) <= 58L, logical(1)))
  ft <- flextable::paginate(ft, init = compact, hdr_ftr = TRUE)
  flextable::keep_with_next(ft, i = nrow(tab), value = FALSE, part = "body")
}

write_analysis_word <- function(snapshot, path, title = NULL, table_rows = 10L, layout = "thematic") {
  runs <- snapshot$runs
  stopifnot(length(runs) > 0L)
  if (!length(title) || !nzchar(trimws(title))) title <- "网络分析报告"
  title <- substr(report_text(trimws(title)), 1, 100)
  if (!length(table_rows) || !as.integer(table_rows) %in% c(5L, 10L, 25L, 50L, 100L)) table_rows <- 10L
  table_rows <- as.integer(table_rows)
  work <- tempfile("ggnv-report-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  doc <- officer::read_docx(file.path(getOption("ggnetview.app_root"), "inst/app/report-template.docx"))
  doc <- officer::set_doc_properties(doc, title = title, creator = "ggNetView")
  # Estimate used height in points using the bundled template's line spacing.
  # This is a layout hint only. Word still flows long prose and large tables.
  used <- 0
  add <- function(value, style = "Normal") {
    if (!length(value) || !any(nzchar(value))) return(invisible(NULL))
    text <- paste(report_text(value), collapse = " ")
    if (style == "ReportTopic") used <<- 0
    size <- switch(style, Title = c(48, 26, 9), "heading 1" = c(56, 23, 8),
      "heading 2" = c(66, 18.5, 12), ReportCaption = c(80, 16, 10),
      Normal = , ReportMethod = c(74, 17.7, 5), c(84, 15.5, 6))
    used <<- used + ceiling(nchar(text, type = "width") / size[1L]) * size[2L] + size[3L]
    doc <<- officer::body_add_par(doc, text, style = style)
  }
  thematic <- !identical(layout, "chronological")
  fig <- tbl <- 0L
  tables <- function(values, limit = table_rows, numbered = TRUE) {
    if (numbered) limit <- min(limit, table_rows)
    for (j in seq_along(values)) {
      value <- values[[j]]
      if (length(dim(value)) != 2L || !nrow(value) || !ncol(value)) next
      if (numbered) tbl <<- tbl + 1L
      note <- c(if (nrow(value) > limit) sprintf("前 %d 行，共 %d 行", limit, nrow(value)),
                if (ncol(value) > 6L) sprintf("前 6 列，共 %d 列", ncol(value)))
      add(paste0(if (numbered) paste0("表 ", tbl, "　"), names(values)[j],
                 if (length(note)) paste0("（", paste(note, collapse = "，"), "）")), "ReportCaption")
      doc <<- flextable::body_add_flextable(doc, value = report_preview_table(value, limit))
    }
  }
  figures <- function(run, evidence = list(), cap = 0L) {
    for (j in seq_along(run$plots)) {
      obj <- report_figure(run, j)
      if (is.null(obj)) next
      fig <<- fig + 1L
      f <- file.path(work, paste0("plot", fig, ".png"))
      ggplot2::ggsave(f, obj$plot, width = obj$width * obj$scale, height = obj$height * obj$scale,
                      dpi = 220, bg = "white", device = ragg::agg_png)
      if (thematic && length(run$plots) == 1L) {
        reserve <- sum(vapply(evidence, function(x) {
          if (length(dim(x)) != 2L || !nrow(x)) return(0)
          29 + 17.3 * (1 + min(nrow(x), cap))
        }, numeric(1)))
        free <- (648 - used - reserve - 50 - if (length(obj$note)) 22 else 0) / 72
        ratio <- max(0.76, min(1, free / obj$height))
        obj$width <- obj$width * ratio
        obj$height <- obj$height * ratio
      }
      add(paste0("图 ", fig, "　", names(run$plots)[j]), "ReportCaption")
      doc <<- officer::body_add_img(doc, f, width = obj$width, height = obj$height, style = "ReportFigure")
      add(obj$note, "ReportNote")
    }
  }
  starts <- function(label, heading, newpage = TRUE) {
    add(label, if (newpage) "ReportTopic" else "ReportLabel")
    add(heading, "heading 1")
  }
  add(title, "Title")
  add(sprintf("ggNetView %s　　%s　　共 %d 步分析", snapshot$version,
              format(snapshot$created, "%Y 年 %m 月 %d 日"), length(runs)), "ReportMeta")
  if (!thematic) {
    add(paste(vapply(runs, `[[`, "", "title"), collapse = "  →  "), "ReportNote")
    for (i in seq_along(runs)) {
      run <- runs[[i]]
      add(sprintf("%02d  %s", i, report_step_title(run)), "heading 1")
      sources <- vapply(run$input_items, `[[`, "", "name")
      if (length(sources)) add(paste0("输入　", paste(sources, collapse = "、")), "ReportSource")
      add(run$method, "ReportMethod")
      add(report_parameters(run), if (length(run$insights)) "ReportSource" else "ReportMeta")
      for (insight in run$insights) {
        add(insight$title, "heading 2")
        context <- insight$context
        if (length(context) && !context %in% sources) add(context, "ReportSource")
        add(insight$lead)
        for (j in seq_along(insight$details)) {
          label <- names(insight$details)[j]
          add(paste(c(if (length(label) && nzchar(label)) label, insight$details[[j]]), collapse = "　"))
        }
        add(insight$note, "ReportNote")
      }
      figures(run)
      tables(run$tables)
    }
  } else {
    report_write_topics(snapshot, table_rows, add, starts, tables, figures)
  }
  output <- file.path(work, "report.docx")
  print(doc, target = output)
  analysis_file(output, path)
}
