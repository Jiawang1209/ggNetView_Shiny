# Render through the same native Word primitives as the full step-by-step log.
report_write_topics <- function(snapshot, table_rows, add, starts, tables, figures) {
  runs <- snapshot$runs
  chapters <- report_chapters(runs)
  overview <- length(chapters) > 1L
  if (overview) {
    networks <- report_network_findings(snapshot)
    synthesis <- report_synthesis(snapshot)
    answers <- report_summary(runs, networks, synthesis)
    for (label in names(answers)) {
      add(label, "heading 2")
      add(answers[[label]])
    }
    # A topic guide is navigation, not a sample of the user's data.
    guide <- report_guide(chapters)
    add("阅读索引", "ReportCaption")
    tables(stats::setNames(list(guide), ""), nrow(guide), numbered = FALSE)
    add("专题按分析问题排列。每节标出原步骤编号，可在导出的 R 脚本中定位。表格选列关键结果，完整数据保存在 analysis_results.rds。", "ReportNote")
    if (length(networks) && (length(networks[[1L]]$tables) || length(networks) > 1L)) {
      z <- networks[[1L]]
      starts(paste0("综合解读　网络结构　 /　步骤 ", report_step_ids(z$steps)),
             paste0(z$name, " 的连接分布"))
      add(paste(z$highlights[setdiff(names(z$highlights), "网络规模")], collapse = ""))
      tables(z$tables, 10L)
      if (length(networks) > 1L) {
        other <- networks[[2L]]
        add("提高相关阈值后，哪些连接得以保留？", "heading 2")
        add(paste0("步骤 ", report_step_ids(other$steps)), "ReportSource")
        add(paste(other$highlights, collapse = ""))
        tables(other$tables)
      }
    }
    for (z in synthesis) {
      starts(paste0("综合解读　跨模块对照　 /　步骤 ", report_step_ids(z$steps)),
             paste0(z$name, " 的多项分析对照"))
      # Pair evidence with its own explanation, including when only two
      # comparable analyses were run and the other comparisons are absent.
      h <- z$highlights
      groups <- vapply(z$tables, function(x) {
        if ("移除比例" %in% names(x)) 3L else if ("Press" %in% names(x)) 2L else 1L
      }, integer(1))
      sections <- list(c("候选节点", "模块角色"), c("响应方向", "响应极值", "连通范围"),
                       c("移除策略", "连通性积分"))
      for (j in seq_along(sections)) {
        ix <- intersect(sections[[j]], names(h))
        if (length(ix)) add(paste(h[ix], collapse = ""))
        evidence <- z$tables[which(groups == j)]
        tables(evidence, if (length(z$tables) >= 3L && j == 2L) 3L else table_rows)
      }
      add(unname(h[setdiff(names(h), unlist(sections))]), "ReportNote")
    }
  }
  for (i in seq_along(chapters)) {
    ch <- chapters[[i]]
    steps <- runs[ch$steps]
    run <- steps[[1L]]
    kind <- run$kind
    charts <- any(vapply(steps, function(x) length(x$plots) > 0L, logical(1)))
    label <- sprintf("专题 %02d　%s　 /　步骤 %s", i, ch$title, report_step_ids(ch$steps))
    if (kind == "mantel" && length(steps) == 2L) {
      report_write_mantel(steps[[1L]], steps[[2L]], label, starts, add, tables)
      next
    }
    heading <- report_heading(run, ch$title)
    if (identical(heading, ch$title)) label <- sub(ch$title, ch$category, label, fixed = TRUE)
    starts(label, heading, overview)
    inputs <- report_sources(run)
    if (length(inputs)) add(paste0("输入　", paste(inputs, collapse = "、")), "ReportSource")
    methods <- run$method
    if (kind == "module_graph" && length(steps) == 2L && steps[[2L]]$kind == "magnify")
      methods <- c(methods, steps[[2L]]$method)
    add(methods, "ReportMethod")
    settings <- vapply(steps, function(x) report_settings(x) %||% "", "")
    if (kind == "module_graph" && length(steps) == 2L && steps[[2L]]$kind == "magnify")
      settings <- settings[2L]
    if (any(nzchar(settings))) add(paste(report_nonempty(settings), collapse = "　"), "ReportMeta")
    robust <- report_robustness_plot(run)
    report_write_insights(run, heading, !is.null(robust), add)
    cap <- if (charts) switch(kind, build = , rmt_build = 4L, compare = , zipi = 5L,
                              triple = 5L, module = 9L, 6L) else if (kind == "graph_info") 6L else table_rows
    if (kind == "sample_topology") cap <- min(7L, table_rows)
    if (kind %in% c("standard", "adaptive", "compare", "attack")) cap <- 5L
    evidence <- report_evidence(run, min(cap, table_rows))
    if (charts && kind %in% c("build", "rmt_build") && identical(names(evidence), "模块标签分布")) {
      # The graph carries the module labels. Preserve room for the actual network.
      evidence <- list()
    }
    for (step in steps) figures(step, evidence, min(cap, table_rows))
    tables(evidence, cap)
    if (!is.null(robust)) {
      starts(sprintf("专题 %02d　网络稳健性　 /　步骤 %s", i, report_step_ids(ch$steps)),
             "随机移除后，多少节点仍能存留？")
      if (length(inputs)) add(paste(inputs, collapse = "、"), "ReportSource")
      if (length(run$insights) >= 2L) {
        z <- run$insights[[2L]]
        add(paste(c(z$lead, z$details), collapse = ""))
        add(z$note, "ReportNote")
      }
      run$plots <- list("不同移除比例下的平均存留比例" = robust)
      figures(run, list(), 0L)
      z <- report_retention(run$tables[["网络稳健性"]])
      if (!is.null(z)) {
        ix <- unique(round(seq(1, nrow(z), length.out = min(6L, table_rows))))
        tables(list("丰度加权和不加权的结果（移除比例节选）" = z[ix, ]))
      }
    }
  }
}

report_write_insights <- function(run, heading, split_robust, add) {
  seen <- notes <- character()
  for (j in seq_along(run$insights)) {
    if (split_robust && j == 2L) next
    z <- run$insights[[j]]
    if (run$kind == "sample_topology" && identical(z$title, "样本覆盖与缺失") && isTRUE(z$lead %in% seen)) next
    keep <- switch(run$kind,
      build = c("特征保留", "相关方向"), rmt_build = c("扫描与构网", "相关方向"),
      rmt = c("扫描位置", "提前结束"), topology = c("随机对照", "路径范围", "连接分布", "局部聚集"),
      centrality = c("角色对照", "介数", "接近中心性", "特征向量", "PageRank"),
      attack = c("半数界线", "历史对比"), compare = c("连接差异", "模块重叠"),
      module = , adaptive = , standard = , triple = "检验结果", NULL)
    details <- z$details
    if (length(keep) && any(names(details) %in% keep)) details <- details[intersect(keep, names(details))]
    lead <- report_nonempty(z$lead)[1L]
    if (is.na(lead)) lead <- ""
    prefix <- paste0(heading, "。")
    if (length(lead) && startsWith(lead, prefix)) lead <- substring(lead, nchar(prefix) + 1L)
    else if (length(lead) && startsWith(lead, paste0(heading, "，")))
      lead <- substring(lead, nchar(heading) + 2L)
    if (run$kind %in% c("build", "rmt_build") && isTRUE(startsWith(lead, paste0("构建的", heading))))
      lead <- sub("^构建的.*，共有", "共有", lead)
    if (run$kind == "attack" && j == 1L && startsWith(heading, "相邻采样点"))
      lead <- sub("，相邻采样点间最大变化为[^。]+", "", lead)
    if (run$kind == "graph_info" && startsWith(lead, "包含")) lead <- paste0("该模块", lead)
    if (run$kind == "compare" && startsWith(lead, paste0(heading, "（")))
      lead <- paste0("共有节点占比为 ", sub("^（([^）]+)）", "\\1", substring(lead, nchar(heading) + 1L)))
    if (run$kind %in% c("press", "influence", "centrality") && length(names(details))) {
      for (k in seq_along(details)) {
        name <- names(details)[k]
        if (name %in% c("绝对值最大", "负向最强", "正向最强"))
          details[k] <- paste0("响应", name, "的节点为 ", details[k])
        else if (run$kind == "centrality" && name != "角色对照")
          details[k] <- paste0("按", name, "衡量，", details[k])
      }
    }
    text <- setdiff(report_nonempty(c(lead, details)), seen)
    seen <- c(seen, text, z$lead)
    if (length(text)) {
      if (j > 1L && run$kind != "attack") add(z$title, "heading 2")
      if ((run$kind == "gallery" || !length(run$input_items)) && length(z$context) && nzchar(z$context))
        add(z$context, "ReportSource")
      line <- paste(report_sentence(text), collapse = "")
      add(gsub("距离 的", "距离的", line, fixed = TRUE))
    }
    if (!run$kind %in% c("standard", "adaptive", "module") ||
        (isTRUE(run$params$drop_nonsig) && !length(report_environment(run))))
      notes <- c(notes, z$note)
  }
  notes <- report_nonempty(notes)
  if (length(notes)) add(paste(notes, collapse = ""), "ReportNote")
}

report_write_mantel <- function(a, b, label, starts, add, tables) {
  x <- a$tables[[1L]]
  y <- b$tables[[1L]]
  tab <- data.frame(x[1:2], Mantel = x$系数, "BH 校正 P" = x[["BH 校正 P"]],
                    偏系数 = y$系数, "偏检验 BH P" = y[["BH 校正 P"]], check.names = FALSE)
  before <- x[["BH 校正 P"]] <= 0.05
  after <- y[["BH 校正 P"]] <= 0.05
  starts(label, if (any(before != after)) "控制协变量后，哪些配对的判断发生变化？"
         else "控制协变量前后，各配对的检验结论一致")
  add(paste0("输入　", paste(report_sources(a), collapse = "、"), "　　控制变量　", report_sources(b)[3L]), "ReportSource")
  add(paste0("首先进行分块 Mantel 检验，再加入控制变量。", b$method), "ReportMethod")
  details <- if (length(b$insights)) b$insights[[1L]]$details
  add(c(report_settings(b), details[names(details) == "距离与置换"]), "ReportMeta")
  add(sprintf("同一组 %d 个分块配对中，控制协变量前有 %d 对达到 BH 校正 P ≤ 0.05，控制后有 %d 对。两次检验分别校正。", nrow(x), sum(before), sum(after)))
  change <- y$系数 - x$系数
  i <- which.max(abs(change))
  if (abs(change[i]) > 0) {
    add(sprintf("系数变化最大的是 %s 与 %s，从 %s 变为 %s，绝对变化量为 %s。",
        x$特征分块[i], x$环境分块[i], insight_num(x$系数[i], 4L),
        insight_num(y$系数[i], 4L), insight_num(abs(change[i]), 4L)))
  }
  tables(list("相同分块的 Mantel 系数及校正后的 P 值" = tab[order(abs(change), decreasing = TRUE), ]))
  add("系数反映样本间距离的对应关系。系数变化量是两次计算的描述性对照，未对差值另做显著性检验。", "ReportNote")
}
