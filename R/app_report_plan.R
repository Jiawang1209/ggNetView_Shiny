# Keep original step indices for references to the exported R script, including
# when two analyses use the same display name. Only group by versioned keys.
report_category <- function(kind) {
  switch(kind,
    build = , rebuilt = , rmt = , rmt_build = , plot = , compare = "网络构建与比较",
    graph_info = , module_graph = , edit_graph = , magnify = , sample_graph = "模块与样本子图",
    topology = , sample_topology = , centrality = , ivi = , zipi = "拓扑与节点角色",
    attack = , influence = , press = "扰动与响应",
    network_test = "网络对照与检验",
    grouped = "分组构网",
    standard = , adaptive = , module = , triple = "环境关联",
    mantel = "距离检验",
    gallery = "示例分析", "其他分析")
}

report_step_title <- function(r) {
  p <- r$params
  switch(r$kind,
    attack = switch(as.character(p$strategy %||% ""),
      random = "随机移除节点", targeted = "定向移除节点", r$title),
    mantel = switch(as.character(p$mantel_scope %||% ""),
      blocks = "分块 Mantel 检验", partial = "分块偏 Mantel 检验",
      if (identical(p$mantel_kind, "block_vs_col")) "整体与单项变量的 Mantel 检验" else "逐列 Mantel 检验"),
    plot = paste(if (is.null(p$grid_size)) "网络绘图" else "节点密度图", p[["layout"]] %||% "共用坐标"),
    standard = "特征与环境变量的关联", adaptive = "分块环境关联热图",
    module = "模块与环境变量的关联", triple = "网络与环境三联图",
    r$title)
}

report_step_ids <- function(ix) {
  ix <- sort(unique(as.integer(ix)))
  if (!length(ix)) return("")
  pieces <- split(ix, cumsum(c(TRUE, diff(ix) > 1L)))
  paste(vapply(pieces, function(z) paste(sprintf("%02d", unique(range(z))), collapse = "–"), ""),
        collapse = "、")
}

report_chapters <- function(runs) {
  priorities <- c("build", "rebuilt", "rmt", "rmt_build", "plot", "compare",
                  "graph_info", "module_graph", "magnify", "edit_graph", "sample_graph",
                  "topology", "sample_topology", "centrality", "ivi", "zipi",
                  "attack", "influence", "press", "network_test", "grouped", "standard", "adaptive",
                  "module", "triple", "mantel", "gallery")
  kinds <- vapply(runs, `[[`, "", "kind")
  # Reserve plots for their source before sorting topics. In particular a
  # module subgraph is listed after the standalone plot category.
  paired <- rep(NA_integer_, length(runs))
  available <- which(kinds == "plot")
  for (i in which(kinds %in% c("build", "rebuilt", "rmt_build", "module_graph"))) {
    if (!length(available) || !"graph_obj" %in% names(runs[[i]]$output_keys)) next
    key <- runs[[i]]$output_keys[["graph_obj"]]
    matches <- available[vapply(runs[available], function(x) identical(x$input_keys, key), logical(1))]
    if (any(matches > i)) {
      paired[i] <- min(matches[matches > i])
      available <- setdiff(available, paired[i])
    }
  }
  order <- order(match(kinds, priorities), seq_along(kinds))
  used <- seq_along(runs) %in% paired
  chapters <- list()
  for (i in order) {
    if (used[i]) next
    r <- runs[[i]]
    ids <- c(i, paired[i][!is.na(paired[i])])
    title <- report_step_title(r)
    if (length(ids) == 1L && i < length(runs) && length(r$input_keys)) {
      following <- runs[[i + 1L]]
      if (r$kind == "module_graph" && following$kind == "magnify" &&
          identical(r$input_keys, following$input_keys) && length(r$params$select_module) &&
          identical(r$params$select_module, following$params$select_module)) {
        ids <- c(i, i + 1L)
        title <- "模块子图与局部放大"
      } else if (report_mantel_pair(r, following)) {
        ids <- c(i, i + 1L)
        title <- "分块 Mantel 与偏 Mantel 检验"
      }
    }
    used[ids] <- TRUE
    chapters[[length(chapters) + 1L]] <- list(steps = ids, category = report_category(r$kind),
                                          title = title)
  }
  chapters
}

report_series <- function(chapters) {
  labels <- vapply(chapters, `[[`, "", "category")
  split(seq_along(labels), factor(labels, levels = unique(labels)))
}

report_nonempty <- function(x) {
  x <- as.character(x)
  unique(trimws(x[!is.na(x) & nzchar(trimws(x))]))
}

report_sentence <- function(x) {
  x <- report_nonempty(x)
  if (!length(x)) return("")
  ifelse(grepl("[。？！.!?]$", x), x, paste0(x, "。"))
}

# Summarise evidence within each original testing family. Never pool P
# values across methods, reruns or differing sets of candidate pairs.
report_environment <- function(r) {
  if (!r$kind %in% c("standard", "adaptive", "module", "triple", "mantel") ||
      !length(r$tables)) return(NULL)
  tab <- r$tables[[1L]]
  if (!is.data.frame(tab) || !nrow(tab) || !"系数" %in% names(tab)) return(NULL)
  pcol <- grep("校正 P$", names(tab), value = TRUE)
  if (!length(pcol) && "原始 P" %in% names(tab)) pcol <- "原始 P"
  if (!length(pcol) || !is.numeric(tab[[pcol[1L]]]) || !is.numeric(tab[["系数"]])) return(NULL)
  sig <- tab[[pcol[1L]]]
  valid <- is.finite(sig) & sig >= 0 & sig <= 1 & is.finite(tab[["系数"]])
  n <- sum(valid)
  if (!n) return(NULL)
  pass <- which(valid & sig <= .05)
  fmt <- function(v) {
    if (v > 0 && v < .0001) format(v, scientific = TRUE, digits = 3L)
    else insight_num(v, 4L)
  }
  criterion <- pcol[1L]
  decision <- if (length(pass)) sprintf("有 %d 对达到 %s ≤ 0.05", length(pass), criterion) else
    sprintf("没有配对达到 %s ≤ 0.05", criterion)
  strongest <- which.max(ifelse(valid, abs(tab[["系数"]]), -Inf))
  summary <- sprintf("%s中有 %d 个有效配对，%s。", report_step_title(r), n, decision)
  if (names(tab)[1L] %in% c("模块", "特征分块", "特征", "中心特征") &&
      names(tab)[2L] %in% c("环境变量", "环境分块") &&
      !anyNA(c(tab[[1L]][strongest], tab[[2L]][strongest]))) {
    feature <- paste(tab[[1L]][strongest], tab[[2L]][strongest], sep = " 与 ")
    if (identical(names(tab)[1L], "模块")) feature <- paste("模块", feature)
    summary <- paste0(summary, sprintf("系数绝对值最大的配对为 %s（系数 %s，%s = %s）。",
      feature, insight_num(tab[["系数"]][strongest]), criterion, fmt(sig[strongest])))
  }
  title <- if (!length(pass)) sprintf("%d 个有效配对均未达到 %s ≤ 0.05", n, criterion) else
    sprintf("%d 个有效配对中，%d 对达到 %s ≤ 0.05", n, length(pass), criterion)
  if (identical(r$kind, "module") && "模块" %in% names(tab) && length(pass) && !anyNA(tab$模块[valid])) {
    title <- sprintf("%d 对达到 %s ≤ 0.05，涉及 %d 个模块中的 %d 个", length(pass), criterion,
                    length(unique(tab$模块[valid])), length(unique(tab$模块[pass])))
  }
  list(title = title, summary = summary, n = n, count = length(pass), label = criterion, minimum = fmt(min(sig[valid])))
}

report_heading <- function(run, fallback) {
  stats <- report_environment(run)
  if (length(stats)) return(stats$title)
  if (!length(run$insights)) return(fallback)
  lead <- report_nonempty(run$insights[[1L]]$lead)
  if (!length(lead)) return(fallback)
  sentence <- sub("。.*", "", lead[1L])
  candidate <- switch(run$kind,
    build = , rmt_build = sub("，共有.*", "", sub("^构建的", "", sentence)),
    attack = if (grepl("，相邻采样点间最大变化为", sentence))
      paste0("相邻采样点间最大变化为", sub(".*，相邻采样点间最大变化为", "", sentence)) else fallback,
    compare = sub("（.*", "", sentence),
    graph_info = sub("，包含.*", "", sentence),
    ivi = sub("，可优先.*", "", sentence),
    grouped = sub("，相差.*", "", sentence),
    zipi = , topology = , module_graph = , sample_topology = , edit_graph = , rmt = ,
    magnify = , centrality = sentence, fallback)
  if (nchar(candidate, type = "width") <= 56L) candidate else fallback
}

# Compare block and partial Mantel only when the two input versions,
# settings and actual pairs match. Preserve each run's own adjusted P values.
report_mantel_pair <- function(a, b) {
  if (!identical(a$kind, "mantel") || !identical(b$kind, "mantel") ||
      !identical(a$params$mantel_scope, "blocks") || !identical(b$params$mantel_scope, "partial") ||
      length(a$input_keys) != 2L || length(b$input_keys) != 3L ||
      !identical(a$input_keys, b$input_keys[1:2]) || !length(a$tables) || !length(b$tables) ||
      length(a$plots) || length(b$plots)) return(FALSE)
  p <- a$params
  q <- b$params
  p$mantel_scope <- q$mantel_scope <- NULL
  x <- a$tables[[1L]]
  y <- b$tables[[1L]]
  labels <- c("特征分块", "环境分块")
  columns <- c(labels, "系数", "BH 校正 P")
  identical(p, q) && is.data.frame(x) && is.data.frame(y) && nrow(x) > 0L &&
    all(columns %in% names(x)) && all(columns %in% names(y)) &&
    identical(x[labels], y[labels]) && !anyDuplicated(x[labels]) && !anyNA(x[labels]) &&
    all(vapply(c(x[columns[3:4]], y[columns[3:4]]), function(z) is.numeric(z) && all(is.finite(z)), logical(1)))
}

# Stable guide references point at topic numbers even after the Word file is edited.
report_guide <- function(chapters) {
  sections <- report_series(chapters)
  data.frame(分析主题 = names(sections),
    收录内容 = vapply(sections, function(ix) {
      titles <- unique(vapply(chapters[ix], `[[`, "", "title"))
      n <- min(length(titles), 3L)
      while (n > 1L && nchar(paste(titles[seq_len(n)], collapse = "、"), type = "width") > 45L) n <- n - 1L
      paste0(paste(titles[seq_len(n)], collapse = "、"), if (length(titles) > n) "等")
    }, ""),
    专题编号 = vapply(sections, report_step_ids, ""), check.names = FALSE, row.names = NULL)
}

report_summary <- function(runs, networks, synthesis) {
  answers <- character()
  add <- function(label, x) if (length(x) && !is.na(x[1L]) && nzchar(x[1L])) answers[[label]] <<- unname(x[1L])
  if (length(networks)) {
    main <- networks[[1L]]
    h <- main$highlights
    label <- if ("最大模块" %in% names(h)) "连接集中在哪里？" else "网络规模如何？"
    add(label, paste0(main$name, "　", paste(unique(c(h[["网络规模"]], h[1L])), collapse = "")))
  }
  if (length(synthesis)) {
    z <- synthesis[[1L]]
    prefix <- if (length(networks) && identical(z$key, networks[[1L]]$key)) "" else paste0(z$name, "　")
    for (nm in intersect(c("候选节点", "移除策略", "响应方向"), names(z$highlights))) {
      add(switch(nm, 候选节点 = "哪些节点值得优先检查？", 移除策略 = "移除策略怎样影响连通性？",
                 响应方向 = "两种模型的响应是否一致？"), paste0(prefix, z$highlights[[nm]]))
      if (length(answers) == 3L) break
    }
  }
  tests <- Filter(Negate(is.null), lapply(runs, report_environment))
  if (length(tests)) {
    correction <- vapply(tests, `[[`, "", "label")
    counts <- vapply(tests, `[[`, integer(1), "count")
    # Keep separate denominators even when the same variable appears several times.
    best <- which.max(counts)
    label <- if (length(unique(correction)) == 1L) sprintf("按各次分析的 %s ≤ 0.05 分别判断，", correction[1L])
             else "按各次分析记录的 P 值口径分别判断，"
    kinds <- vapply(runs, `[[`, "", "kind")
    section <- if (!"mantel" %in% kinds) "环境关联" else if (!any(kinds %in%
      c("standard", "adaptive", "module", "triple"))) "距离检验" else "环境关联与距离检验"
    add(paste0(section, "有何发现？"),
        if (length(tests) == 1L) tests[[1L]]$summary else paste0(label,
          sprintf("%d 次分析中有 %d 次至少有一个配对达到阈值。", length(tests), sum(counts > 0L)),
          if (any(counts > 0L)) tests[[best]]$summary))
  }
  if (length(answers) < 3L) {
    for (r in runs) {
      if (length(r$insights) && !length(report_environment(r)) &&
          !(r$kind %in% c("build", "rmt_build") && length(networks))) {
        label <- report_step_title(r)
        if (!label %in% names(answers)) add(label, r$insights[[1L]]$lead)
      }
      if (length(answers) >= 3L) break
    }
  }
  answers
}
