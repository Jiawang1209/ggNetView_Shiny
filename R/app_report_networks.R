# Read the versioned keys captured by analysis_snapshot(), never current
# registry IDs or display names. Consider only one partner for the focal graph.
report_network_build <- function(run) {
  p <- run$params
  builder <- run$extras$builder
  if (is.null(builder)) builder <- p$builder
  transform <- p$transfrom.method
  if (is.null(transform)) transform <- p$transform.method
  valid_string <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  valid_limit <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 0 && x <= 1
  if (!isTRUE(run$kind %in% c("build", "rmt_build", "rebuilt")) ||
      !isTRUE(builder %in% c("matrix", "matrix_rmt")) || !length(run$input_keys) ||
      !isTRUE(p$method %in% c("Hmisc", "cor", "WGCNA")) ||
      !isTRUE(p$cor.method %in% c("pearson", "spearman", "kendall")) ||
      !valid_string(transform) || !valid_string(p$proc) ||
      !valid_limit(p$p.threshold) || !valid_limit(p$r.threshold)) return(NULL)
  seed <- if (startsWith(transform, "rrarefy")) p$seed
  if (startsWith(transform, "rrarefy") && !isTRUE(is.finite(seed))) return(NULL)
  list(source = run$input_keys[[1L]], method = p$method, r = p$r.threshold,
       rmt = identical(run$kind, "rmt_build"),
       conditions = list(transform = transform, cor = p$cor.method, proc = p$proc,
                         p = as.numeric(p$p.threshold), seed = seed))
}

# Numeric endpoint codes are collision-free within the graph size limits
# below, even for arbitrary vertex names containing spaces or separators.
report_network_pair <- function(a, b, size, directed) {
  if (directed) (a - 1) * size + b else (pmin(a, b) - 1) * size + pmax(a, b)
}

report_network_pct <- function(n, d) sprintf("%.1f%%", 100 * n / d)

report_network_read <- function(snapshot, key, step, limit) {
  item <- snapshot$items[[key]]
  g <- item$data
  label <- item$name
  if (!isTRUE(nzchar(label, keepNA = TRUE))) label <- key
  obj <- list(key = key, name = label, step = unname(step), n = igraph::vcount(g), m = igraph::ecount(g),
              directed = igraph::is_directed(g), build = report_network_build(snapshot$runs[[step]]))
  if (max(obj$n, obj$m) > limit) return(obj)
  obj$ends <- igraph::as_edgelist(g, names = FALSE)
  obj$simple <- igraph::is_simple(g)
  obj$ids <- igraph::vertex_attr(g, "name")
  # ggNetView's weight is usually absolute strength. Never use it as a sign.
  r <- igraph::edge_attr(g, "correlation")
  if (!is.null(obj$build) && is.numeric(r) && length(r) == obj$m && all(is.finite(r)) &&
      all(abs(r) <= 1 + 1e-12)) obj$correlation <- r
  obj
}

report_network_structure <- function(obj, graph) {
  n <- obj$n
  m <- obj$m
  pct <- report_network_pct
  text <- c("网络规模" = sprintf("%s包含 %d 个节点、%d 条边。", if (obj$directed) "有向网络" else "无向网络", n, m))
  tables <- list()
  result <- function() list(key = obj$key, name = obj$name, highlights = text, tables = tables, steps = obj$step)
  if (is.null(obj$ends)) {
    text["统计范围"] <- "网络规模较大，此处仅列节点与边数，未展开逐边统计。"
    return(result())
  }
  if (length(obj$correlation)) {
    pos <- sum(obj$correlation > 0)
    neg <- sum(obj$correlation < 0)
    text["相关方向"] <- sprintf("正相关 %d 条（%s），负相关 %d 条（%s）%s。", pos, pct(pos, m), neg, pct(neg, m),
      if (m > pos + neg) sprintf("，另有 %d 条零值边", m - pos - neg) else "")
  }
  fields <- intersect(c("Modularity", "modularity3", "modularity2", "modularity", "module"),
                      igraph::vertex_attr_names(graph))
  if (!length(fields) || !n) return(result())
  labels <- as.character(igraph::vertex_attr(graph, fields[[1L]]))
  valid <- !is.na(labels) & nzchar(trimws(labels)) & labels != "Others"
  if (!any(valid)) return(result())
  groups <- unique(labels[valid])
  k <- length(groups)
  group <- match(labels, groups)
  nodes <- tabulate(group, k)
  a <- group[obj$ends[, 1L]]
  b <- group[obj$ends[, 2L]]
  known <- !is.na(a) & !is.na(b)
  cross <- known & a != b
  within <- tabulate(a[known & a == b], k)
  incident <- tabulate(c(a[cross], b[cross]), k)
  # Only format rows that can be displayed, even with one label per vertex.
  pick <- head(order(-nodes, method = "radix"), 100L)
  counts <- data.frame(模块 = groups[pick], 节点数 = nodes[pick], 内部边 = within[pick], 跨模块边 = incident[pick])
  if (obj$simple) {
    possible <- as.double(nodes[pick]) * (nodes[pick] - 1) / if (obj$directed) 1 else 2
    counts$内部密度 <- ifelse(possible > 0, pct(within[pick], possible), "—")
  }
  title <- if (k > 100L) "节点数前 100 的模块" else "各模块的内部连接与跨模块连接"
  if (any(cross)) title <- paste0(title, "（跨模块边在两端各计一次）")
  tables[[title]] <- counts
  i <- pick[1L]
  tied <- sum(nodes == nodes[i])
  prefix <- if (tied > 1L) sprintf("%d 个模块并列最大，以模块 %s 为例，", tied, groups[i]) else
    sprintf("模块 %s 的节点数最多，", groups[i])
  text["最大模块"] <- paste0(prefix, sprintf("占全网节点的 %s（%d/%d）", pct(nodes[i], n), nodes[i], n),
    if (m) sprintf("，内部边占全网边的 %s（%d/%d）", pct(within[i], m), within[i], m),
    if (obj$simple && nodes[i] > 1L) paste0("，内部密度为 ", counts$内部密度[1L]), "。")
  if (m && any(known)) {
    line <- sprintf("%d 条边位于同一模块，%d 条连接不同模块。", sum(within), sum(cross))
    if (any(cross)) {
      code <- report_network_pair(a[cross], b[cross], k, obj$directed)
      freq <- tabulate(match(code, unique(code)))
      most <- which.max(freq)
      edge <- which(cross)[which(!duplicated(code))[most]]
      pair <- paste(groups[a[edge]], if (obj$directed) "→ 模块" else "与模块", groups[b[edge]])
      ties <- sum(freq == freq[most])
      line <- paste0(line, if (ties > 1L) sprintf("%d 组模块对并列最多，例如", ties) else "",
        sprintf("模块 %s 有 %d 条连边，占跨模块边的 %s。", pair, freq[most], pct(freq[most], sum(cross))))
    }
    text["跨模块连接"] <- line
  }
  if (!all(valid)) {
    text["未归类节点"] <- sprintf("%d 个节点标签为空或归入 Others，涉及的 %d 条边未计入模块内外比较。", sum(!valid), sum(!known))
  }
  text <- text[intersect(c("最大模块", "跨模块连接", "相关方向", "未归类节点", "网络规模"), names(text))]
  result()
}

report_network_compare <- function(snapshot, main, other) {
  low <- if (main$build$r < other$build$r) main else other
  high <- if (identical(low$key, main$key)) other else main
  usable <- function(x) isTRUE(x$simple) && x$m > 0L && length(x$ids) == x$n &&
    !anyNA(x$ids) && all(nzchar(trimws(x$ids))) && !anyDuplicated(x$ids)
  if (!usable(low) || !usable(high) || low$directed != high$directed) return(NULL)
  ids <- unique(c(low$ids, high$ids))
  encode <- function(obj) {
    idx <- match(obj$ids, ids)
    report_network_pair(idx[obj$ends[, 1L]], idx[obj$ends[, 2L]], length(ids), obj$directed)
  }
  common <- match(encode(high), encode(low))
  shared <- sum(!is.na(common))
  vertices <- sum(high$ids %in% low$ids)
  pct <- report_network_pct
  limits <- c(low$build$r, high$build$r)
  r <- sprintf("%.6g", limits)
  if (r[1L] == r[2L]) r <- sprintf("%.17g", limits)
  tab <- data.frame(网络 = c(low$name, high$name), 相关阈值 = r,
                    节点数 = c(low$n, high$n), 边数 = c(low$m, high$m))
  criteria <- low$build$conditions
  method <- if (criteria$proc == "none") "未校正" else paste0(criteria$proc, " 校正后")
  steps <- c(low$step, high$step)
  # An RMT build permits a manual override. Cite the scan only when the
  # recorded recommendation, source and actual submitted threshold agree.
  for (obj in list(low, high)) {
    if (!obj$build$rmt) next
    inputs <- snapshot$runs[[obj$step]]$input_keys
    if (length(inputs) < 2L) next
    scan_key <- inputs[[2L]]
    scan <- snapshot$items[[scan_key]]$data
    if (!is.list(scan) || !is.numeric(scan$chosen_threshold) || !isTRUE(scan$chosen_threshold == obj$build$r)) next
    scan_id <- which(vapply(snapshot$runs, function(x) identical(x$kind, "rmt") &&
      identical(x$input_keys[1L], inputs[1L]) && scan_key %in% x$output_keys, logical(1)))
    if (!length(scan_id)) next
    steps <- c(steps, scan_id[1L])
    tab$相关阈值[limits == obj$build$r] <- paste0(r[limits == obj$build$r], "（RMT 推荐）")
  }
  text <- c("阈值比较" = sprintf("同一矩阵采用 %s 相关，%s P < %.6g。|r| 下限从 %s 提高到 %s，保留 %d/%d 个节点（%s）和 %d/%d 条边（%s）。",
    tools::toTitleCase(criteria$cor), method, criteria$p, tab$相关阈值[1L], tab$相关阈值[2L], vertices, low$n, pct(vertices, low$n),
    shared, low$m, pct(shared, low$m)))
  verified <- FALSE
  if (length(low$correlation) && length(high$correlation)) {
    x <- low$correlation
    y <- high$correlation
    tab$正相关 <- c(sum(x > 0), sum(y > 0))
    tab$负相关 <- c(sum(x < 0), sum(y < 0))
    same <- !is.na(common) & sign(x[common]) == sign(y)
    direction <- function(label, kept, total) {
      if (total) sprintf("%s保留 %d/%d 条（%s）", label, kept, total, pct(kept, total))
    }
    changes <- sum(x[common] * y < 0, na.rm = TRUE)
    signs <- c(direction("正相关", sum(same & y > 0), tab$正相关[1L]),
               direction("负相关", sum(same & y < 0), tab$负相关[1L]),
               if (changes) sprintf("%d 条共有边的相关方向反转", changes))
    if (length(signs)) text["方向保留"] <- paste0(paste(signs, collapse = "，"), "。")
    verified <- shared == high$m && vertices == high$n &&
      setequal(which(abs(x) >= high$build$r), common) && all(abs(x[common] - y) <= 1e-10) && all(same)
  }
  engines <- if (low$build$method == high$build$method) paste0("两次均使用 ", low$build$method) else
    sprintf("两次分别使用 %s 和 %s", low$build$method, high$build$method)
  text["逐边核对"] <- if (verified) {
    sprintf("%s。按较高阈值重新筛选低阈值网络的边，所得 %d 条边与高阈值网络完全一致，相关系数在数值误差范围内相同。", engines, shared)
  } else {
    sprintf("%s。高阈值网络另有 %d 个节点和 %d 条边未见于低阈值网络。以上为实际重叠，不能将差异单独归因于阈值。",
            engines, high$n - vertices, high$m - shared)
  }
  list(key = other$key, name = other$name, highlights = text,
       tables = list("同一矩阵在两种筛选阈值下的网络" = tab), steps = sort(unique(unname(steps))))
}

report_network_findings <- function(snapshot) {
  runs <- snapshot$runs
  items <- snapshot$items
  if (!length(runs) || !length(items)) return(list())
  # Unused examples can be selected when exporting. Prefer a graph with
  # actual evidence and retain the original producer as its source step.
  is_graph <- vapply(items, function(x) identical(x$type, "graph") && inherits(x$data, "igraph"), logical(1))
  graphs <- names(items)[is_graph]
  if (!length(graphs)) return(list())
  refs <- lapply(runs, function(x) c(x$input_keys, unname(x$output_keys)))
  used <- intersect(unlist(refs, use.names = FALSE), graphs)
  if (!length(used)) return(list())
  key <- if (isTRUE(snapshot$graph_key %in% used)) snapshot$graph_key else used[[1L]]
  step <- which(vapply(refs, function(keys) key %in% keys, logical(1)))[1L]
  limit <- 250000L
  main <- report_network_read(snapshot, key, step, limit)
  results <- list(report_network_structure(main, items[[key]]$data))
  if (is.null(main$build) || !isTRUE(main$simple) || !main$m ||
      !identical(items[[main$build$source]]$type, "matrix")) return(results)
  # Rank metadata, not graph pairs. Prefer a manual / RMT contrast, then
  # the widest threshold gap. Later identical reruns do not add findings.
  partner <- NULL
  best <- 0
  candidates <- vapply(runs, function(x) {
    if ("graph_obj" %in% names(x$output_keys)) x$output_keys[["graph_obj"]] else NA_character_
  }, "")
  positions <- match(candidates, names(items))
  for (i in which(is_graph[positions] & candidates != key)) {
    run <- runs[[i]]
    candidate <- candidates[[i]]
    build <- report_network_build(run)
    if (is.null(build) || !identical(build$source, main$build$source) ||
        !identical(build$conditions, main$build$conditions) || build$r == main$build$r) next
    rank <- 2 * (build$rmt != main$build$rmt) + abs(build$r - main$build$r)
    if (rank <= best) next
    g <- items[[positions[i]]]$data
    if (igraph::is_directed(g) != main$directed || igraph::ecount(g) == 0L ||
        max(igraph::vcount(g), igraph::ecount(g)) > limit) next
    partner <- list(key = candidate, step = i)
    best <- rank
  }
  if (!is.null(partner)) {
    other <- report_network_read(snapshot, partner$key, partner$step, limit)
    comparison <- report_network_compare(snapshot, main, other)
    if (!is.null(comparison)) results[[2L]] <- comparison
  }
  results
}
