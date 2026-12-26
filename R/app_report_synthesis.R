# Cross-step summaries use the versioned snapshot keys. Workspace IDs and
# display names can be reused after a restore and are never join keys here.
synthesis_output <- function(snapshot, run, field) {
  if (!field %in% names(run$output_keys)) return(NULL)
  key <- run$output_keys[[field]]
  if (length(key) == 1L && !is.na(key)) snapshot$items[[key]]$data
}

synthesis_peaks <- function(x) {
  good <- which(is.finite(x))
  if (!length(good)) return(integer())
  best <- max(x[good])
  good[abs(x[good] - best) <= 1e-9 * max(abs(best), 1e-12)]
}

synthesis_names <- function(x) {
  paste0(paste(utils::head(x, 2L), collapse = "、"),
         if (length(x) > 2L) sprintf(" 等 %d 个节点", length(x)))
}

# Compare recorded trajectories, never an interpolated value or a ribbon.
# AUC comparisons additionally require identical, complete sampling grids.
synthesis_attacks <- function(snapshot, runs, graph) {
  n <- igraph::vcount(graph)
  curve <- function(run) {
    x <- synthesis_output(snapshot, run, "curve")
    if (!is.data.frame(x) || !all(c("fraction", "value", "metric") %in% names(x)) ||
        !is.numeric(x$fraction) || !is.numeric(x$value)) return(NULL)
    x <- x[x$metric %in% "LCC_fraction", , drop = FALSE]
    if (nrow(x) < 3L || any(!is.finite(x$fraction) | x$fraction < 0 | x$fraction > 1) ||
        anyDuplicated(round(x$fraction, 12L))) return(NULL)
    x <- x[order(x$fraction), , drop = FALSE]
    x$value[!is.finite(x$value) | x$value < 0 | x$value > 1] <- NA_real_
    x
  }
  rnd <- curve(runs$random)
  tgt <- curve(runs$targeted)
  if (is.null(rnd) || is.null(tgt)) return(NULL)
  if (rnd$fraction[1] == 0 && tgt$fraction[1] == 0 &&
      !isTRUE(abs(rnd$value[1] - tgt$value[1]) < 1e-10)) return(NULL)
  index <- match(round(tgt$fraction, 12L), round(rnd$fraction, 12L))
  removed <- round(tgt$fraction * n)
  delta <- tgt$value - rnd$value[index]
  common <- which(is.finite(delta) & removed > 0 & removed < n &
                    removed == round(rnd$fraction[index] * n))
  if (!length(common)) return(NULL)
  ties <- common[synthesis_peaks(abs(delta[common]))]
  i <- ties[1L]
  p <- runs$targeted$params
  methods <- c(degree = "度", strength = "强度", betweenness = "介数", closeness = "接近中心性",
               eigenvector = "特征向量中心性", ivi = "IVI")
  if (!isTRUE(p$centrality %in% names(methods)) ||
      !(isTRUE(p$decreasing) || identical(p$decreasing, FALSE))) return(NULL)
  strategy <- paste0("按", methods[[p$centrality]], if (p$decreasing) "从高到低" else "从低到高")
  component <- if (igraph::is_directed(graph)) "最大弱连通分量" else "最大连通分量"
  main <- if (all(abs(delta[common]) < 1e-12)) {
    sprintf("%s移除与随机移除在 %d 个共同采样点的%s占比相同。", strategy, length(common), component)
  } else {
    sprintf("移除 %s（%d 个节点）时，%s占原网络的比例在随机移除下为 %s，%s移除为 %s，后者%s %s 个百分点%s。",
      insight_pct(tgt$fraction[i]), removed[i], component, insight_pct(rnd$value[index[i]]),
      strategy, insight_pct(tgt$value[i]), if (delta[i] > 0) "高" else "低",
      insight_num(100 * abs(delta[i]), 1L),
      if (length(ties) > 1L) sprintf("（%d 处差距并列最大）", length(ties)) else
        if (length(common) > 1L) "（共同采样点中差距最大）" else "")
  }
  highlights <- c("移除策略" = main)
  if (nrow(tgt) == nrow(rnd) && !anyNA(index) && all(is.finite(delta)) &&
      all(removed == round(rnd$fraction[index] * n))) {
    area <- function(run) synthesis_output(snapshot, run, "robustness")$R_index
    values <- c(area(runs$random), area(runs$targeted))
    if (length(values) == 2L && all(is.finite(values))) {
      highlights["连通性积分"] <- sprintf("在相同的 %d 个采样点上，随机和定向移除的 R_index 分别为 %s 和 %s。",
        nrow(tgt), insight_num(values[1], 5L), insight_num(values[2], 5L))
    }
  }
  show <- sort(unique(c(i, common[round(seq(1, length(common), length.out = min(4L, length(common))))])))
  table <- data.frame(移除比例 = insight_pct(tgt$fraction[show]), 移除节点数 = removed[show],
    随机均值 = insight_pct(rnd$value[index[show]], 2L), 定向移除 = insight_pct(tgt$value[show], 2L),
    "定向减随机（百分点）" = round(delta[show] * 100, 2L), check.names = FALSE)
  title <- paste0(component, "占原网络的比例（共同采样点节选）")
  list(highlights = highlights, tables = stats::setNames(list(table), title))
}

# A single unambiguous row per node is required. Match on node IDs rather
# than the original order, since Influence and Press sort by absolute effect.
synthesis_column <- function(tb, field, ids) {
  if (!is.data.frame(tb) || !all(c("name", field) %in% names(tb))) return(NULL)
  keys <- as.character(tb[["name"]])
  keys[duplicated(keys) | duplicated(keys, fromLast = TRUE)] <- NA_character_
  v <- tb[[field]][match(ids, keys)]
  if (!is.numeric(v) || !any(is.finite(v))) return(NULL)
  v[!is.finite(v)] <- NA_real_
  v
}

synthesis_responses <- function(snapshot, runs, graph, ids) {
  inf <- runs$influence
  press <- runs$press
  meta <- Filter(function(x) is.data.frame(x) && "stable" %in% names(x), press$tables)
  stable <- length(meta) == 1L && isTRUE(meta[[1]]$stable) &&
    (!"eigen_real_max" %in% names(meta[[1]]) || isTRUE(meta[[1]]$eigen_real_max < 0))
  if (!stable || !isTRUE(press$extras$is_graph)) press <- NULL
  if (!is.null(inf) && !is.null(press)) {
    if (!setequal(inf$params$source, press$params$source) || anyDuplicated(press$params$source) ||
        !isTRUE(inf$params$signed) || !isTRUE(is.finite(inf$params$delta)) ||
        !isTRUE(inf$params$delta > 0)) return(NULL)
  }
  src <- if (!is.null(inf)) inf$params$source else press$params$source
  if (!length(src) || anyDuplicated(src) || !all(src %in% ids)) return(NULL)
  models <- Filter(Negate(is.null), list(
    影响值 = synthesis_column(synthesis_output(snapshot, inf, "influence"), "Influence", ids),
    Press = synthesis_column(synthesis_output(snapshot, press, "response"), "net_response", ids)))
  if (!length(models)) return(NULL)
  valid <- !ids %in% src & Reduce(`&`, lapply(models, is.finite))
  if (!any(valid)) return(NULL)
  models <- lapply(models, function(x) { x[!valid] <- NA_real_; x })
  highlights <- character()
  if (length(models) == 2L) {
    a <- models[[1L]]
    b <- models[[2L]]
    pos <- valid & a > 0 & b > 0
    neg <- valid & a < 0 & b < 0
    zero <- valid & a == 0 & b == 0
    opposite <- valid & sign(a) * sign(b) < 0
    one <- valid & xor(a == 0, b == 0)
    highlights["响应方向"] <- paste0("以 ", synthesis_names(src), " 为源，另有 ", sum(valid),
      " 个节点可比较。影响传播与 Press 均为正的有 ", sum(pos), " 个，均为负的有 ", sum(neg),
      " 个，均为零的有 ", sum(zero), " 个",
      if (any(opposite)) paste0("，方向相反的有 ", sum(opposite), " 个"),
      if (any(one)) paste0("，仅一项为零的有 ", sum(one), " 个"), "。")
    aligned <- function(x, y, direction) {
      one <- synthesis_peaks(x)
      two <- synthesis_peaks(y)
      if (length(one) == 1L && identical(one, two) && x[one] > 0 && y[one] > 0)
        paste0(ids[one], " 的", direction, "响应在两种模型中均最强")
    }
    same <- c(aligned(a, b, "正向"), aligned(-a, -b, "负向"))
    if (length(same)) highlights["响应极值"] <- paste0(paste(same, collapse = "，"), "。")
    if (any(zero)) {
      membership <- igraph::components(graph, mode = "weak")$membership
      outside <- !membership %in% membership[ids %in% src]
      if (any(zero & outside)) {
        highlights["连通范围"] <- paste0("两项响应均为零的 ", sum(zero), " 个节点",
          if (all(outside[zero])) "都" else paste0("中，", sum(zero & outside), " 个"),
          "位于源节点所在的", if (igraph::is_directed(graph)) "弱", "连通分量之外。")
      }
    }
  }
  strongest <- function(x) c(if (any(x > 0, na.rm = TRUE)) utils::head(synthesis_peaks(x), 2L),
                              if (any(x < 0, na.rm = TRUE)) utils::head(synthesis_peaks(-x), 2L))
  list(models = models, valid = valid, src = src, highlights = highlights,
       selected = unique(unlist(lapply(models, strongest), use.names = FALSE)))
}

synthesis_nodes <- function(snapshot, runs, graph) {
  ids <- as.character(igraph::vertex_attr(graph, "name"))
  if (!length(ids) || anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids)) return(NULL)
  result <- synthesis_responses(snapshot, runs, graph, ids)
  labels <- c(Betweenness = "介数", PageRank = "PageRank", Harmonic = "调和中心性",
              Eigenvector = "特征向量中心性", Closeness = "接近中心性", Coreness = "核数",
              Hub_score = "枢纽得分", Authority_score = "权威得分")
  central <- synthesis_output(snapshot, runs$centrality, "node_metrics")
  zi <- synthesis_output(snapshot, runs$zipi, "zipi")
  scores <- list()
  leaders <- list()
  # For a compact table choose the first discriminating centrality in the
  # priority order above. Never rank an inherited, unrequested column.
  for (field in intersect(names(labels), runs$centrality$params$measures)) {
    x <- synthesis_column(central, field, ids)
    best <- synthesis_peaks(x)
    if (length(best) && length(best) < sum(is.finite(x))) {
      scores[[labels[field]]] <- x
      break
    }
  }
  scores$IVI <- synthesis_column(synthesis_output(snapshot, runs$ivi, "node_metrics"), "IVI", ids)
  scores$Zi <- synthesis_column(zi, "within_module_connectivities", ids)
  scores$Pi <- synthesis_column(zi, "among_module_connectivities", ids)
  for (label in names(scores)) {
    x <- scores[[label]]
    best <- synthesis_peaks(x)
    if (length(best) && length(best) < sum(is.finite(x))) leaders[[label]] <- best
  }
  groups <- unique(ifelse(names(leaders) %in% c("Zi", "Pi"), "Zi-Pi", names(leaders)))
  paired <- length(result$models) == 2L
  compare <- length(groups) + as.integer(paired || length(result$selected) > 0L) >= 2L
  if (compare) {
    # At least one common observation is needed for a horizontal comparison.
    valid <- lapply(scores[names(leaders)], is.finite)
    if (length(result$models)) valid$response <- result$valid
    compare <- any(Reduce(`&`, valid))
  }
  if (!compare && !paired) return(NULL)
  highlights <- character()
  tables <- list()
  used <- c(if ("影响值" %in% names(result$models)) "influence",
            if ("Press" %in% names(result$models)) "press")
  degree <- igraph::degree(graph, mode = "all")
  top <- synthesis_peaks(degree)
  if (length(top) == length(ids)) top <- integer()
  selected <- integer()
  if (compare) {
    candidates <- c(list(度 = top), leaders)
    # Include one example of each maximum before a second tied leader.
    selected <- unique(c(unlist(lapply(candidates, utils::head, 1L), use.names = FALSE),
                         result$selected, match(result$src, ids),
                         unlist(lapply(candidates, utils::head, 2L), use.names = FALSE)))
    selected <- utils::head(selected, 10L)
    rank <- function(ii, label, score) {
      if (!length(ii)) return(NULL)
      sprintf("%s 的%s%s最高（%s）", synthesis_names(ids[ii]), label,
              if (length(ii) > 1L) "并列" else "", insight_num(max(score[ii]), if (label == "介数") 2L else 4L))
    }
    key <- intersect(names(leaders), unname(labels))
    used <- c(used, if (length(key)) "centrality", if ("IVI" %in% names(scores)) "ivi",
              if (any(c("Zi", "Pi") %in% names(scores))) "zipi")
    text <- c(rank(top, if (igraph::is_directed(graph)) "总度" else "度", degree))
    if (length(key)) text <- c(text, rank(leaders[[key]], key, scores[[key]]))
    if (length(leaders$IVI)) {
      if (length(key) && setequal(leaders[[key]], leaders$IVI)) {
        text[length(text)] <- paste0(text[length(text)], "，IVI 也最高（", insight_num(max(scores$IVI, na.rm = TRUE)), "）")
      } else text <- c(text, rank(leaders$IVI, "IVI", scores$IVI))
    }
    if (length(text)) highlights["候选节点"] <- paste0(paste(text, collapse = "。"), "。")
    if (all(c("Zi", "Pi") %in% names(scores))) {
      roles <- as.character(zi$type[match(ids, as.character(zi$name))])
      ok <- is.finite(scores$Zi) & is.finite(scores$Pi) &
        roles %in% c("Peripherals", "Connectors", "Module hubs", "Network hubs")
      if (any(ok)) {
        outside <- sum(ok & roles == "Peripherals")
        line <- if (outside == sum(ok)) sprintf("%d 个有效节点全部归为外围节点。", outside) else
          sprintf("%d 个有效节点中，%d 个至少达到一项角色阈值。", sum(ok), sum(ok) - outside)
        other <- unique(c(top, unlist(leaders[key], use.names = FALSE), leaders$IVI))
        peripheral <- other[ok[other] & roles[other] == "Peripherals"]
        if (length(peripheral)) line <- paste0(line, synthesis_names(ids[peripheral]),
          " 在全网指标中居首，但 Zi 和 Pi 均低于本次阈值。")
        highlights["模块角色"] <- line
      }
    }
    values <- data.frame(节点 = ids[selected], 度 = unname(degree[selected]), check.names = FALSE)
    for (label in names(scores)) values[[label]] <- scores[[label]][selected]
    title <- if (any(lengths(candidates) > 2L)) "候选节点的结构指标（并列时节选）" else "候选节点的结构指标"
    tables[[title]] <- values
  }
  highlights <- c(highlights, result$highlights)
  if (length(result$models)) {
    shown <- unique(c(result$selected, selected))
    shown <- shown[result$valid[shown]]
    if (length(shown)) {
      tab <- data.frame(节点 = ids[shown], 度 = unname(degree[shown]), check.names = FALSE)
      if (compare && !is.null(scores$IVI)) tab$IVI <- scores$IVI[shown]
      for (label in names(result$models)) tab[[label]] <- result$models[[label]][shown]
      tables[[paste0("对 ", synthesis_names(result$src), " 扰动的响应（已排除源节点）")]] <- tab
    }
  }
  if (!length(highlights) && !length(tables)) return(NULL)
  list(highlights = highlights, tables = tables, used = used)
}

report_synthesis <- function(snapshot) {
  labels <- c(centrality = "中心性", ivi = "IVI", zipi = "Zi-Pi", influence = "影响传播",
              press = "Press", random = "随机移除", targeted = "定向移除")
  groups <- list()
  for (i in seq_along(snapshot$runs)) {
    run <- snapshot$runs[[i]]
    kind <- if (identical(run$kind, "attack")) run$params$strategy else run$kind
    if (!isTRUE(kind %in% names(labels)) || !length(run$input_keys)) next
    key <- run$input_keys[[1L]]
    if (is.na(key) || !nzchar(key) || !identical(snapshot$items[[key]]$type, "graph")) next
    groups[[key]][[kind]] <- c(groups[[key]][[kind]], i)
  }
  out <- list()
  keys <- names(groups)
  if (isTRUE(snapshot$graph_key %in% keys)) keys <- c(snapshot$graph_key, setdiff(keys, snapshot$graph_key))
  for (key in keys) {
    positions <- groups[[key]]
    item <- snapshot$items[[key]]
    if (length(positions) < 2L || !inherits(item$data, "igraph")) next
    chosen <- vapply(positions, function(x) x[length(x)], integer(1))
    runs <- stats::setNames(snapshot$runs[chosen], names(chosen))
    nodes <- if (sum(!names(runs) %in% c("random", "targeted")) >= 2L)
      synthesis_nodes(snapshot, runs, item$data)
    attacks <- if (all(c("random", "targeted") %in% names(runs)))
      synthesis_attacks(snapshot, runs, item$data)
    if (is.null(nodes) && is.null(attacks)) next
    used <- c(nodes$used, if (!is.null(attacks)) c("random", "targeted"))
    chosen <- chosen[names(chosen) %in% used]
    h <- nodes$highlights
    highlights <- c(h[names(h) == "候选节点"], attacks$highlights["移除策略"],
                    h[names(h) != "候选节点"], attacks$highlights["连通性积分"])
    highlights <- highlights[!is.na(highlights)]
    repeated <- intersect(names(positions)[lengths(positions) > 1L], names(chosen))
    if (length(repeated)) {
      highlights["记录选择"] <- paste0("同类分析取最后一次记录，",
        paste(sprintf("%s取第 %d 步", labels[repeated], chosen[repeated]), collapse = "、"), "。")
    }
    out[[key]] <- list(key = key, name = item$name, steps = sort(unique(unname(chosen))), highlights = highlights,
                       tables = c(nodes$tables, attacks$tables))
  }
  out
}
