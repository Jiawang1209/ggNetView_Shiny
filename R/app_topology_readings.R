# Descriptive readings of the v0.3.0 results. Keep computation and formatting
# separate from reactive inputs, and never rerun an analysis to explain it.
topology_names <- function(ids, unit = "个节点", limit = 3L) {
  n <- length(ids)
  paste0(paste(head(ids, limit), collapse = "、"), if (n > limit) paste0(" 等 ", n, " ", unit))
}

topology_extremes <- function(x, ids, label, digits = 3L, unit = "个样本") {
  good <- is.finite(x)
  if (!any(good)) return(NULL)
  x <- x[good]
  ids <- ids[good]
  lo <- min(x)
  hi <- max(x)
  show <- function(z) insight_num(z, digits)
  if (length(x) == 1L) return(sprintf("仅 %s 有有效值，%s为 %s。", ids, label, show(x)))
  if (isTRUE(all.equal(lo, hi))) return(sprintf("%d %s的%s均为 %s。", length(x), unit, label, show(hi)))
  if (show(lo) == show(hi)) digits <- 7L
  sprintf("%s 的%s最高（%s），%s 最低（%s）。",
          topology_names(ids[x == hi], unit, 2L), label, show(hi),
          topology_names(ids[x == lo], unit, 2L), show(lo))
}

# Compare the two estimates that are actually returned. The mean of G(n,m)
# graphs does not supply the spread required for a significance statement.
topology_reference <- function(tb) {
  random <- tb[["Random_nerwork"]] %||% tb[["Random_network"]]
  if (!length(random)) return(NULL)
  keys <- c(Transitivity_global = "全局聚类系数", Modularity = "模块度", Distance = "平均路径长度")
  pieces <- vapply(names(keys), function(key) {
    i <- match(key, tb$Topology)
    a <- tb$Target_network[i]
    b <- random[i]
    if (!is.finite(a) || !is.finite(b)) return("")
    pair <- insight_num(c(a, b))
    if (pair[1] == pair[2]) return(sprintf("%s与对照均约为 %s", keys[key], pair[1]))
    sprintf("%s %s，%s对照均值 %s", keys[key], pair[1], if (a > b) "高于" else "低于", pair[2])
  }, character(1))
  if (any(nzchar(pieces))) paste0(paste(pieces[nzchar(pieces)], collapse = "。"), "。")
}

topology_structure_reading <- function(item, tb, params, attached) {
  g <- item$data
  n <- igraph::vcount(g)
  if (!n || !is.data.frame(tb) || !all(c("Topology", "Target_network") %in% names(tb))) return(NULL)
  val <- function(key) tb$Target_network[match(key, tb$Topology)]
  directed <- igraph::is_directed(g)
  simple <- igraph::is_simple(g)
  sizes <- igraph::components(g, mode = "weak")$csize
  parts <- length(sizes)
  largest <- max(sizes)
  # Count reachable unordered pairs in linear space, without a distance matrix.
  lead <- if (n == 1L) "当前网络只有一个节点，无法比较节点之间的距离。" else if (parts == 1L) {
    sprintf("%d 个节点全部连通，任意两个节点之间都有路径。", n)
  } else if (largest == 1L) {
    sprintf("%d 个节点之间没有连接，无法估计不同节点间的平均距离。", n)
  } else {
    if (largest > n / 2) {
      rest <- range(sizes[-which.max(sizes)])
      sprintf("网络有 %d 个连通分量。最大的分量覆盖 %d 个节点（%s），其余分量各有 %s 个节点。",
              parts, largest, insight_pct(largest / n), paste(unique(rest), collapse = " 至 "))
    } else {
      sprintf("网络分成 %d 个互不连通的部分，最大的部分也只覆盖 %d 个节点（%s）。",
              parts, largest, insight_pct(largest / n))
    }
  }
  if (directed && n > 1) lead <- paste0("忽略边的方向后，", lead)
  path <- if (largest > 1 && is.finite(val("Distance"))) {
    scope <- if (parts > 1) paste0("全部节点对中有 ", insight_pct(sum(choose(sizes, 2)) / choose(n, 2)),
                                  " 可以互相到达。平均路径长度仅计入这些节点对，") else "任意两点之间的最短路径平均"
    paste0(scope, "为 ", insight_num(val("Distance"), 2), " 步",
           if (is.finite(val("Diameter"))) paste0("，最长为 ", val("Diameter"), " 步"), "。")
  }
  deg <- igraph::degree(g, mode = "all")
  ids <- igraph::vertex_attr(g, "name") %||% paste0("节点 ", seq_len(n))
  median_deg <- stats::median(deg)
  hub <- if (n > 1L && max(deg) > 0) {
    if (min(deg) == max(deg)) {
      sprintf("每个节点的度都是 %s，按连接数无法区分中心节点。", deg[1])
    } else {
      typical <- if (floor(median_deg) < mean(deg)) {
        sprintf("%d 个节点的度不超过 %s，低于全网平均值 %s。", sum(deg <= median_deg),
                floor(median_deg), insight_num(mean(deg), 2))
      } else sprintf("全网度数范围为 %s 至 %s，中位数为 %s。", min(deg), max(deg), median_deg)
      paste0(typical, topology_names(ids[deg == max(deg)]),
             if (directed) " 的总度最高" else " 的度最高", "（", max(deg), "）。")
    }
  }
  closure <- if (simple && !directed && is.finite(val("Transitivity_global")) && is.finite(val("Density"))) {
    sprintf("全网有 %s 的节点对直接相连。逐个节点统计它的邻居对，其中 %s 也彼此相连，形成三角形。",
            insight_pct(val("Density")), insight_pct(val("Transitivity_global")))
  }
  if (length(closure) && val("Transitivity_global") > 0.5 && val("Density") < 0.5) {
    lead <- paste0(lead, "全网多数节点对没有直接连接，但邻居之间的连接常形成三角形。")
  }
  random <- isTRUE(params$bootstrap > 0)
  reference <- if (random) topology_reference(tb)
  signs <- igraph::edge_attr(g, "correlation")
  association <- if (is.numeric(signs) && any(is.finite(signs) & signs != 0)) {
    nonzero <- signs[is.finite(signs) & signs != 0]
    if (isTRUE(item$params$method %in% c("cor", "Hmisc", "WGCNA", "SPARCC")) && length(nonzero) == igraph::ecount(g)) {
      sprintf("%d 条边中有 %d 条正相关（%s）、%d 条负相关。相关方向不能直接解释为促进或抑制。",
              length(nonzero), sum(nonzero > 0), insight_pct(mean(nonzero > 0)), sum(nonzero < 0))
    } else if (any(nonzero < 0)) {
      sprintf("按 correlation 字段统计，%d 条非零边中有 %d 条正值边、%d 条负值边。", length(nonzero),
              sum(nonzero > 0), sum(nonzero < 0))
    }
  }
  # The graph's stored labels may be edited or pooled into Others. The
  # package computes modularity again using its own community partition.
  modules <- if (is.finite(val("Modularity")) && is.null(reference)) {
    paste0("快速贪心法重新划分的模块度为 ", insight_num(val("Modularity")),
           "。", if (random) "没有可用的对照均值。" else "可将重复次数设为正数，与同规模随机网络比较。")
  }
  abundance <- if (attached) {
    pos <- val("Cohension_Positive")
    neg <- val("Cohension_Negative")
    c(if (is.finite(pos) || is.finite(neg)) paste0("丰度加权后的",
        paste(c(if (is.finite(pos)) paste0("正凝聚力为 ", insight_num(pos)),
                if (is.finite(neg)) paste0("负凝聚力为 ", insight_num(neg))), collapse = "，"),
        "。数值受丰度量纲影响。"),
      if (is.finite(val("Stability"))) paste0("两种加权方式下的平均存留比例合并为 ",
        insight_pct(val("Stability")), "，可在「稳健性」查看不同移除比例。"))
  }
  details <- c("随机对照" = reference, "路径范围" = path, "局部聚集" = closure,
               "连接分布" = hub, "边的符号" = association, "模块划分" = modules,
               if (length(abundance)) c("丰度与存留" = paste(abundance, collapse = "")))
  note <- c(if (identical(item$params$component, "largest")) "此示例只保留了原网络的最大连通分量。",
            if (random) sprintf("对照为 %d 个节点数、边数及有向性相同的随机网络。与均值的差距不能用于判断统计显著性。", params$bootstrap),
            if (!simple) "网络有自环或重边，密度不能直接解释为相连节点对的比例。",
            if (directed) "连通分量和路径按无向方式统计。")
  analysis_insight("网络结构解读", lead, details, note, item$name)
}

topology_samples_reading <- function(stats, item, matrix_name, tb = NULL) {
  ok <- stats$Status %in% "OK"
  n <- nrow(stats)
  good <- stats[ok, , drop = FALSE]
  count <- nrow(good)
  complete <- good$Node == igraph::vcount(item$data)
  lead <- if (n == count) sprintf("%d 个样本全部计算成功。", n) else sprintf("%d 个样本中有 %d 个成功计算。", n, count)
  if (count) {
    lead <- paste0(lead, if (all(complete)) {
      "所有成功样本都保留了原网络的全部节点，得到相同的子图。"
    } else if (any(complete)) {
      sprintf("其中 %d 个保留全部节点，%s 仅覆盖部分节点。", sum(complete),
              topology_names(good$Sample[!complete], "个样本"))
    } else {
      sprintf("各样本均只覆盖原网络的一部分，最多保留 %d 个节点（%s）。",
              max(good$Node), insight_pct(max(good$Node) / igraph::vcount(item$data)))
    })
  }
  failed <- which(!ok)
  empty <- failed[stats$Node[failed] == 0]
  other <- setdiff(failed, empty)
  facts <- c(
    if (length(empty)) c("没有交集" = paste0(topology_names(stats$Sample[empty], "个样本"),
                                       " 的非零特征与网络节点没有交集，请核对特征 ID 和丰度。")),
    if (length(other)) c("计算失败" = paste0(topology_names(stats$Sample[other], "个样本"), " 未进入汇总，详见样本状态。"))
  )
  if (count && is.null(tb)) {
    facts <- c(facts, "节点覆盖" = topology_extremes(good$Node, good$Sample, "节点数"),
               "连接保留" = topology_extremes(good$Edge, good$Sample, "边数"))
  } else if (count) {
    compare <- function(key, label) {
      use <- tb$Topology == key & tb$Sample %in% good$Sample
      topology_extremes(tb$Target_network[use], tb$Sample[use], label, 5L)
    }
    facts <- c(facts, "连接水平" = compare("Degree", "平均度"),
               if (igraph::is_simple(item$data)) c("网络密度" = compare("Density", "密度")),
               "模块结构" = compare("Modularity", "模块度"))
  }
  note <- if (count) paste0("按各样本丰度非零的节点提取原网络子图，沿用原有连边。",
                             if (!all(complete)) "样本间的差异也受节点覆盖范围影响。")
  analysis_insight(if (is.null(tb)) "样本覆盖与缺失" else "样本之间的结构差异",
                   lead, facts, note, paste(item$name, matrix_name, sep = " · "))
}

topology_removal_reading <- function(tb, params, source) {
  # ggNetView's simulation is on the thresholded association matrix, not
  # just the edges displayed in the original graph. One row per dose & mode.
  rows <- tb[is.finite(tb$remain.mean) & is.finite(tb$Proportion.removed), , drop = FALSE]
  if (!nrow(rows)) return(NULL)
  sample <- "Sample" %in% names(rows)
  half <- rows[abs(rows$Proportion.removed - 0.5) < 1e-8, , drop = FALSE]
  if (!nrow(half)) return(NULL)
  wt <- half[half$weighted == "weighted", , drop = FALSE]
  un <- half[half$weighted == "unweighted", , drop = FALSE]
  # Use the same set of samples when comparing weighted and unweighted means.
  if (sample) {
    shared <- intersect(wt$Sample, un$Sample)
    if (!length(shared)) return(NULL)
    wt <- wt[match(shared, wt$Sample), ]
    un <- un[match(shared, un$Sample), ]
  }
  if (!nrow(wt) || !nrow(un)) return(NULL)
  a <- mean(wt$remain.mean)
  b <- mean(un$remain.mean)
  lead <- sprintf("%s随机移除 50%% 的节点后，丰度加权与不加权的平均存留比例分别为 %s 和 %s。",
                  if (sample) paste0("在两种方式均有结果的 ", length(shared), " 个样本中，") else "",
                  insight_pct(a), insight_pct(b))
  gap <- if (abs(a - b) < 1e-10) "两种方式的平均存留比例相同。" else
    sprintf("按丰度加权后，平均存留比例%s %s 个百分点。", if (a > b) "高出" else "低了",
            insight_num(abs(a - b) * 100, 2))
  if (sample) {
    facts <- c("加权结果" = topology_extremes(wt$remain.mean, wt$Sample, "存留比例"),
               "不加权结果" = topology_extremes(un$remain.mean, un$Sample, "存留比例"))
  } else {
    cross <- function(mode) {
      at <- rows$Proportion.removed[rows$weighted == mode & rows$remain.mean <= .5]
      if (length(at)) insight_pct(min(at))
    }
    w <- cross("weighted")
    u <- cross("unweighted")
    facts <- if (length(w) && length(u)) c("存留降至一半" = sprintf(
      "按移除比例从小到大看，平均存留比例首次降至一半或以下时，加权组移除了 %s，不加权组移除了 %s。", w, u))
    if (is.finite(wt$remain.sd[1]) && is.finite(un$remain.sd[1])) {
      facts <- c(facts, "重复间波动" = sprintf("移除一半节点时，两组存留比例的标准差分别是 %s 和 %s 个百分点。",
        insight_num(100 * wt$remain.sd[1], 2), insight_num(100 * un$remain.sd[1], 2)))
    }
  }
  model <- if (identical(params$method, "SpiecEasi")) {
    paste("SPIEC-EASI", params$SpiecEasi.method)
  } else if (length(params$method)) {
    paste0(if (identical(params$method, "SPARCC")) "SparCC" else params$cor.method,
           "，|r| ≥ ", params$r.threshold, "，",
           if (identical(params$proc, "none")) "原始" else paste0(params$proc, " 校正后"),
           " P < ", params$p.threshold)
  }
  note <- paste0("每个比例重复 ", params$bootstrap, " 次。用丰度矩阵重新估计关联",
                 if (length(model)) paste0("（", model, "）"),
                 "。存留比例为移除后平均关联值大于零的节点数除以模拟开始时的节点数。")
  analysis_insight("随机移除下的存留情况", lead, c("加权差异" = gap, facts), note, source)
}

topology_nodes_reading <- function(tb, metric, params, name) {
  ivi <- identical(metric, "node_ivi")
  keys <- intersect(if (ivi) "IVI" else params$measures, names(tb))
  labels <- c(stats::setNames(names(centrality_measures()), unname(centrality_measures())), IVI = "综合影响力")
  ids <- as.character(tb$name %||% paste0("节点 ", seq_len(nrow(tb))))
  reasons <- c(Betweenness = "在其他节点对的最短路径上承担了最多的中介作用", Closeness = "到可达节点的距离总和最小",
               Eigenvector = "与高分节点的连接更突出", PageRank = "随机游走中的访问权重最高",
               Hub_score = "与高权威得分节点的连接更突出", Authority_score = "与高枢纽得分节点的连接更突出",
               Coreness = "属于本网络最高阶的核", Harmonic = "到其他节点的距离倒数之和最大",
               IVI = "可优先检查排名靠前的节点在扰动模拟中的表现")
  facts <- NULL
  winners <- list()
  leaders <- integer(nrow(tb))
  distinct <- 0L
  for (key in keys) {
    x <- tb[[key]]
    keep <- which(is.finite(x))
    if (!length(keep)) next
    hi <- max(x[keep])
    # Do not infer a unique hub from numerical noise on symmetric graphs.
    best <- keep[abs(x[keep] - hi) <= 1e-9 * max(1, abs(hi))]
    if (length(best) == length(keep)) next
    winners[[key]] <- best
    distinct <- distinct + 1L
    leaders[best] <- leaders[best] + 1L
    line <- paste0(topology_names(ids[best]), if (length(best) > 1L) " 并列第一" else " 排名第一",
        "（", insight_num(hi, 5), "），", reasons[[key]], "。")
    facts <- c(facts, stats::setNames(line, labels[key]))
    if (ivi) facts <- c(facts, "分数分布" = sprintf("有 %d 个有效得分，中位数为 %s，最低为 %s。",
      length(keep), insight_num(stats::median(x[keep])), insight_num(min(x[keep]))))
  }
  lead <- if (!distinct) {
    "本次指标没有足够的有效值或节点得分相同，无法据此区分关键节点。"
  } else if (distinct == 1L) {
    first <- unname(facts[1])
    label <- names(facts)[1]
    facts <- facts[-1]
    paste0("从", label, "看，", first)
  } else if (max(leaders) > 1L) {
    sprintf("在能区分节点的 %d 项指标中，%s 在 %d 项中取得最高分（含并列）。",
            distinct, topology_names(ids[leaders == max(leaders)]), max(leaders))
  } else "不同指标指向不同节点，没有节点同时在两项指标上排名第一。"
  nmiss <- sum(vapply(keys, function(k) sum(!is.finite(tb[[k]])), numeric(1)))
  if (length(winners$Betweenness) == 1L && length(winners$PageRank) == 1L) {
    bridge <- winners$Betweenness
    popular <- winners$PageRank
    contrast <- if (bridge == popular) {
      paste0(ids[bridge], " 同时位居介数和 PageRank 首位，连接路径和随机游走都集中在该节点。")
    } else {
      paste0("承担最多最短路径中介作用的是 ", ids[bridge], "，随机游走中访问权重最高的是 ",
             ids[popular], "。两类角色落在不同节点上。")
    }
    facts <- c("角色对照" = contrast, facts)
  }
  note <- c(if (length(keys) > distinct) sprintf("有 %d 项未区分出名次。", length(keys) - distinct),
            if (nmiss) sprintf("排名略去 %d 个非有限值。", nmiss),
            if (ivi) "IVI 用于筛选候选节点，不能直接推断移除后的损失。" else
              if ("Closeness" %in% keys) "网络不连通时，接近中心性可能把小分量中的节点排在前面。" else
                "排名反映节点在当前网络中的结构位置，不能直接推断生态功能。")
  analysis_insight(if (ivi) "综合影响力解读" else "节点角色与排名", lead, facts, note,
                   paste(name, if (ivi) paste0("IVI · d = ", params$d) else if (params$weighted) "按连接强度加权" else "无权网络", sep = " · "))
}
