# Stable page keys also serve as deep-link targets. Page contents are mounted
# on first visit, so the initial document has no hidden plots or iframes.
workbench_pages <- data.frame(
  key = c("Introduction", "Gallery", "Data Hub", "Graph Builder", "RMT Builder",
          "Visual Lab", "Graph Explorer", "Topology", "Zi-Pi", "Perturbation",
          "Network Stability", "Network Compare", "Environment Links", "Export", "Manual"),
  id = c("landing", "gallery", "data_hub", "graph_builder", "rmt_builder",
         "visual_lab", "graph_explorer", "topology_results", "zipi_results", "perturbation",
         "network_stability", "network_compare", "environment_links", "export_center", "manual"),
  group = rep(c("工作空间", "数据与构网", "可视化与分析", "比较与关联", "输出与帮助"), c(2, 3, 5, 3, 2)),
  title = c("网络工作台", "示例库", "数据管理", "网络构建", "RMT 阈值",
            "网络绘图", "子图与模块", "拓扑分析", "Zi-Pi 角色", "扰动分析",
            "网络稳定性", "网络比较", "环境关联", "结果导出", "使用手册"),
  icon = c("grid", "collection", "database", "diagram-3", "graph-up-arrow",
           "palette", "bounding-box-circles", "bar-chart", "bullseye", "activity",
           "graph-up", "intersect", "grid-3x3-gap", "box-arrow-down", "book"),
  stringsAsFactors = FALSE
)

mod_manual_ui <- function(id) {
  if (!manual_available) {
    return(ui_empty_state("book", "本地手册未安装", "可在浏览器中查阅 ggNetView 在线手册。",
      tags$a(href = "https://jiawang1209.github.io/ggNetView-manual/",
             target = "_blank", rel = "noopener", "打开在线手册")))
  }
  tagList(
    div(class = "manual-bar",
        span("ggNetView 参考手册"),
        tags$a(href = "manual/index.html", target = "_blank", rel = "noopener",
               "在新窗口打开 ", wb_icon("arrow-up-right"))),
    tags$iframe(class = "ggnv-manual-frame", src = "manual/index.html", title = "ggNetView 参考手册")
  )
}
