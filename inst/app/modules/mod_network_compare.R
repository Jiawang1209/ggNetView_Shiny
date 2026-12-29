mod_network_compare_ui <- function(id) {
  ns <- shiny::NS(id)
  compare <- function(...) shiny::conditionalPanel("input.task === 'compare'", ..., ns = ns)
  grouped <- function(...) shiny::conditionalPanel("input.task === 'grouped'", ..., ns = ns)
  testing <- "(input.task === 'compare' ? input.graph_method : input.matrix_method) !== 'plot'"
  plotting <- paste0("!(", testing, ")")
  bslib::layout_sidebar(
    fill = FALSE, fillable = FALSE,
    sidebar = bslib::sidebar(
      open = "always", width = 320, title = "比较设置",
      shiny::radioButtons(ns("task"), "数据来源", inline = TRUE,
                          choices = c("已有网络" = "compare", "特征矩阵" = "grouped")),
      shiny::actionButton(ns("comparison_example"), "载入比较示例", class = "wb-secondary"),
      compare(
        shiny::radioButtons(ns("graph_method"), inline = TRUE, "分析任务", c("多网络连线图" = "plot",
          network_test_choices(c("overlap", "rewiring", "preservation", "roles")))),
        shiny::selectizeInput(ns("compare_graph_ids"), "选择网络（至少两个）",
                              choices = character(), multiple = TRUE),
        shiny::conditionalPanel(plotting, ns = ns,
        shiny::selectInput(ns("link_level"), "跨网络连线", c(
          "共享节点与匹配模块" = "Module&Node", "仅匹配模块" = "Module",
          "仅共享节点" = "Node", "匹配模块及其共享节点" = "NodeinModule",
          "节点、模块与全部轮廓" = "Module&Node2", "不连线" = "None"
        )),
        shiny::conditionalPanel("input.link_level !== 'Node' && input.link_level !== 'None'", ns = ns,
          shiny::selectInput(ns("sig_by"), "模块重叠筛选",
                             c("原始 P < 0.05" = "pvalue", "BH 校正 FDR < 0.05" = "FDR"))),
        shiny::selectInput(ns("compare_layout"), "网络间布局", comparison_group_layout_choices(),
                           selected = "row"),
        shiny::checkboxInput(ns("include_topology"), "同时计算静态拓扑（不做模拟）", FALSE))
      ),
      grouped(
        shiny::radioButtons(ns("matrix_method"), inline = TRUE, "分析任务", c("按样本分组构网" = "plot",
          network_test_choices(c("differential", "topology_diff")))),
        shiny::selectInput(ns("multi_matrix_id"), "特征矩阵", choices = character()),
        shiny::selectInput(ns("multi_group_id"), "样本分组表", c("未选择" = "")),
        shiny::conditionalPanel(plotting, ns = ns,
        shiny::conditionalPanel("!input.multi_group_id", ns = ns,
          shiny::selectInput(ns("multi_split"), "演示分组", c("按前后两半" = "halves", "按奇偶列" = "alternating")),
          shiny::helpText("正式分析请使用包含 Sample 和 Group 列的分组表。")),
        shiny::selectInput(ns("multi_method"), "推断方法", c("cor", "WGCNA", "SPARCC", "SpiecEasi")))
      ),
      shiny::conditionalPanel(testing, ns = ns, comparison_tests_ui(ns)),
      shiny::conditionalPanel(plotting, ns = ns,
      shiny::conditionalPanel("!input.common_positions", ns = ns,
        shiny::selectInput(ns("single_layout"), "单个网络布局",
                         c("fr", "forceatlas2", position_layouts, "circle", "gephi", "pack", "kk", "fr1", "fr2", "stress",
                           "WGCNA", "nicely", "grid", "petal", "star", "diamond", "square"))),
      shiny::checkboxInput(ns("common_positions"), "按同一张坐标表对齐", FALSE),
        shiny::conditionalPanel("input.common_positions", ns = ns,
          shiny::fileInput(ns("reference_file"), "节点坐标 CSV（name、x、y）", accept = ".csv"),
          shiny::tags$small("可在网络绘图页导出。需覆盖所有网络的节点名，沿用各自的边和属性。")),
      shiny::conditionalPanel("!input.common_positions", ns = ns,
        network_layout_controls(ns, "single_layout")),
      compare(shiny::actionButton(ns("run_compare"), "比较网络", class = "btn-primary w-100")),
      grouped(shiny::actionButton(ns("run_multi_group"), "绘制分组网络", class = "btn-primary w-100")),
      grouped(
        bslib::accordion(open = FALSE, bslib::accordion_panel("推断参数与图例",
            shiny::conditionalPanel("input.multi_method === 'cor' || input.multi_method === 'WGCNA'", ns = ns,
              shiny::selectInput(ns("multi_cor"), "相关系数", c("pearson", "spearman", "kendall"))),
            shiny::conditionalPanel("input.multi_method !== 'SpiecEasi'", ns = ns,
              bslib::layout_columns(col_widths = c(6, 6),
                shiny::numericInput(ns("multi_r"), "|r| 阈值", 0.7, min = 0, max = 1, step = 0.05),
                shiny::numericInput(ns("multi_p"), "P 阈值", 0.05, min = 0, max = 1, step = 0.01)),
              shiny::selectInput(ns("multi_proc"), "P 值校正", c("none", "BH", "BY", "holm", "bonferroni"))),
            shiny::checkboxInput(ns("multi_legend"), "显示各组图例", FALSE),
            shiny::helpText("颜色表示各组独立识别的模块，节点大小表示度数。"),
            shiny::conditionalPanel("input.multi_method === 'SPARCC'", ns = ns,
              shiny::numericInput(ns("multi_sparcc"), "SparCC 置换次数", 20, min = 1, step = 1)),
            shiny::conditionalPanel("input.multi_method === 'SpiecEasi'", ns = ns,
              shiny::selectInput(ns("multi_spiec"), "估计方法", c("mb", "glasso")))
        ))
      ),
      compare(
        bslib::accordion(open = FALSE,
          bslib::accordion_panel("配对与连线",
            shiny::textAreaInput(ns("comparison_pairs"), "只比较指定网络对", rows = 3,
                                 placeholder = "每行两个网络名，用英文逗号分隔"),
            shiny::helpText("留空比较所有组合。指定配对可以减少计算量。"),
            shiny::checkboxInput(ns("link_curve"), "使用曲线", FALSE),
            shiny::conditionalPanel("input.link_curve", ns = ns,
              shiny::selectInput(ns("link_curve_mode"), "弯曲方向",
                                 c("向外" = "outward", "向内" = "inward", "交叉" = "cross")),
              shiny::numericInput(ns("link_curvature"), "曲率", 0.2, min = 0, max = 1, step = 0.05)),
            shiny::numericInput(ns("node_width"), "节点连线宽度", 1, min = 0.05, step = 0.1),
            shiny::numericInput(ns("module_width"), "模块连线宽度", 1, min = 0.05, step = 0.1),
            shiny::checkboxInput(ns("network_outline"), "显示网络外轮廓", FALSE),
            shiny::checkboxInput(ns("drop_others"), "排除 Others 模块", FALSE)
          )
        )
      ),
      bslib::accordion(open = FALSE,
        bslib::accordion_panel("布局与复现",
          shiny::conditionalPanel("!input.common_positions && !/forceatlas2|multipartite_linear|circular_modules_centered|core_periphery/.test(input.single_layout)", ns = ns,
            shiny::selectInput(ns("layout_module"), "模块排列",
                               c("相邻" = "adjacent", "随机" = "random", "排序" = "order"))),
          shiny::checkboxInput(ns("scale_groups"), "统一网络尺寸", TRUE),
          shiny::selectInput(ns("compare_orientation"), "朝向",
                             c("上" = "up", "下" = "down", "左" = "left", "右" = "right")),
          shiny::numericInput(ns("compare_angle"), "旋转角度", 0, step = 15),
          bslib::layout_columns(col_widths = c(6, 6),
            shiny::numericInput(ns("compare_nrow"), "行数", "", min = 1, step = 1),
            shiny::numericInput(ns("compare_ncol"), "列数", "", min = 1, step = 1)),
          compare(
            shiny::numericInput(ns("compare_anchor_dist"), "网络间距", 1.8, min = 0.01, step = 0.1),
            shiny::numericInput(ns("compare_layout_anchor_dist"), "内部锚点间距", "", min = 0.01, step = 0.5),
            shiny::numericInput(ns("compare_sine_period"), "波形周期", 4, min = 0.01, step = 0.5),
            shiny::numericInput(ns("compare_label_offset"), "网络标签偏移", 0.32, min = 0, step = 0.05),
            shiny::numericInput(ns("compare_label_size"), "网络标签字号", 4, min = 0.1, step = 0.5)
          ),
          shiny::numericInput(ns("seed"), "随机种子", 1115, min = 0, step = 1)
        )
      ),
      shiny::textOutput(ns("status")))
    ),
    shiny::conditionalPanel(testing, ns = ns, network_test_output(ns)),
    shiny::conditionalPanel(plotting, ns = ns,
    shiny::conditionalPanel("!output.result_ready", ns = ns,
      compare(ui_empty_state("diagram-3", "比较网络之间的对应关系",
        "选择至少两个网络，查看共享节点、模块重叠检验和静态拓扑。", workbench_link("Graph Builder", "构建网络"))),
      grouped(ui_empty_state("collection", "按样本分组构建网络",
        "每组独立推断网络。绘图后可以核对每个样本的分组。", workbench_link("Data Hub", "导入分组表")))
    ),
    shiny::conditionalPanel("output.result_ready", ns = ns,
      shiny::uiOutput(ns("compare_metrics")),
      shiny::uiOutput(ns("insight")),
      bslib::navset_card_tab(
        id = ns("results"), full_screen = TRUE,
        bslib::nav_panel("网络图", value = "plot",
          shinycssloaders::withSpinner(shiny::plotOutput(ns("plot"), height = "53vh"), type = 6)),
        bslib::nav_panel("明细", value = "stats", DT::DTOutput(ns("stats"))),
        bslib::nav_panel("连线汇总", value = "summary", DT::DTOutput(ns("compare_links"))),
        bslib::nav_panel("模块重叠", value = "overlap", DT::DTOutput(ns("overlap"))),
        bslib::nav_panel("拓扑比较", value = "topology", DT::DTOutput(ns("compare_topology"))),
        bslib::nav_panel("报告", value = "report",
          shiny::helpText("连线距离受布局影响，仅表示图上距离。共享节点按名称匹配，模块重叠检验另见明细。"),
          DT::DTOutput(ns("report_presets"))),
        footer = workbench_link("Export", "导出图形与结果")
      )
    ))
  )
}

mod_network_compare_server <- function(id, registry) {
  mod_compare_environment_server(id, registry, section = "compare")
}
