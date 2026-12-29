mod_environment_links_ui <- function(id) {
  ns <- shiny::NS(id)
  when <- function(condition, ...) shiny::conditionalPanel(condition, ..., ns = ns)
  field <- function(id, label, default, min = 0, step = 0.5, max = NA) {
    shiny::numericInput(ns(id), label, default, min = min, step = step, max = max)
  }
  run <- function(task, id, label) {
    when(sprintf("input.task === '%s'", task), shiny::actionButton(ns(id), label, class = "btn-primary w-100"))
  }
  correlations <- c("pearson", "spearman", "kendall")
  adjustments <- c("不校正" = "none", "BH" = "BH", "BY" = "BY", "Holm" = "holm", "Bonferroni" = "bonferroni")
  bslib::layout_sidebar(
    fill = FALSE, fillable = FALSE,
    sidebar = bslib::sidebar(
      open = "always", width = 320, title = "关联设置",
      shiny::selectInput(ns("task"), "分析类型", choices = c(
        "特征与环境热图" = "standard", "自适应热图" = "adaptive",
        "模块与环境热图" = "module", "网络三联图" = "triple", "Mantel 检验表" = "mantel"
      )),
      shiny::selectInput(ns("spec_id"), "特征矩阵（样本在列）", character()),
      shiny::selectInput(ns("env_id"), "环境矩阵（按样本 ID 对齐）", character()),
      when("input.task === 'module'",
        shiny::selectInput(ns("module_graph_id"), "模块所属网络", character()),
        shiny::selectInput(ns("module_index"), "模块指标",
          c("第一主成分 · eigengene" = "eigengene", "丰度 · abundance" = "abundance")),
        when("input.module_index === 'abundance'",
          shiny::selectInput(ns("module_abundance_type"), "汇总方式", c("总和" = "sum", "均值" = "mean"))),
        shiny::selectInput(ns("module_layout"), "网络布局", c("circle", "forceatlas2", position_layouts, "fr", "gephi", "pack", "kk", "nicely", "WGCNA")),
        network_layout_controls(ns, "module_layout")
      ),
      when("input.task === 'triple'",
        shiny::selectInput(ns("triple_graph_id"), "网络对象", character()),
        workbench_pair(field("triple_feature_count", "中心特征数上限", 3, 1, 1),
                       field("triple_radius", "外围半径", 4, 1, 0.5)),
        shiny::helpText("按节点顺序匹配同名特征，至少保留一个外围节点。"),
        shiny::selectInput(ns("triple_env_adjust"), "环境相关 P 值校正", adjustments),
        shiny::selectInput(ns("triple_link_adjust"), "跨矩阵 P 值校正", adjustments)
      ),
      when("input.task !== 'triple' && input.task !== 'mantel'",
        shiny::selectInput(ns("relation_method"), "跨矩阵关联方法",
                           c("相关分析" = "correlation", "Mantel 检验" = "mantel"))),
      when("input.task !== 'mantel'",
        shiny::selectInput(ns("cor_method"), "热图相关系数", correlations)),
      when("input.task === 'mantel' || (input.task !== 'triple' && input.relation_method === 'mantel')",
        when("input.task === 'mantel'",
          shiny::selectInput(ns("mantel_scope"), "检验范围",
            c("逐个环境变量" = "columns", "分块对分块" = "blocks", "偏 Mantel（控制协变量）" = "partial")),
          when("input.mantel_scope === 'partial'",
            shiny::selectInput(ns("control_id"), "协变量矩阵", character()),
            shiny::helpText("协变量单独上传，采用欧氏距离。"))),
        when("input.task !== 'adaptive' && (input.task !== 'mantel' || input.mantel_scope === 'columns')",
          shiny::selectInput(ns("mantel_kind"), "特征距离计算",
            c("整块特征" = "block_vs_col", "逐个特征（欧氏距离）" = "col_vs_col"))),
        shiny::selectInput(ns("mantel_method"), "Mantel 相关系数", correlations),
        when("input.task === 'mantel' && input.mantel_scope === 'columns' && input.mantel_kind === 'col_vs_col'",
          shiny::selectInput(ns("mantel_alternative"), "备择假设",
            c("双侧" = "two.sided", "小于" = "less", "大于" = "greater"))),
        when("input.task !== 'adaptive' && (input.mantel_kind === 'block_vs_col' || (input.task === 'mantel' && input.mantel_scope !== 'columns'))",
          shiny::selectInput(ns("spec_dist_method"), "特征距离", c("bray", "euclidean", "manhattan", "jaccard")),
          shiny::selectInput(ns("env_dist_method"), "环境距离", c("euclidean", "manhattan", "bray", "jaccard"))),
        when("input.task !== 'adaptive'", field("mantel_permutations", "置换次数", 99, 1, 1)),
        when("input.task === 'adaptive'", shiny::helpText("自适应热图按列计算双侧 Mantel，固定 999 次置换。")),
        field("mantel_seed", "随机种子", 1115, 0, 1)
      ),
      when("input.task === 'standard'", shiny::checkboxInput(ns("spec_collapse"), "每个特征块合并为一个点", FALSE)),
      when("input.task !== 'mantel' && input.task !== 'triple'",
        shiny::checkboxInput(ns("drop_nonsig"), "图中仅保留 P ≤ 0.05 的连线", FALSE),
        shiny::checkboxInput(ns("draw_curves"), "使用弧形连线", FALSE)),
      run("standard", "run_environment", "绘制关联热图"),
      run("adaptive", "run_environment_manual", "绘制自适应热图"),
      run("module", "run_module_environment", "绘制模块热图"),
      run("triple", "run_environment_triple", "绘制三联图"),
      run("mantel", "run_mantel", "运行 Mantel 检验"),
      when("input.task !== 'triple' && (input.task !== 'mantel' || input.mantel_scope !== 'columns')",
        bslib::accordion(open = FALSE, bslib::accordion_panel("分块与配对",
          shiny::helpText("每行一个分块，用英文冒号和逗号分隔。可以填写变量名或序号，留空使用全部变量。"),
          shiny::textAreaInput(ns("env_blocks"), "环境分块", rows = 2, placeholder = "Climate: temperature,pH\nWater: moisture"),
          when("input.task !== 'module'",
            shiny::textAreaInput(ns("spec_blocks"), "特征分块", rows = 2, placeholder = "Early: OTU1,OTU2\nLate: OTU3,OTU4")),
          when("input.task === 'standard' || input.task === 'adaptive'",
            shiny::textAreaInput(ns("env_spec_pairs"), "只关联指定分块对", rows = 2, placeholder = "Climate,Early\nWater,Late"))
        ))),
      when("input.task !== 'triple' && input.task !== 'mantel'",
        bslib::accordion(open = FALSE,
          bslib::accordion_panel("热图布局",
            shiny::selectizeInput(ns("env_orientation"), "热图方位（每个环境块一个）",
              choices = c("右上" = "top_right", "右下" = "bottom_right", "左上" = "top_left", "左下" = "bottom_left"),
              multiple = TRUE, options = list(placeholder = "自动分配，最多四块")),
            field("env_distance", "热图间距", 3, min = NA),
            when("input.task !== 'module'",
              shiny::selectizeInput(ns("env_spec_layouts"), "特征块形状", multiple = TRUE, selected = "circle_outline",
                choices = c("圆形" = "circle_outline", "菱形" = "diamond_outline",
                            "矩形" = "rectangle_outline", "正方形" = "square_outline")),
              shiny::selectInput(ns("env_group_layout"), "特征块排列",
                c("circle", "row", "column", "square", "diamond", "triangle", "triangle_down", "snake", "arc")),
              when("input.task === 'standard'",
                field("env_group_angle", "旋转角度（°）", 0, NA, 15),
                when("input.env_group_layout === 'arc'", field("env_group_arc_angle", "圆弧角度（°）", 90, -359, 15, 359))),
              field("env_anchor_dist", "特征块间距", 6, 0.5),
              bslib::layout_columns(col_widths = c(6, 6), field("env_nrow", "行数", 1, 1, 1), field("env_ncol", "列数", "", 1, 1)),
              shiny::checkboxInput(ns("env_scale_networks"), "统一特征块尺寸", TRUE))
          ),
          bslib::accordion_panel("标签与线条",
            when("input.task !== 'module'", field("env_core_point_size", "特征点大小", 8.5, 0.5)),
            field("env_heatmap_label_size", "热图标签字号", 3.5, 0.5),
            field("env_label_angle", "列标签旋转（°）", 55, -90, 5, 90),
            field("env_heatmap_sig_size", "显著性标记大小", 5, 0.5),
            field("env_heatmap_point_size", "环境点大小", 5, 0.5),
            bslib::layout_columns(col_widths = c(6, 6),
              field("env_sig_line_width_min", "最小线宽", 0.5, 0.05, 0.05),
              field("env_sig_line_width_max", "最大线宽", 2, 0.05, 0.05)),
            shiny::textInput(ns("env_sig_line_color_low"), "连线低值颜色", "#fdbb84"),
            shiny::textInput(ns("env_sig_line_color_high"), "连线高值颜色", "#d7301f"),
            field("env_sig_line_alpha", "连线不透明度", 0.5, 0, 0.05, 1)
          )
        )),
      shiny::textOutput(ns("status"))
    ),
    when("!output.result_ready",
      ui_empty_state("grid-3x3", "按样本 ID 配对两张矩阵",
        "环境矩阵的样本可在行或列。选择分析类型后运行，查看关联热图、统计明细与分块汇总。",
        workbench_link("Data Hub", "导入数据"))),
    when("output.result_ready",
      shiny::uiOutput(ns("compare_metrics")),
      shiny::uiOutput(ns("insight")),
      bslib::navset_card_tab(
        id = ns("results"), full_screen = TRUE,
        bslib::nav_panel("关联图", value = "plot",
          shiny::div(style = "max-width:100%;overflow-x:auto",
            shiny::div(style = "min-width:745px", shiny::plotOutput(ns("plot"), height = "66vh")))),
        bslib::nav_panel("自适应热图", value = "adaptive",
          shiny::div(style = "max-width:100%;overflow-x:auto",
            shiny::div(style = "min-width:635px", shiny::plotOutput(ns("plot_adaptive"), height = "66vh")))),
        bslib::nav_panel("明细", value = "stats", DT::DTOutput(ns("stats"))),
        bslib::nav_panel("分块汇总", value = "summary", DT::DTOutput(ns("compare_links"))),
        bslib::nav_panel("报告", value = "report",
          shiny::helpText("汇总按原始 P ≤ 0.05 统计。明细另列全部返回检验的 BH 校正值 Pvalue_BH。"),
          DT::DTOutput(ns("report_presets"))),
        footer = workbench_link("Export", "导出图形与结果")
      )
    )
  )
}

mod_environment_links_server <- function(id, registry) {
  mod_compare_environment_server(id, registry, section = "environment")
}
