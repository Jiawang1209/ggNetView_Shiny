mod_rmt_builder_ui <- function(id) {
  ns <- shiny::NS(id)
  show_if <- function(condition, ...) shiny::conditionalPanel(condition, ..., ns = ns)
  bslib::layout_sidebar(
    fill = FALSE, fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 310, open = "always", title = "RMT 阈值扫描",
      shiny::selectInput(ns("source_id"), "特征矩阵", choices = character()),
      shiny::actionButton(ns("example"), "载入 RMT 示例矩阵"),
      shiny::selectInput(ns("method"), "推断方法", c("cor", "WGCNA", "SPARCC", "SpiecEasi")),
      shiny::selectInput(ns("transform_method"), "矩阵变换", builder_transforms()),
      show_if("['cor','WGCNA'].includes(input.method)",
              shiny::selectInput(ns("cor_method"), "相关系数", c("pearson", "spearman", "kendall"))),
      show_if("input.method === 'SpiecEasi'",
              shiny::selectInput(ns("spiec_method"), "SPIEC-EASI 模型", c("mb", "glasso"))),
      shiny::numericInput(ns("nr_thresholds"), "候选阈值数", 51, min = 2, step = 1),
      shiny::numericInput(ns("min_dim"), "最小有效维度", 40, min = 2, step = 1),
      shiny::tags$details(
        shiny::tags$summary("更多扫描参数"),
        shiny::selectInput(ns("unfold"), "特征值展开", c("gaussian", "spline")),
        show_if("input.unfold === 'gaussian'", shiny::selectInput(ns("bandwidth"), "核密度带宽", c("nrd0", "nrd"))),
        show_if("input.unfold === 'spline'", shiny::numericInput(ns("fit_points"), "样条拟合点数", 51, min = 3, step = 1)),
        shiny::checkboxInput(ns("custom_range"), "指定扫描区间", FALSE),
        show_if("input.custom_range",
                shiny::numericInput(ns("lower"), "下界", 0, min = 0, step = 0.01),
                shiny::numericInput(ns("upper"), "上界", 0.5, min = 0, step = 0.01)),
        shiny::numericInput(ns("spacing"), "最大特征值间距", 3, min = 0.01, step = 0.1),
        shiny::checkboxInput(ns("drop_zeros"), "去除全零行和列", TRUE),
        shiny::checkboxInput(ns("drop_outliers"), "剔除特征值离群点", TRUE),
        shiny::numericInput(ns("seed"), "随机种子", 1115, min = 0, step = 1)
      ),
      shiny::actionButton(ns("run_rmt"), "扫描阈值", class = "btn-primary w-100"),
      workbench_link("Data Hub", "导入矩阵")
    ),
    shiny::uiOutput(ns("result")),
    bslib::card(
      bslib::card_header("阈值评估"),
      shiny::uiOutput(ns("assessment")),
      show_if("output.scan_ready",
        shiny::selectInput(ns("metric"), "纵轴指标", c("综合评分" = "auto_score", "KS p 值" = "ks_p",
          "指数分布 KLD" = "kld_exp", "指数分布 SSE" = "sse_exp", "有效维度" = "eff_dim")),
        shiny::plotOutput(ns("scan_plot"), height = "245px"),
        shiny::tags$details(shiny::tags$summary("查看逐个阈值的指标"),
                             DT::DTOutput(ns("scores"))),
        shiny::downloadButton(ns("download_scores"), "下载完整评分表")
      ),
      shiny::textOutput(ns("status"))
    ),
    show_if("output.scan_ready",
      bslib::card(
        bslib::card_header("按扫描结果构网"),
        show_if("input.method !== 'SpiecEasi'",
          builder_fields(
            shiny::numericInput(ns("r_threshold"), "保留 |r| ≥（可修改）", 0.1, min = 0, max = 1, step = 0.001),
            shiny::numericInput(ns("p_threshold"), "保留 p <", 1, min = 0, max = 1, step = 0.01),
            shiny::selectInput(ns("proc"), "多重检验校正", c("none", "BH", "holm", "hochberg", "hommel", "bonferroni", "BY", "fdr")),
            show_if("input.method === 'SPARCC'", shiny::numericInput(ns("sparcc_R"), "重采样次数", 20, min = 1, step = 1))
          )
        ),
        show_if("input.method === 'SpiecEasi'",
          shiny::p("SPIEC-EASI 通过 StARS 选边，RMT 扫描仅作参考，构网不使用相关性或显著性阈值。")),
        builder_fields(
          shiny::selectInput(ns("module_method"), "模块识别算法", builder_modules()),
          shiny::textInput(ns("graph_name"), "网络名称", value = "rmt_network_graph")
        ),
        shiny::actionButton(ns("build"), "构建网络", class = "btn-primary")
      )
    )
  )
}

rmt_builder_params <- function(method = "cor", cor_method = "pearson", proc = "none",
                               r_threshold = 0.1, p_threshold = 1, module_method = "Fast_greedy",
                               transform_method = "none", spiec_method = "mb", sparcc_R = 20) {
  graph_builder_params("matrix", method, cor_method, proc, r_threshold, p_threshold,
                       module_method, transform_method, spiec_method = spiec_method, sparcc_R = sparcc_R)
}

rmt_scan_params <- function(input) {
  params <- list(
    transfrom.method = input$transform_method, method = input$method,
    nr_thresholds = builder_number(input$nr_thresholds, "候选阈值数", 2, integer = TRUE),
    min.mat.dim = builder_number(input$min_dim, "最小有效维度", 2, integer = TRUE),
    unfold.method = input$unfold,
    discard.outliers = isTRUE(input$drop_outliers), discard.zeros = isTRUE(input$drop_zeros),
    max.ev.spacing = builder_number(input$spacing, "特征值间距", 0.01),
    seed = builder_number(input$seed, "随机种子", integer = TRUE), verbose = FALSE
  )
  if (input$method %in% c("WGCNA", "cor")) params$cor.method <- input$cor_method
  if (input$method == "SpiecEasi") params$SpiecEasi.method <- input$spiec_method
  if (input$unfold == "gaussian") params$bandwidth <- input$bandwidth
  if (input$unfold == "spline") params$nr.fit.points <- builder_number(input$fit_points, "拟合点数", 3, integer = TRUE)
  if (isTRUE(input$custom_range)) {
    params$interval <- c(builder_number(input$lower, "区间下界"), builder_number(input$upper, "区间上界"))
    if (diff(params$interval) <= 0) stop("扫描区间上界须大于下界。", call. = FALSE)
  }
  params
}

# Use the row selected by ggNetView. Recomputing which.max() can differ from
# the package's tie resolution for thresholds less than 1e-8 apart.
rmt_recommended_row <- function(value) {
  scores <- value$scores
  chosen <- value$chosen_threshold
  if (!is.numeric(chosen) || length(chosen) != 1L || !is.finite(chosen) ||
      !is.data.frame(scores) || !all(c("threshold", "auto_score", "eff_dim") %in% names(scores))) {
    return(NULL)
  }
  i <- match(chosen, scores$threshold)
  if (is.na(i) || !is.finite(scores$auto_score[i]) || !is.finite(scores$eff_dim[i])) return(NULL)
  i
}

rmt_interpretation <- function(value, source, method, cor_method) {
  association <- if (method %in% c("cor", "WGCNA")) paste(method, cor_method) else method
  context <- paste(source, association, sep = " · ")
  i <- rmt_recommended_row(value)
  if (is.null(i)) {
    return(list(title = "暂无推荐阈值", context = context,
      lead = "本次没有可核对的推荐点。请检查特征是否恒定、扫描区间和最小有效维度。"))
  }
  scores <- value$scores
  n <- nrow(scores)
  params <- value$meta$params
  fmt <- function(x) sprintf("%.6g", x)
  chosen <- fmt(value$chosen_threshold)
  position <- if (n == 1L) "唯一评分点" else if (i == 1L) "下边界" else if (i == n) "上边界" else sprintf("第 %d 个评分点", i)
  top <- max(scores$auto_score, na.rm = TRUE)
  rank <- if (n == 1L || scores$auto_score[i] < top) "" else if (sum(scores$auto_score == top, na.rm = TRUE) > 1L) {
    "，与其他候选点并列最高"
  } else "，为本次最高"
  lead <- sprintf("推荐阈值 %s，综合评分 %s%s。该点的有效维度为 %d。", chosen,
                  insight_num(scores$auto_score[i]), rank, scores$eff_dim[i])
  span <- sprintf("实际评分 %d 个点，范围 %s 至 %s。推荐值位于%s。", n,
                  fmt(scores$threshold[1L]), fmt(scores$threshold[n]), position)
  adjacent <- c(i - 1L, i + 1L)
  adjacent <- adjacent[adjacent > 0L & adjacent <= n]
  contrast <- if (!length(adjacent)) "没有相邻评分点，无法比较改变阈值后的结果。" else {
    paste(sprintf("%s 时评分 %s，维度 %d。", fmt(scores$threshold[adjacent]),
                  insight_num(scores$auto_score[adjacent]), scores$eff_dim[adjacent]), collapse = "")
  }
  details <- c("扫描位置" = span, "相邻阈值" = contrast)
  if (isTRUE(n < params$nr_thresholds)) {
    details["提前结束"] <- sprintf("计划 %d 个点。下一点的有效维度低于下限 %d，未纳入评分。",
                                  params$nr_thresholds, params$min.mat.dim)
  }
  note <- if (method == "SpiecEasi") {
    "SPIEC-EASI 由 StARS 选边，此处的阈值仅供比较。"
  } else {
    "虚线标记推荐值。综合评分偏向较高的 KS p 值和有效维度、较低的指数拟合误差与短间距占比。构网时还会筛选 p 值。"
  }
  if (isTRUE(value$meta$N < 100)) note <- paste("特征少于 100 个，RMT 统计量可能不稳定。", note)
  list(title = "如何选择构网阈值", lead = lead, details = details, note = note, context = context)
}

mod_rmt_builder_server <- function(id, registry) {
  shiny::moduleServer(id, function(input, output, session) {
    status <- shiny::reactiveVal("")
    scan <- shiny::reactiveVal(NULL)
    scan_failed <- shiny::reactiveVal(FALSE)
    last_id <- shiny::reactiveVal(NULL)
    example_id <- shiny::reactiveVal(NULL)
    shiny::observe({
      choices <- registry_choices(registry, type = "matrix")
      preferred <- shiny::isolate(input$source_id)
      if (length(example_id()) && example_id() %in% choices) preferred <- example_id()
      if (!length(preferred) || !preferred %in% choices) {
        preferred <- head(unname(choices[grepl("rmt", names(choices), ignore.case = TRUE)]), 1L)
        if (!length(preferred)) preferred <- head(unname(choices), 1L)
      }
      shiny::updateSelectInput(session, "source_id", choices = choices, selected = preferred)
    })
    shiny::observeEvent(input$source_id, {
      example_id(NULL)
      status("")
    })
    shiny::observeEvent(input$example, {
      path <- gallery_example_paths()$rmt_matrix
      mat <- as.matrix(read_user_table(path, requested_type = "matrix"))
      item <- registry_add(registry, unique_registry_name(registry, "rmt_matrix"), "matrix", mat, source = basename(path))
      example_id(item$id)
      notify("已载入 120 个特征、30 个样本的示例矩阵。")
    })
    selected <- shiny::reactive({
      if (!isTRUE(nzchar(input$source_id))) return(NULL)
      registry_get(registry, input$source_id)
    })
    scan_settings <- shiny::reactive({
      list(source_id = input$source_id, source_time = selected()$created_at,
           params = tryCatch(rmt_scan_params(input), error = function(e) NULL))
    })
    previous_settings <- NULL
    shiny::observeEvent(scan_settings(), {
      if (identical(previous_settings, scan_settings())) return()
      previous_settings <<- scan_settings()
      scan_failed(FALSE)
      status("")
      last_id(NULL)
    }, priority = 50)
    shiny::observeEvent(list(input$r_threshold, input$p_threshold, input$proc,
                             input$module_method, input$sparcc_R), {
      last_id(NULL)
    }, priority = 50)
    current_scan <- shiny::reactive({
      item <- scan()
      if (is.null(item) || !identical(item$settings, scan_settings())) return(NULL)
      saved <- registry_get(registry, item$id)
      if (!identical(saved$created_at, item$time)) return(NULL)
      saved$data
    })
    output$scan_ready <- shiny::reactive(!is.null(current_scan()))
    shiny::outputOptions(output, "scan_ready", suspendWhenHidden = FALSE)
    output$status <- shiny::renderText(status())
    output$assessment <- shiny::renderUI({
      source <- selected()
      if (is.null(source)) {
        return(ui_empty_state("graph-up", "请选择矩阵或载入示例", "RMT 比较不同候选阈值下的特征值间距，按综合评分推荐构网阈值。"))
      }
      value <- current_scan()
      if (is.null(value)) {
        if (scan_failed()) {
          return(do.call(analysis_insight, rmt_interpretation(NULL, source$name, input$method, input$cor_method)))
        }
        return(shiny::tagList(
          shiny::tags$strong(sprintf("%s · %d 个特征 × %d 个样本", source$name, nrow(source$data), ncol(source$data))),
          shiny::p(if (is.null(scan())) "运行扫描后可查看综合评分、拟合指标和推荐阈值。" else "输入或扫描参数已变化，请重新扫描后再构网。"),
          if (isTRUE(nrow(source$data) < input$min_dim)) shiny::p(class = "text-warning-emphasis", "特征数少于最小有效维度，请更换矩阵或调整扫描参数。")
        ))
      }
      do.call(analysis_insight, rmt_interpretation(value, source$name, input$method, input$cor_method))
    })
    score_chart <- shiny::reactive(rmt_score_plot(shiny::req(current_scan())))
    output$scan_plot <- shiny::renderPlot({
      value <- shiny::req(current_scan())
      y <- value$scores[[input$metric]]
      shiny::validate(shiny::need(any(is.finite(y)), "当前指标没有可用值，请选择其他指标。"))
      if (identical(input$metric, "auto_score")) score_chart() else rmt_score_plot(value, input$metric)
    }, res = 110)
    output$scores <- DT::renderDT(dt_table(shiny::req(current_scan())$scores, digits = 5))
    output$download_scores <- shiny::downloadHandler(
      filename = function() paste0(selected()$name, "_RMT.csv"),
      content = function(file) utils::write.csv(shiny::req(current_scan())$scores, file, row.names = FALSE)
    )
    output$result <- shiny::renderUI({
      if (is.null(last_id()) || is.null(current_scan())) return(NULL)
      builder_result_card(registry_get(registry, last_id()))
    })
    report_error <- function(e) {
      status(conditionMessage(e))
      notify(conditionMessage(e), "error")
    }
    shiny::observeEvent(input$run_rmt, {
      source <- selected()
      if (is.null(source)) return(notify("请先选择特征矩阵。", "warning"))
      status("")
      last_id(NULL)
      scan(NULL)
      scan_failed(FALSE)
      tryCatch({
        params <- rmt_scan_params(input)
        if (nrow(source$data) < params$min.mat.dim) stop("最小有效维度不能超过矩阵特征数。", call. = FALSE)
        result <- with_task_feedback(session, "RMT 阈值扫描", session$ns("run_rmt"),
                                     safe_rmt_threshold(source$data, params))
        if (!result$ok) stop(paste(result$message, result$trace), call. = FALSE)
        if (is.null(rmt_recommended_row(result$value))) stop("评分表中没有可用于构网的推荐阈值。", call. = FALSE)
        item <- registry_add(registry, unique_registry_name(registry, paste0(source$name, "_rmt")),
                             "result", result$value, source = source$id, params = params)
        scan(list(id = item$id, settings = scan_settings(), time = item$created_at))
        analysis_record(registry, kind = "rmt", title = "RMT 阈值扫描", inputs = source$id,
          outputs = c(scan_result = item$id), params = params,
          method = sprintf("使用 ggNetView_RMT() 对 %s 关联矩阵进行随机矩阵理论扫描，按综合评分推荐阈值。",
                           paste(c(params$method, params$cor.method, params$SpiecEasi.method), collapse = " / ")),
          insights = list(rmt_interpretation(result$value, source$name, input$method, input$cor_method)),
          tables = list("候选阈值评分" = result$value$scores), plots = list("RMT 综合评分" = score_chart()))
        shiny::updateNumericInput(session, "r_threshold", value = result$value$chosen_threshold)
        notify(sprintf("扫描完成，推荐阈值 %.6g。", result$value$chosen_threshold))
      }, error = function(e) {
        scan_failed(TRUE)
        report_error(e)
      })
    })
    shiny::observeEvent(input$build, {
      if (is.null(current_scan())) return(notify("输入或参数已变化，请重新扫描。", "warning"))
      source <- selected()
      status("")
      last_id(NULL)
      tryCatch({
        params <- rmt_builder_params(input$method, input$cor_method, input$proc, input$r_threshold,
          input$p_threshold, input$module_method, input$transform_method, input$spiec_method, input$sparcc_R)
        params$seed <- input$seed
        result <- with_task_feedback(session, "RMT 构网", session$ns("build"),
                                     safe_graph_builder("matrix_rmt", list(matrix = source$data), params))
        if (!result$ok) stop(paste(result$message, result$trace), call. = FALSE)
        item <- registry_add(registry,
          unique_registry_name(registry, normalize_object_name(input$graph_name, "rmt_network_graph")),
          "graph", result$value, source = source$id,
          params = graph_builder_registry_params("matrix_rmt", params, source$id))
        builder_record(registry, item, params, scan_id = scan()$id)
        last_id(item$id)
        notify(paste("已构建网络", item$name))
      }, error = report_error)
    })
  })
}
