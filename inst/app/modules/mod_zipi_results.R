mod_zipi_results_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      title = "节点角色", width = 330, open = list(desktop = "open", mobile = "always"),
      shiny::selectInput(ns("graph_id"), "网络对象", choices = character()),
      shiny::selectInput(ns("module_col"), "模块属性", choices = character()),
      shiny::div(class = "zipi-control-grid",
        shiny::numericInput(ns("zi_threshold"), "Zi 阈值", 2.5, step = 0.1),
        shiny::numericInput(ns("pi_threshold"), "Pi 阈值", 0.62, min = 0, max = 1, step = 0.01)
      ),
      shiny::helpText("Zi 衡量节点在模块内的连接程度，Pi 衡量连接在不同模块间的分散程度。等于阈值时归入较高的一侧。"),
      bslib::accordion(open = FALSE, bslib::accordion_panel(
        "象限图样式",
        shiny::selectInput(ns("palette"), "配色", c("ggNetView" = "default", "蓝绿与橙红" = "contrast")),
        shiny::numericInput(ns("label_size"), "象限标签大小", 4, min = 1, max = 12, step = 0.5),
        shiny::sliderInput(ns("bg_alpha"), "背景不透明度", min = 0, max = 1, value = 0.25, step = 0.05)
      )),
      shiny::uiOutput(ns("cost")),
      shiny::actionButton(ns("calculate_zipi"), "计算 Zi-Pi", class = "btn-primary w-100"),
      shiny::textOutput(ns("status"))
    ),
    shiny::uiOutput(ns("placeholder")),
    shiny::conditionalPanel("output.ready", ns = ns,
      shiny::uiOutput(ns("role_counts")),
      shiny::uiOutput(ns("role_insight")),
      bslib::navset_card_tab(
        id = ns("results"), full_screen = TRUE,
        bslib::nav_panel("角色分布", value = "chart",
          shiny::plotOutput(ns("zipi_plot"), height = "480px"),
          shiny::div(shiny::downloadButton(ns("download_zipi_png"), "下载 PNG"),
                     shiny::downloadButton(ns("download_zipi_pdf"), "下载 PDF"))),
        bslib::nav_panel("节点明细", value = "table",
          DT::DTOutput(ns("zipi")),
          shiny::div(shiny::downloadButton(ns("download_zipi"), "下载 CSV")))
      )
    )
  )
}

# Use the package's classifications, not rounded display values. The
# denominator excludes nodes without both scores and a recognized role.
zipi_insight_data <- function(tb, params, network, directed = FALSE, module = tb[[params$module_col]]) {
  roles <- c("Peripherals" = "外围节点", "Connectors" = "连接者",
             "Module hubs" = "模块枢纽", "Network hubs" = "网络枢纽")
  zi <- tb$within_module_connectivities
  pi <- tb$among_module_connectivities
  type <- as.character(tb$type)
  valid <- is.finite(zi) & is.finite(pi) & type %in% names(roles)
  n <- sum(valid)
  context <- sprintf("%s · %s · Zi ≥ %s，Pi ≥ %s", network, params$module_col,
                     params$zi_threshold, params$pi_threshold)
  if (!n) return(list(title = "节点角色", context = context,
    lead = sprintf("%d 个节点均缺少有效分类，无法比较角色与得分。", nrow(tb))))

  module <- as.character(module)
  candidates <- valid & type != "Peripherals"
  lead <- sprintf("%d 个已分类节点中，%d 个达到至少一项阈值（%s）",
                  n, sum(candidates), insight_pct(sum(candidates) / n))
  if (any(candidates)) {
    lead <- paste0(lead, "，分布在 ", length(unique(module[candidates])), " 个模块")
  }
  lead <- paste0(lead, "。", if (n < nrow(tb)) sprintf("另有 %d 个节点未纳入统计。", nrow(tb) - n))

  peak <- function(x, key, threshold) {
    score <- max(x[valid])
    idx <- which(valid & x == score)
    shown <- head(idx, 2L)
    labels <- sprintf("%s（模块 %s，%s）", tb$name[shown], module[shown], roles[type[shown]])
    best <- if (length(idx) == n && n > 1L) {
      sprintf("全部 %d 个节点的 %s 均为 %s", n, key, insight_num(score))
    } else {
      sprintf("%s%s最高，%s = %s", paste(labels, collapse = "、"),
              if (length(idx) > 2L) sprintf("等 %d 个节点并列", length(idx)) else
                if (length(idx) == 2L) "并列" else "", key, insight_num(score, 4L))
    }
    paste0(best, if (score < threshold) "，未达到阈值。" else "。")
  }
  details <- c("模块内连接" = peak(zi, "Zi", params$zi_threshold),
               "跨模块分布" = peak(pi, "Pi", params$pi_threshold))
  if (any(candidates)) {
    group <- if (any(valid & type == "Network hubs")) valid & type == "Network hubs" else candidates
    what <- if (all(type[group] == "Network hubs")) "双项达标" else "达标节点"
    details[what] <- paste0(paste(head(tb$name[group], 5L), collapse = "、"),
      if (sum(group) > 5L) sprintf("等 %d 个节点（按表中顺序）", sum(group)),
      if (length(unique(type[group])) == 1L) paste0(if (sum(group) > 1L) "，均为" else "，为", roles[type[group][1L]]), "。")
  }
  list(title = "节点角色与候选节点", context = context, lead = lead, details = details,
       note = paste0(if (directed) "有向网络按出边统计。" else "",
                     "按非零连接计数，角色只描述当前分组下的网络位置。"))
}

mod_zipi_results_server <- function(id, registry) {
  shiny::moduleServer(id, function(input, output, session) {
    zipi_table <- shiny::reactiveVal(data.frame())
    zipi_plot <- shiny::reactiveVal(NULL)
    reading <- shiny::reactiveVal(NULL)
    status <- shiny::reactiveVal("")
    analysis_selectors(input, session, registry, list(graph = "graph_id"))

    shiny::observeEvent(input$graph_id, {
      item <- analysis_item(registry, input$graph_id)
      fields <- if (is.null(item)) character() else igraph::vertex_attr_names(item$data)
      defaults <- intersect(c("Modularity", "modularity3", "modularity2", "modularity", "module"), fields)
      shiny::updateSelectInput(session, "module_col", choices = c("请选择模块属性" = "", union(defaults, fields)),
                               selected = if (length(defaults)) defaults[[1]] else "")
      zipi_table(data.frame())
      zipi_plot(NULL)
      reading(NULL)
      status("")
    }, ignoreNULL = FALSE, priority = 10)
    output$cost <- shiny::renderUI({
      item <- analysis_item(registry, input$graph_id)
      if (!is.null(item)) analysis_dense_note(igraph::vcount(item$data))
    })

    shiny::observeEvent(input$calculate_zipi, {
      reading(NULL)
      zipi_table(data.frame())
      zipi_plot(NULL)
      status("")
      graph_item <- analysis_item(registry, input$graph_id)
      if (is.null(graph_item)) return(notify("请先选择网络。", type = "warning"))
      if (!shiny::isTruthy(input$module_col)) return(notify("请选择用于分组的模块属性。", type = "warning"))
      params <- list(
        zi_threshold = input$zi_threshold, pi_threshold = input$pi_threshold,
        module_col = input$module_col, label_size = input$label_size %||% 4,
        bg_alpha = input$bg_alpha %||% 0.25,
        point_colors = if (identical(input$palette, "contrast")) c("#0072B2", "#009E73", "#D55E00", "#E69F00")
      )
      result <- with_task_feedback(session, "Zi-Pi", session$ns("calculate_zipi"),
                                   do.call(safe_zipi, c(list(graph = graph_item$data), params)))
      if (!result$ok) {
        return(analysis_error(status, result))
      }

      table <- result$value
      zipi_table(table)
      zipi_plot(result$plot)
      # ggnetview_zipi preserves input order but overwrites a field named
      # "type". Read the grouping from the original graph even in that case.
      reading(zipi_insight_data(table, params, graph_item$name, igraph::is_directed(graph_item$data),
                                igraph::vertex_attr(graph_item$data, params$module_col)))
      base <- unique_registry_name(registry, paste0(graph_item$name, "_zipi"))
      saved <- registry_add(registry, base, "result", table, source = graph_item$id, params = c(list(metric = "zipi"), params))
      outputs <- c(zipi = saved$id)
      plots <- list()
      if (!is.null(result$plot)) {
        added <- registry_add(registry, unique_registry_name(registry, paste0(base, "_plot")), "plot",
                     result$plot, source = graph_item$id, params = c(list(metric = "zipi_plot"), params))
        outputs["plot"] <- added$id
        plots[["Zi-Pi 角色分布"]] <- result$plot
      }
      method <- sprintf("按 %s 分组，计算模块内连接标准分 Zi 和参与系数 Pi，以 Zi ≥ %s、Pi ≥ %s 划分四类节点。",
                        params$module_col, params$zi_threshold, params$pi_threshold)
      shown <- data.frame(节点 = table$name, 模块 = igraph::vertex_attr(graph_item$data, params$module_col),
                          角色 = table$type, Zi = table$within_module_connectivities,
                          Pi = table$among_module_connectivities)
      analysis_record(registry, "zipi", "Zi-Pi 节点角色", graph_item$id, outputs, params, method,
                      insights = list(reading()), tables = list("节点角色与得分" = shown), plots = plots)
      status(sprintf("已保存 %s · Zi ≥ %s，Pi ≥ %s", base, params$zi_threshold, params$pi_threshold))
      bslib::nav_select("results", "chart", session = session)
    })

    output$ready <- function(...) nrow(zipi_table()) > 0
    output$role_insight <- shiny::renderUI({
      if (!is.null(reading())) do.call(analysis_insight, reading())
    })
    shiny::outputOptions(output, "ready", suspendWhenHidden = FALSE)
    output$placeholder <- shiny::renderUI({
      if (!shiny::isTruthy(input$graph_id)) return(analysis_graph_prompt())
      if (!nrow(zipi_table())) ui_empty_state(icon = "bullseye", title = "识别网络中的四类节点",
        hint = "选择模块属性并计算 Zi-Pi，查看外围节点、连接者、模块枢纽和网络枢纽。")
    })
    output$role_counts <- shiny::renderUI({
      roles <- shiny::req(zipi_table()$type)
      count <- function(role) sum(roles == role, na.rm = TRUE)
      analysis_summary(
        ggnv_value_box("外围节点", count("Peripherals"), icon = "circle"),
        ggnv_value_box("连接者", count("Connectors"), icon = "share"),
        ggnv_value_box("模块枢纽", count("Module hubs"), icon = "diagram-3"),
        ggnv_value_box("网络枢纽", count("Network hubs"), icon = "bullseye")
      )
    })
    output$zipi_plot <- shiny::renderPlot({
      plot <- shiny::req(zipi_plot())
      width <- session$clientData[[paste0("output_", session$ns("zipi_plot"), "_width")]] %||% Inf
      # Keep quadrant names in the legend on narrow phones. Fixed-size
      # annotations otherwise cross the Pi divider. Downloads retain them.
      if (width < 450) {
        plot$layers <- Filter(function(layer) !inherits(layer$geom, "GeomText"), plot$layers)
      }
      if (width < 660) {
        plot <- plot + ggplot2::theme(legend.position = "bottom") +
          ggplot2::guides(colour = ggplot2::guide_legend(nrow = 2, title = NULL))
      }
      plot
    })
    output$zipi <- DT::renderDT({
      tb <- zipi_table()
      shiny::req(nrow(tb) > 0)
      first <- c("name", "type", "within_module_connectivities", "among_module_connectivities")
      tb <- tb[union(intersect(first, names(tb)), names(tb))]
      names(tb)[match(first[3:4], names(tb))] <- c("Zi", "Pi")
      dt_table(tb)
    })
    output$status <- shiny::renderText(status())
    output$download_zipi <- shiny::downloadHandler("ggnetview_zipi.csv", function(file) write_registry_table(zipi_table(), file))
    output$download_zipi_png <- shiny::downloadHandler("ggnetview_zipi.png", function(file) write_plot_png(shiny::req(zipi_plot()), file))
    output$download_zipi_pdf <- shiny::downloadHandler("ggnetview_zipi.pdf", function(file) write_plot_pdf(shiny::req(zipi_plot()), file))
  })
}
