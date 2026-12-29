analysis_export_panel <- function(ns) {
  shiny::tags$section(class = "wb-card report-export",
    shiny::div(class = "report-head",
      shiny::tags$h2(wb_icon("file"), "分析报告与复现"),
      shiny::textOutput(ns("report_count"), inline = TRUE)),
    shiny::uiOutput(ns("report_actions")),
    shiny::conditionalPanel("output.has_runs", ns = ns,
      shiny::tags$details(class = "report-details",
        shiny::tags$summary("查看收录步骤与报告设置"),
        shiny::div(class = "report-fields",
          shiny::textInput(ns("report_title"), "Word 报告标题", "网络分析报告", width = "100%"),
          shiny::selectInput(ns("report_layout"), "报告编排",
            choices = c("专题精排" = "thematic", "按运行顺序" = "chronological"),
            selected = "thematic", width = "100%"),
          shiny::selectInput(ns("table_rows"), "每张表最多展示", choices = stats::setNames(
            c(5, 10, 25, 50, 100), paste0(c(5, 10, 25, 50, 100), " 行")), selected = 10, width = "100%")),
        shiny::uiOutput(ns("report_steps")))),
    shiny::div(class = "report-network",
      shiny::selectInput(ns("report_graph"), "保存网络对象 graph_obj", choices = character(), width = "100%"),
      shiny::downloadButton(ns("download_graph_obj"), "graph_obj.rds"),
      shiny::tags$code('graph_obj <- readRDS("graph_obj.rds")'))
  )
}

analysis_export_server <- function(input, output, session, registry) {
  ns <- session$ns
  shiny::observe({
    items <- rev(Filter(function(x) x$type == "graph", registry$items))
    choices <- vapply(items, `[[`, "", "id")
    names(choices) <- vapply(items, function(x) sprintf("%s · %d 节点 / %d 边", x$name,
      x$summary$nodes, x$summary$edges), "")
    selected <- common_graph_selection(registry, choices, shiny::isolate(input$report_graph))
    shiny::updateSelectInput(session, "report_graph", choices = choices, selected = selected)
  })
  output$has_runs <- function() length(registry$runs) > 0L
  shiny::outputOptions(output, "has_runs", suspendWhenHidden = FALSE)
  output$report_count <- shiny::renderText({
    runs <- registry$runs
    if (!length(runs)) return("等待首次分析")
    count <- function(field) sum(vapply(runs, function(x) length(x[[field]]), integer(1)))
    sprintf("本次会话　%d 步 · %d 张图 · %d 张表", length(runs), count("plots"), count("tables"))
  })
  output$report_actions <- shiny::renderUI({
    if (!length(registry$runs)) return(shiny::p(
      "完成构网、保存绘图或运行分析后，可一键导出 Word 报告、R 代码和完整结果。现在可以直接下载下方网络。"))
    # Avoid loading Word and its dependencies when the app starts.
    required <- c("officer", "flextable", "ragg", "zip")
    missing <- required[!vapply(required, function(x) nzchar(system.file(package = x)), logical(1))]
    word <- !length(setdiff(missing, "zip"))
    shiny::tagList(
      shiny::p("默认按专题编排，汇总主要发现并对照同一网络的多项结果。可在报告设置中切换为按运行顺序。Word 正文与表格均可编辑。"),
      shiny::div(class = "ggnv-export-buttons",
        if (word) shiny::downloadButton(ns("download_report"), "一键生成 Word 报告", class = "btn-primary"),
        if (!length(missing)) shiny::downloadButton(ns("download_bundle"), "全部打包 ZIP"),
        if (!"zip" %in% missing) shiny::downloadButton(ns("download_code"), "R 代码与输入 ZIP"),
        shiny::downloadButton(ns("download_results"), "完整结果 RDS")),
      if (length(missing)) shiny::p("部分导出功能需要安装 R 包 ", paste(missing, collapse = "、")),
      shiny::tags$small("ZIP 和完整结果 RDS 包含分析输入、数据名称和所选网络。分享前请检查数据。"))
  })
  output$report_steps <- shiny::renderUI({
    # Build only the outline here. Inspect graphs and prepare figures on download.
    runs <- registry$runs
    thematic <- !identical(input$report_layout, "chronological")
    shiny::tagList(
      if (thematic) {
        topics <- report_chapters(analysis_snapshot(registry)$runs)
        sections <- report_series(topics)
        shiny::tags$ol(lapply(names(sections), function(label) {
          titles <- vapply(topics[sections[[label]]], `[[`, "", "title")
          shiny::tags$li(shiny::strong(label), shiny::span(paste(titles, collapse = "、")))
        }))
      } else shiny::tags$ol(lapply(runs, function(run) {
        shiny::tags$li(shiny::strong(report_step_title(run)), shiny::span(run$method))
      })),
      shiny::tags$small(if (thematic) "精排版选取关键指标和代表性结果，保留原步骤编号。"
        else "按原步骤列出参数和解读，逐表展示前 6 列。",
        "仅收录本次会话中成功运行的步骤。完整结果请下载 RDS。"))
  })
  download <- function(name, mime, label, write) {
    shiny::downloadHandler(filename = function() name, contentType = mime, content = function(path) {
      tryCatch(shiny::withProgress(message = label, value = 0.25, {
        id <- input$report_graph
        if (!length(id) || !nzchar(id)) id <- registry$active_graph
        if (identical(name, "graph_obj.rds")) {
          graph <- registry_get(registry, id)
          shiny::req(identical(graph$type, "graph"))
          saveRDS(graph$data, path)
        } else {
          snapshot <- analysis_snapshot(registry, id)
          shiny::req(length(snapshot$runs))
          write(snapshot, path)
        }
        shiny::setProgress(1)
      }), error = function(e) {
        notify(paste("导出失败。", conditionMessage(e)), type = "error")
        stop(e)
      })
    })
  }
  output$download_graph_obj <- download("graph_obj.rds", "application/octet-stream", "正在保存网络", NULL)
  output$download_report <- download("analysis_report.docx",
    "application/vnd.openxmlformats-officedocument.wordprocessingml.document", "正在生成 Word 报告",
    function(x, path) write_analysis_word(x, path, input$report_title, input$table_rows, input$report_layout))
  output$download_bundle <- download("ggNetView_analysis.zip", "application/zip", "正在打包报告、代码与结果",
    function(x, path) write_analysis_bundle(x, path, TRUE, input$report_title, input$table_rows, input$report_layout))
  output$download_code <- download("ggNetView_code.zip", "application/zip", "正在打包 R 代码与输入",
    function(x, path) write_analysis_bundle(x, path))
  output$download_results <- download("analysis_results.rds", "application/octet-stream", "正在保存完整结果",
    function(x, path) saveRDS(analysis_results(x), path))
}

mod_export_center_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(analysis_export_panel(ns),
  bslib::layout_sidebar(fill = FALSE, fillable = FALSE,
    sidebar = bslib::sidebar(width = 320, open = "always", title = "选择导出对象",
      shiny::selectInput(ns("object_id"), "工作区对象", choices = character()),
      shiny::uiOutput(ns("object_downloads")), shiny::uiOutput(ns("type_downloads")),
      shiny::tags$hr(), workflow_download_controls(ns),
      shiny::helpText("工作流 JSON 包含参数和可恢复的小型对象快照。请另存原始数据和重要结果，单项快照上限为 2 MiB。")
    ),
    bslib::navset_card_tab(
      bslib::nav_panel("对象详情",
        shiny::tableOutput(ns("object_summary")),
        shiny::uiOutput(ns("preview_ui")),
        bslib::accordion(open = FALSE, bslib::accordion_panel("参数 JSON", shiny::verbatimTextOutput(ns("params"))))
      ),
      bslib::nav_panel("恢复与重跑",
        shiny::helpText("仅导入自己保存或来自可信来源的工作流。快照含序列化的 R 对象，点击恢复后读取。"),
        shiny::fileInput(ns("workflow_manifest"), "工作流 JSON", accept = c(".json","application/json"),
                         buttonLabel = "选择文件", placeholder = "未选择文件"),
        shiny::selectInput(ns("restore_conflict"), "遇到相同编号时",
          choices = c("分配新编号" = "rename", "跳过已存在对象" = "skip", "替换已有对象" = "replace")),
        shiny::checkboxGroupInput(ns("replay_steps"), "需要重新运行的步骤", choices = character()),
        shiny::actionButton(ns("run_replay_recipes"), "恢复快照并运行所选步骤", class = "btn-primary"),
        shiny::verbatimTextOutput(ns("replay_status")),
        shiny::tableOutput(ns("restore_plan")), shiny::tableOutput(ns("replay_plan"))
      )
    )
  ))
}

safe_download_base <- function(item) {
  name <- item$name
  if (is.null(name) || !nzchar(trimws(name))) {
    name <- item$id
  }
  name <- gsub("[^[:alnum:]._-]+", "_", name)
  name <- gsub("_+", "_", name)
  name <- gsub("^_+|_+$", "", name)
  if (!nzchar(name)) {
    name <- item$id
  }
  name
}

export_control_section <- function(title, ...) {
  controls <- list(...)
  controls <- controls[!vapply(controls, is.null, logical(1))]
  if (!length(controls)) {
    return(NULL)
  }

  shiny::tagList(
    shiny::tags$div(
      class = "ggnv-export-section",
      shiny::tags$h5(title),
      shiny::tags$div(
        class = "ggnv-export-buttons",
        controls
      )
    )
  )
}

object_download_controls <- function(ns = identity, tabular = TRUE) {
  export_control_section(
    "当前对象",
    shiny::downloadButton(ns("download_rds"), "对象 RDS"),
    if (tabular) shiny::downloadButton(ns("download_csv"), "表格 CSV"),
    shiny::downloadButton(ns("download_params"), "参数 JSON")
  )
}

workflow_download_controls <- function(ns = identity) {
  export_control_section(
    "会话与工作流",
    shiny::downloadButton(ns("download_manifest"), "对象清单 CSV"),
    shiny::downloadButton(ns("download_workflow_manifest"), "工作流 JSON")
  )
}

registry_manifest <- function(registry) {
  items <- shiny::isolate(registry$items)
  if (!length(items)) {
    return(data.frame(
      id = character(),
      name = character(),
      type = character(),
      source = character(),
      created_at = as.POSIXct(character()),
      stringsAsFactors = FALSE
    ))
  }

  do.call(rbind, lapply(items, function(item) {
    source <- item$source
    if (is.null(source)) {
      source <- ""
    }

    data.frame(
      id = item$id,
      name = item$name,
      type = item$type,
      source = source,
      created_at = item$created_at,
      stringsAsFactors = FALSE
    )
  }))
}

is_plot_item <- function(item) {
  !is.null(item) && identical(item$type, "plot")
}

plot_download_controls <- function(item, ns = identity) {
  if (!is_plot_item(item)) {
    return(NULL)
  }

  shiny::tagList(
    shiny::downloadButton(ns("download_png"), "PNG"),
    shiny::downloadButton(ns("download_pdf"), "PDF")
  )
}

type_download_controls <- function(item, ns = identity) {
  if (is.null(item)) {
    return(NULL)
  }

  formats <- export_formats_for_type(item$type)
  controls <- list()
  if ("nodes_csv" %in% formats) {
    controls <- c(controls, list(shiny::downloadButton(ns("download_nodes_csv"), "节点 CSV")))
  }
  if ("edges_csv" %in% formats) {
    controls <- c(controls, list(shiny::downloadButton(ns("download_edges_csv"), "连边 CSV")))
  }
  if ("adjacency_csv" %in% formats) {
    controls <- c(controls, list(shiny::downloadButton(ns("download_adjacency_csv"), "邻接矩阵 CSV")))
  }
  if ("png" %in% formats || "pdf" %in% formats) {
    controls <- c(controls, list(plot_download_controls(item, ns)))
  }
  if (!length(controls)) {
    return(NULL)
  }

  title <- switch(item$type,
    graph = "网络数据",
    plot = "图形文件",
    paste(tools::toTitleCase(gsub("_", " ", item$type %||% "Object")), "Downloads")
  )
  do.call(export_control_section, c(list(title = title), controls))
}

export_format_labels <- function(type) {
  labels <- c(
    rds = "RDS",
    csv = "CSV",
    nodes_csv = "Nodes CSV",
    edges_csv = "Edges CSV",
    adjacency_csv = "Adjacency CSV",
    params_json = "Parameters JSON",
    png = "PNG",
    pdf = "PDF"
  )
  formats <- export_formats_for_type(type)
  unname(labels[formats] %||% formats)
}

export_object_summary <- function(item) {
  if (is.null(item)) {
    return(data.frame(field = character(), value = character(), stringsAsFactors = FALSE))
  }

  source <- item$source
  if (is.null(source) || !nzchar(as.character(source))) {
    source <- "manual/session"
  }
  params <- names(item$params %||% list())
  params <- if (length(params)) paste(params, collapse = ", ") else "none"
  summary <- item$summary %||% list()
  summary_text <- if (length(summary)) {
    paste(sprintf("%s=%s", names(summary), vapply(summary, function(x) paste(head(x, 3), collapse = "/"), character(1))), collapse = "; ")
  } else {
    "none"
  }

  data.frame(
    field = c("ID", "Name", "Type", "Source", "Formats", "Summary", "Parameters"),
    value = c(
      item$id %||% "",
      item$name %||% "",
      item$type %||% "",
      as.character(source),
      paste(export_format_labels(item$type), collapse = ", "),
      summary_text,
      params
    ),
    stringsAsFactors = FALSE
  )
}

mod_export_center_server <- function(id, registry) {
  shiny::moduleServer(id, function(input, output, session) {
    analysis_export_server(input, output, session, registry)
    last_request <- NULL
    shiny::observe({
      choices <- rev(registry_choices(registry))
      request <- registry$export_id
      selected <- if (length(request) && !identical(last_request, request)) request else unname(choices[1L])
      last_request <<- request
      shiny::updateSelectInput(session, "object_id", choices = choices, selected = selected)
    })

    selected_item <- shiny::reactive({
      shiny::req(input$object_id)
      item <- registry_get(registry, input$object_id)
      shiny::validate(shiny::need(!is.null(item), "所选对象已不存在，请重新选择。"))
      item
    })

    output$object_downloads <- shiny::renderUI({
      data <- selected_item()$data
      object_download_controls(session$ns, is.data.frame(data) || is.matrix(data))
    })
    output$params <- shiny::renderText({
      jsonlite::toJSON(export_json_params(selected_item()$params), auto_unbox = TRUE, pretty = TRUE)
    })
    output$preview_ui <- shiny::renderUI({
      item <- selected_item()
      if (is_plot_item(item)) return(shiny::plotOutput(session$ns("figure"), height = "52vh"))
      if (identical(item$type, "graph")) return(shiny::div(class = "d-flex gap-3",
        shiny::actionButton(session$ns("open_graph"), "在工作台查看此网络", class = "btn-primary")))
      if (is.matrix(item$data) || is.data.frame(item$data)) return(DT::DTOutput(session$ns("table")))
      shiny::verbatimTextOutput(session$ns("structure"))
    })
    shiny::observeEvent(input$open_graph, {
      item <- selected_item()
      shiny::req(item$type == "graph")
      registry$active_graph <- item$id
      bslib::nav_select("main_nav", "Introduction", session = session$rootScope())
    })
    output$figure <- shiny::renderPlot({
      item <- selected_item()
      shiny::req(is_plot_item(item))
      item$data
    }, execOnResize = TRUE)
    output$table <- DT::renderDT({
      data <- selected_item()$data
      shiny::req(is.matrix(data) || is.data.frame(data))
      dt_table(data[, seq_len(min(30L, ncol(data))), drop = FALSE], page_length = 8)
    })
    output$structure <- shiny::renderPrint(utils::str(selected_item()$data, max.level = 2, list.len = 12))
    output$type_downloads <- shiny::renderUI({
      item <- selected_item()
      type_download_controls(item, session$ns)
    })

    output$object_summary <- shiny::renderTable({
      summary <- export_object_summary(selected_item())
      names(summary) <- c("字段", "内容")
      summary[[1]] <- c("编号", "名称", "类别", "来源", "格式", "摘要", "参数")
      summary
    }, striped = TRUE, bordered = TRUE, spacing = "s", rownames = FALSE)

    replay_manifest <- shiny::reactive({
      file <- input$workflow_manifest
      shiny::req(file)
      tryCatch(read_workflow_manifest(file$datapath), error = function(e) {
        notify(paste("未能解析工作流。", conditionMessage(e)), "error")
        shiny::req(FALSE)
      })
    })

    replay_plan <- shiny::reactive({
      workflow_replay_plan(replay_manifest())
    })

    restore_plan <- shiny::reactive({
      workflow_restore_plan(registry, replay_manifest())
    })

    shiny::observe({
      plan <- replay_plan()
      replayable <- plan[plan$status %in% c("recipe-output-needs-rerun", "builder-output-needs-rerun"), , drop = FALSE]
      choices <- if (nrow(replayable)) {
        stats::setNames(
          as.character(replayable$step),
          paste0(replayable$step, ". ", replayable$name, " [", replayable$status, "]")
        )
      } else {
        stats::setNames(character(), character())
      }
      shiny::updateCheckboxGroupInput(session, "replay_steps", choices = choices, selected = unname(choices))
    })

    output$replay_plan <- shiny::renderTable({
      replay_plan()
    }, striped = TRUE, bordered = TRUE, spacing = "s", rownames = FALSE)

    output$restore_plan <- shiny::renderTable({
      restore_plan()
    }, striped = TRUE, bordered = TRUE, spacing = "s", rownames = FALSE)

    replay_status <- shiny::reactiveVal("载入工作流后，可预览快照和可重跑的步骤。")

    shiny::observeEvent(input$run_replay_recipes, {
      plan <- replay_plan()
      manifest <- replay_manifest()
      selected_steps <- input$replay_steps
      selected_plan <- workflow_filter_replay_plan(plan, selected_steps)
      selected_manifest <- workflow_filter_manifest_items(manifest, selected_plan)
      recipes <- workflow_replay_recipes(selected_plan, gallery_recipe_manifest()$recipe)
      builder_items <- workflow_replay_builder_items(selected_manifest)
      restore_result <- workflow_restore_manifest_inputs(registry, manifest, conflict = input$restore_conflict %||% "rename")
      if (!isTRUE(restore_result$ok)) {
        replay_status(paste("工作流恢复失败。", restore_result$message %||% restore_result$trace))
        return(invisible(list(restore_result)))
      }

      if (!length(recipes) && !length(builder_items)) {
        if (restore_result$value$restored > 0L) {
          replay_status(sprintf(
            "已恢复 %s 个对象，本次未重跑其他步骤。",
            restore_result$value$restored
          ))
          return(invisible(list(restore_result)))
        }
        replay_status("当前没有可恢复的数据或选中的重跑步骤。")
        return(invisible(list(restore_result)))
      }

      if (length(recipes)) register_gallery_examples(registry)
      recipe_results <- lapply(recipes, function(recipe) run_recorded_gallery(registry, recipe))
      builder_results <- workflow_replay_graph_builders(registry, builder_items, restore_result$value$id_map %||% character())
      for (result in builder_results) if (isTRUE(result$ok)) {
        saved <- result$value
        refs <- c(workflow_replay_source_ids(saved), saved$params$module_id, saved$params$annotation_id)
        analysis_record(registry, "rebuilt", "工作流重新构网", unique(refs[nzchar(refs)]),
          c(graph_obj = saved$id), saved$params, sprintf("以恢复的输入按 %s 方法重新构建网络，得到 %d 个节点和 %d 条边。",
            saved$params$builder, saved$summary$nodes, saved$summary$edges))
      }
      results <- c(recipe_results, builder_results)
      failed <- vapply(results, function(result) !isTRUE(result$ok), logical(1))
      if (any(failed)) {
        messages <- vapply(results[failed], function(result) result$message %||% "unknown replay failure", character(1))
        replay_status(paste("工作流恢复失败。", paste(messages, collapse = " | ")))
        return(invisible(results))
      }

      replay_status(sprintf(
        "恢复 %s 个对象，跳过 %s 个，遇到 %s 个编号冲突，重跑 %s 个示例和 %s 次构网。",
        restore_result$value$restored,
        restore_result$value$skipped,
        restore_result$value$conflicts,
        length(recipes),
        length(builder_items)
      ))
      invisible(results)
    })

    output$replay_status <- shiny::renderText(replay_status())

    output$download_manifest <- shiny::downloadHandler(
      filename = function() "ggnetview_manifest.csv",
      content = function(file) write_registry_table(registry_manifest(registry), file)
    )

    output$download_workflow_manifest <- shiny::downloadHandler(
      filename = function() "ggnetview_workflow_manifest.json",
      content = function(file) write_workflow_manifest(registry, file)
    )

    output$download_rds <- shiny::downloadHandler(
      filename = function() paste0(safe_download_base(selected_item()), ".rds"),
      content = function(file) write_registry_object(selected_item()$data, file)
    )

    output$download_csv <- shiny::downloadHandler(
      filename = function() paste0(safe_download_base(selected_item()), ".csv"),
      content = function(file) {
        data <- selected_item()$data
        if (!is.matrix(data) && !is.data.frame(data)) {
          data <- data.frame(value = utils::capture.output(utils::str(data)))
        }
        write_registry_table(data, file)
      }
    )

    output$download_params <- shiny::downloadHandler(
      filename = function() paste0(safe_download_base(selected_item()), "_params.json"),
      content = function(file) write_registry_params(selected_item()$params, file)
    )

    output$download_nodes_csv <- shiny::downloadHandler(
      filename = function() paste0(safe_download_base(selected_item()), "_nodes.csv"),
      content = function(file) {
        shiny::validate(shiny::need(identical(selected_item()$type, "graph"), "Node export requires a graph object."))
        write_graph_nodes_csv(selected_item()$data, file)
      }
    )

    output$download_edges_csv <- shiny::downloadHandler(
      filename = function() paste0(safe_download_base(selected_item()), "_edges.csv"),
      content = function(file) {
        shiny::validate(shiny::need(identical(selected_item()$type, "graph"), "Edge export requires a graph object."))
        write_graph_edges_csv(selected_item()$data, file)
      }
    )

    output$download_adjacency_csv <- shiny::downloadHandler(
      filename = function() paste0(safe_download_base(selected_item()), "_adjacency.csv"),
      content = function(file) {
        shiny::validate(shiny::need(identical(selected_item()$type, "graph"), "Adjacency export requires a graph object."))
        write_graph_adjacency_csv(selected_item()$data, file)
      }
    )

    output$download_png <- shiny::downloadHandler(
      filename = function() paste0(safe_download_base(selected_item()), ".png"),
      content = function(file) {
        shiny::validate(shiny::need(is_plot_item(selected_item()), "PNG/PDF export requires a plot object."))
        write_plot_png(selected_item()$data, file)
      }
    )

    output$download_pdf <- shiny::downloadHandler(
      filename = function() paste0(safe_download_base(selected_item()), ".pdf"),
      content = function(file) {
        shiny::validate(shiny::need(is_plot_item(selected_item()), "PNG/PDF export requires a plot object."))
        write_plot_pdf(selected_item()$data, file)
      }
    )
  })
}
