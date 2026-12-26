mod_gallery_ui <- function(id) {
  ns <- shiny::NS(id)
  recipes <- gallery_recipe_manifest()
  tagList(
    div(class = "wb-card gallery-intro",
      div(tags$h2("可复现的分析示例"),
          tags$span("选择示例即可载入所需数据并运行。也可以先载入整套数据，自行调整构网参数。")),
      actionButton(ns("start_example"), "载入数据并构网", class = "btn-primary")),
    div(class = "recipe-grid",
      lapply(seq_len(nrow(recipes)), function(i) {
        key <- recipes$recipe[i]
        file <- paste0("gallery/", key, ".png")
        div(class = "wb-card recipe",
          div(class = "recipe-preview",
              if (file.exists(file.path("www", file))) {
                tags$img(src = file, alt = recipes$label[i], loading = "lazy")
              } else {
                div(class = "recipe-table",
                  if (key == "graph_info_topology") {
                    tagList(tags$strong("Topology"), tags$span("Node · Edge · Degree"), tags$span("Density · Modularity"))
                  } else {
                    tagList(tags$strong("Mantel"), tags$span("Distance · Permutations"), tags$span("Mantel r · p"))
                  })
              }),
          div(class = "recipe-footer", tags$strong(recipes$label[i]),
              actionButton(ns(key), "运行", class = "wb-secondary"))
        )
      })
    )
  )
}

mod_gallery_server <- function(id, registry) {
  moduleServer(id, function(input, output, session) {
    observeEvent(input$start_example, {
      items <- with_task_feedback(session, "加载示例", session$ns("start_example"), register_gallery_examples(registry))
      registry$builder_source <- items$gallery_matrix$id
      bslib::nav_select("main_nav", "Graph Builder", session = session$rootScope())
    })
    recipes <- gallery_recipe_manifest()
    result <- reactiveVal()
    output$figure <- renderPlot(req(result())$plot)
    output$preview <- DT::renderDT(dt_table(req(result())$table, page_length = 5), server = TRUE)
    for (i in seq_len(nrow(recipes))) local({
      index <- i
      key <- recipes$recipe[index]
      observeEvent(input[[key]], {
        response <- tryCatch(with_task_feedback(session, "运行示例", session$ns(key), {
          register_gallery_examples(registry)
          run_recorded_gallery(registry, key)
        }), error = function(e) app_failure(conditionMessage(e)))
        if (!isTRUE(response$ok)) return(notify(response$trace %||% response$message, "error"))
        items <- response$value$items
        plots <- Filter(is_plot_item, items)
        tables <- Filter(function(x) is.data.frame(x$data) || is.matrix(x$data), items)
        graphs <- Filter(function(x) identical(x$type, "graph"), items)
        if (length(graphs)) registry$active_graph <- graphs[[1]]$id
        figure <- if (length(plots)) plots[[1]]$data
        table <- if (length(tables)) tables[[1]]$data else if (key == "graph_info_topology") items[[2]]$data$topology
        result(list(plot = figure, table = table))
        registry$export_id <- if (length(plots)) plots[[1]]$id else items[[1]]$id
        showModal(modalDialog(
          title = recipes$label[index], size = "l", easyClose = TRUE,
          if (!is.null(figure)) plotOutput(session$ns("figure"), height = "52vh"),
          if (!is.null(table)) DT::DTOutput(session$ns("preview")),
          tags$small(paste0("已在工作区保存 ", length(items), " 个对象，可在结果导出中查看。")),
          footer = tagList(modalButton("关闭"), actionButton(session$ns("export"), "查看与导出", class = "btn-primary"))
        ))
      })
    })
    observeEvent(input$export, {
      removeModal()
      bslib::nav_select("main_nav", "Export", session = session$rootScope())
    })
  })
}
