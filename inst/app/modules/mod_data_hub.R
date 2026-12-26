app_example_matrix_path <- function() {
  candidates <- c(
    file.path(getwd(), "inst", "extdata", "example_matrix.csv"),
    file.path(getwd(), "..", "..", "inst", "extdata", "example_matrix.csv"),
    system.file("extdata", "example_matrix.csv", package = "ggNetView")
  )
  candidates <- candidates[nzchar(candidates)]
  existing <- candidates[file.exists(candidates)]
  if (!length(existing)) {
    stop("Cannot find bundled example_matrix.csv.", call. = FALSE)
  }
  normalizePath(existing[[1]], mustWork = TRUE)
}

preview_table <- function(x, max_rows = 10, max_cols = 8) {
  as.data.frame(x[
    seq_len(min(nrow(x), max_rows)),
    seq_len(min(ncol(x), max_cols)),
    drop = FALSE
  ], check.names = FALSE)
}

normalize_object_name <- function(name, fallback = "object") {
  if (is.null(name)) {
    name <- ""
  }
  name <- trimws(as.character(name))
  if (!nzchar(name)) {
    name <- fallback
  }
  name <- gsub("[^[:alnum:]._-]+", "_", name)
  name <- gsub("_+", "_", name)
  name <- gsub("^_+|_+$", "", name)
  if (!nzchar(name)) {
    name <- fallback
  }
  name
}

unique_registry_name <- function(registry, name) {
  listed <- shiny::isolate(registry_list(registry))
  if (!nrow(listed) || !name %in% listed$name) {
    return(name)
  }

  index <- 2L
  candidate <- paste0(name, "_", index)
  while (candidate %in% listed$name) {
    index <- index + 1L
    candidate <- paste0(name, "_", index)
  }
  candidate
}

upload_type_choices <- function() {
  c(
    "自动识别" = "auto", "特征矩阵" = "matrix", "邻接矩阵" = "adjacency",
    "边表" = "edge_table", "节点表" = "node_table", "STRING / PPI" = "stringdb",
    "GO 富集结果" = "enrich_go", "模块表" = "module_table", "节点注释" = "annotation",
    "WGCNA / TOM" = "wgcna_tom", "样本分组" = "sample_metadata", "环境因子矩阵" = "env_matrix"
  )
}

validated_upload_value <- function(table, requested_type = "auto") {
  type <- if (identical(requested_type, "auto")) detect_upload_type(table) else requested_type
  validation <- if (type %in% c("matrix", "adjacency", "wgcna_tom", "env_matrix")) {
    value <- validate_matrix_like(table)
    if (value$ok && type %in% c("adjacency", "wgcna_tom")) {
      x <- value$value
      if (nrow(x) != ncol(x) || !setequal(rownames(x), colnames(x))) {
        value <- app_failure("邻接矩阵和 TOM 必须为方阵，且行、列 ID 集合相同。")
      } else if (!identical(rownames(x), colnames(x))) {
        value$value <- x[rownames(x), rownames(x), drop = FALSE]
      }
    }
    value
  } else if (identical(type, "unknown")) {
    app_failure("未能识别数据类型，请检查矩阵中的非数值内容，或手动指定表格类型。")
  } else if (type %in% c("node_table", "annotation") &&
             (anyNA(table[[1]]) || anyDuplicated(table[[1]]) || any(!nzchar(trimws(table[[1]]))))) {
    app_failure("请将唯一、非空的节点 ID 放在第一列。")
  } else if (type == "edge_table" &&
             (anyNA(table[, 1:2]) || any(!nzchar(trimws(table[[1]]))) || any(!nzchar(trimws(table[[2]]))) ||
              ("weight" %in% names(table) && (!is.numeric(table$weight) || any(!is.finite(table$weight)))))) {
    app_failure("边的起点与终点不能为空，weight 列应为有限数值。")
  } else if (type == "enrich_go" &&
             (!all(c("ONTOLOGY", "ID", "Count") %in% names(table)) || !is.numeric(table$Count) ||
              any(!is.finite(table$Count)) || any(table$Count < 0) || anyNA(table[c("ONTOLOGY", "ID")]))) {
    app_failure("GO 富集结果需含 ONTOLOGY、ID 以及非负数值列 Count。")
  } else {
    app_success(table)
  }
  list(type = type, validation = validation)
}

# A bounded preview keeps a batch of large files from being materialised twice.
# Never validate a square matrix or infer its final type from just the first rows.
hub_read_file <- function(path, name, requested_type, sample_only = FALSE) {
  tryCatch({
    table <- read_user_table(path, name, requested_type, nrows = if (sample_only) 10L else -1L)
    if (sample_only) {
      return(list(name = name, type = requested_type, data = table, sampled = TRUE))
    }
    prepared <- validated_upload_value(table, requested_type)
    check <- prepared$validation
    if (!check$ok) return(list(name = name, type = prepared$type, error = check$message))
    list(name = name, type = prepared$type, data = check$value, warnings = check$warnings)
  }, error = function(e) list(name = name, error = conditionMessage(e)))
}

hub_type_label <- function(type) {
  labels <- c(upload_type_choices(), "网络" = "graph", "图形" = "plot", "分析结果" = "result")
  label <- names(labels)[match(type, labels)]
  ifelse(is.na(label), type, label)
}

hub_preview_table <- function(item) {
  data <- preview_table(item$data, max_rows = 10L, max_cols = 30L)
  if (is.matrix(item$data) || (isTRUE(item$sampled) && .row_names_info(item$data, 1L) > 0L)) {
    data <- data.frame(ID = rownames(data), data, check.names = FALSE)
    names(data) <- make.unique(names(data))
  }
  data
}

hub_format_guide <- function() {
  examples <- list(
    c("特征矩阵", "首列为特征 ID，每列一个样本", "ASV, KO1, KO2, …"),
    c("节点与边", "节点表首列为 ID，边表前两列为起点和终点", "from, to, weight"),
    c("分组与模块", "样本分组表或节点模块表，ID 与主表一致", "Sample, Group 或 node, module"),
    c("环境因子", "每行一个样本，需手动选择环境因子矩阵", "Sample, pH, TN, …"),
    c("邻接矩阵与 TOM", "行列使用同一组节点 ID", "ID, ASV_1, ASV_2, …"),
    c("STRING 与 GO", "分别提供互作评分或富集计数", "node1, node2, combined_score 或 ONTOLOGY, ID, Count")
  )
  shiny::div(class = "hub-formats",
    shiny::tags$strong("选择文件后，先在这里核对数据。"),
    shiny::p("CSV 使用逗号分隔，TSV 和 TXT 使用制表符分隔。确认后再导入工作区。"),
    shiny::tags$table(
      shiny::tags$thead(shiny::tags$tr(shiny::tags$th("数据类型"), shiny::tags$th("文件结构"), shiny::tags$th("表头示例"))),
      shiny::tags$tbody(lapply(examples, function(row) shiny::tags$tr(lapply(row, shiny::tags$td)))))
  )
}

mod_data_hub_ui <- function(id) {
  ns <- shiny::NS(id)
  recipes <- gallery_recipe_manifest()
  labels <- c(
    network_plot_circle = "环形网络图", grouped_network_plot = "分组构网", graph_info_topology = "网络信息与拓扑",
    environment_heatmap = "环境热图", mantel_pairwise = "Mantel 检验", multi_network_compare = "多网络比较",
    triple_environment_heatmap = "三联热图", multi_omics_network = "多组学网络",
    multi_omics_double_matrix = "多组学双矩阵构网", multi_omics_environment_blocks = "多组学环境分组",
    environment_collapsed_core = "核心环境热图", environment_arc_collapsed_core = "弧形核心环境热图"
  )
  known <- recipes$recipe %in% names(labels)
  recipes$label[known] <- labels[recipes$recipe[known]]
  bslib::layout_sidebar(
    fill = FALSE, fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 310, open = "always", title = "导入数据",
      shiny::fileInput(ns("file"), "CSV、TSV 或 TXT，可多选", multiple = TRUE,
                       accept = c(".csv", ".tsv", ".txt"), buttonLabel = "选择文件",
                       placeholder = "尚未选择文件"),
      shiny::selectInput(ns("upload_type"), "数据类型", choices = upload_type_choices()),
      shiny::textInput(ns("object_name"), "数据名称", value = "", placeholder = "默认沿用文件名"),
      shiny::actionButton(ns("register"), "导入到工作区", class = "btn-primary w-100"),
      shiny::tags$small(class = "text-body-secondary", "批量导入时按文件名分别命名，所选数据类型应用到全部文件。"),
      shiny::tags$hr(),
      shiny::tags$strong("内置示例"),
      shiny::actionButton(ns("load_example"), "载入单个矩阵", class = "w-100"),
      shiny::actionButton(ns("load_gallery"), "载入成套分析数据", class = "w-100"),
      shiny::selectInput(ns("gallery_recipe"), "示例流程", choices = stats::setNames(recipes$recipe, recipes$label)),
      shiny::actionButton(ns("run_gallery_recipe"), "运行所选流程", class = "w-100")
    ),
    bslib::card(
      class = "hub-preview", fill = FALSE,
      bslib::card_header("文件与数据预览"),
      shiny::uiOutput(ns("file_choice")),
      shiny::uiOutput(ns("preview_info")),
      shiny::conditionalPanel("output.tabular", ns = ns, DT::DTOutput(ns("preview"), fill = FALSE))
    ),
    bslib::card(
      class = "hub-objects", fill = FALSE,
      bslib::card_header("工作区对象"),
      shiny::uiOutput(ns("receipt")),
      shiny::uiOutput(ns("workspace")),
      DT::DTOutput(ns("objects"), fill = FALSE)
    )
  )
}

mod_data_hub_server <- function(id, registry) {
  shiny::moduleServer(id, function(input, output, session) {
    preview_id <- shiny::reactiveVal(NULL)
    pending <- shiny::reactiveVal(FALSE)
    receipt <- shiny::reactiveVal(NULL)
    staged <- shiny::reactive({
      files <- shiny::req(input$file)
      types <- input$upload_type %||% "auto"
      # Small batches share the same parsed values across preview and import.
      sample_all <- sum(files$size, na.rm = TRUE) > 8 * 1024^2
      lapply(seq_len(nrow(files)), function(i) {
        hub_read_file(files$datapath[i], files$name[i], types, sample_only = sample_all)
      })
    })
    shiny::observeEvent(list(input$file, input$upload_type), {
      receipt(NULL)
      pending(isTRUE(nrow(input$file) > 0L))
    }, priority = 50)
    output$file_choice <- shiny::renderUI({
      shiny::req(pending())
      batch <- staged()
      if (length(batch) < 2L) return(NULL)
      labels <- vapply(batch, function(file) paste0(file$name,
        if (!is.null(file$error)) " · 需检查" else if (isTRUE(file$sampled)) " · 抽样预览" else paste0(" · ", hub_type_label(file$type))), "")
      shiny::selectInput(session$ns("preview_file"), "切换预览文件", stats::setNames(seq_along(batch), labels),
                         selectize = FALSE)
    })
    output$receipt <- shiny::renderUI({
      report <- receipt()
      if (!length(report)) return(NULL)
      shiny::div(class = "hub-report", role = "status", lapply(report, function(entry) {
        shiny::div(class = if (entry$ok) "hub-ok" else "hub-error",
          shiny::tags$strong(if (entry$ok) "已导入" else "需检查"), shiny::span(entry$message))
      }))
    })
    register_prepared <- function(prepared, name) {
      if (!is.null(prepared$error)) stop(prepared$error, call. = FALSE)
      stopifnot(!isTRUE(prepared$sampled))
      fallback <- tools::file_path_sans_ext(basename(prepared$name))
      item <- registry_add(
        registry, name = unique_registry_name(registry, normalize_object_name(name, fallback)),
        type = prepared$type, data = prepared$data, source = prepared$name,
        warnings = prepared$warnings %||% character()
      )
      preview_id(item$id)
      if (item$type %in% c("matrix", "adjacency", "edge_table", "wgcna_tom", "stringdb", "enrich_go")) {
        registry$builder_source <- item$id
      }
      item
    }
    shiny::observeEvent(input$register, {
      files <- input$file
      if (is.null(files) || !nrow(files)) return(notify("请先选择文件。", "warning"))
      batch <- staged()
      report <- with_task_feedback(session, "导入数据", session$ns("register"), {
        lapply(seq_along(batch), function(i) {
          file <- batch[[i]]
          tryCatch({
            if (isTRUE(file$sampled)) {
              file <- hub_read_file(files$datapath[i], file$name, input$upload_type)
            }
            item <- register_prepared(file, if (length(batch) == 1L) input$object_name else "")
            list(ok = TRUE, id = item$id, type = item$type,
                 message = paste(file$name, "·", hub_type_label(item$type)))
          }, error = function(e) list(ok = FALSE, message = paste(file$name, "·", conditionMessage(e))))
        })
      })
      receipt(report)
      successful <- Filter(function(x) x$ok, report)
      pending(!length(successful))
      if (length(successful)) {
        # Show the main table even when a companion metadata file was selected last.
        primary <- Filter(function(x) identical(x$id, registry$builder_source), successful)
        preview_id(if (length(primary)) primary[[1]]$id else successful[[1]]$id)
      }
    })

    shiny::observeEvent(input$load_example, {
      tryCatch({
        path <- app_example_matrix_path()
        item <- register_prepared(hub_read_file(path, basename(path), "matrix"), "example_matrix")
        pending(FALSE)
        receipt(NULL)
        notify(paste("已载入", item$name))
      }, error = function(e) notify(conditionMessage(e), "error"))
    })

    select_preview <- function(items) {
      pending(FALSE)
      receipt(NULL)
      for (item in items) {
        if (is.matrix(item$data) || is.data.frame(item$data)) {
          preview_id(item$id)
          if (item$type == "matrix") registry$builder_source <- item$id
          break
        }
      }
    }

    ensure_examples <- function() {
      listed <- registry_list(registry)
      required <- c("gallery_matrix", "gallery_matrix_b", "gallery_grouped_matrix", "gallery_grouped_metadata",
                    "gallery_matrix_graph", "gallery_edge_module_graph", "gallery_rmt_matrix",
                    "gallery_tom", "gallery_adjacency", "gallery_edges", "gallery_modules")
      if (all(required %in% listed$name)) {
        return(list(gallery_registry_item_by_name(registry, "gallery_matrix")))
      }
      register_gallery_examples(registry)
    }
    shiny::observeEvent(input$load_gallery, {
      tryCatch({
        items <- with_task_feedback(session, "加载示例", session$ns("load_gallery"),
                                    ensure_examples())
        select_preview(items)
        notify("成套数据已载入，可选择对象查看详情。")
      }, error = function(e) notify(conditionMessage(e), "error"))
    })

    shiny::observeEvent(input$run_gallery_recipe, {
      shiny::req(input$gallery_recipe)
      result <- with_task_feedback(
        session, "运行示例", session$ns("run_gallery_recipe"),
        tryCatch({
          ensure_examples()
          run_recorded_gallery(registry, input$gallery_recipe)
        }, error = function(e) app_failure(conditionMessage(e)))
      )
      if (!result$ok) return(notify(paste(result$message, result$trace), "error"))
      select_preview(result$value$items)
      notify(sprintf("流程已完成，生成 %d 个对象。", length(result$value$items)))
    })

    listed <- shiny::reactive(registry_list(registry))
    shiny::observeEvent(input$objects_rows_selected, {
      i <- input$objects_rows_selected
      if (length(i) == 1L && i %in% seq_len(nrow(listed()))) {
        pending(FALSE)
        id <- listed()$id[i]
        preview_id(id)
        type <- listed()$type[i]
        if (type %in% c("matrix", "adjacency", "edge_table", "wgcna_tom", "stringdb", "enrich_go", "graph")) {
          registry$builder_source <- id
        }
        if (type == "graph") registry$active_graph <- id
      }
    })
    selected <- shiny::reactive({
      if (pending()) {
        batch <- staged()
        i <- suppressWarnings(as.integer(input$preview_file %||% 1L))
        if (length(i) != 1L || !i %in% seq_along(batch)) i <- 1L
        return(batch[[i]])
      }
      id <- preview_id()
      if (length(id)) registry_get(registry, id)
    })
    output$workspace <- shiny::renderUI({
      shiny::div(class = "hub-workspace",
        shiny::span(sprintf("共 %d 个对象，点击行可切换预览。", nrow(listed()))),
        workbench_link("Graph Builder", "前往构网"), workbench_link("Export", "查看与导出"))
    })
    output$objects <- DT::renderDT({
      objects <- listed()
      shiny::req(nrow(objects) > 0)
      objects$type <- hub_type_label(objects$type)
      objects$created_at <- format(objects$created_at, "%H:%M:%S")
      names(objects) <- c("编号", "名称", "类型", "载入时间")
      DT::datatable(objects, rownames = FALSE, selection = "single", class = "compact stripe hover",
                    options = list(
                      pageLength = 6, scrollX = TRUE, dom = if (nrow(objects) > 6) "ftip" else "t", order = list(),
                      language = list(search = "搜索", info = "第 _START_ 至 _END_ 项，共 _TOTAL_ 项",
                        zeroRecords = "未找到对象", infoFiltered = "（筛选自 _MAX_ 项）", infoEmpty = "暂无对象",
                        paginate = list(previous = "上一页", "next" = "下一页"))
                    ))
    })
    output$preview_info <- shiny::renderUI({
      item <- selected()
      if (is.null(item)) return(hub_format_guide())
      if (!is.null(item$error)) {
        return(shiny::div(class = "hub-error", role = "alert", shiny::tags$strong(item$name), item$error))
      }
      data <- item$data
      lines <- if (is.data.frame(data) || is.matrix(data)) {
        matrix_type <- item$type %in% c("matrix", "env_matrix", "adjacency", "wgcna_tom")
        dimension <- if (isTRUE(item$sampled)) {
          sprintf("预览前 %d 行，导入时检查完整文件并确定类型。", nrow(data))
        } else {
          size <- switch(item$type, matrix = "%d 个特征 × %d 个样本", env_matrix = "%d 个样本 × %d 个环境变量",
                         sample_metadata = "%d 个样本 × %d 列", "%d 行 × %d 列")
          sprintf(size, nrow(data), ncol(data))
        }
        details <- c(if (!isTRUE(item$sampled) && (nrow(data) > 10 || ncol(data) > 30))
          sprintf("展示前 %d 行、%d 列", min(nrow(data), 10L), min(ncol(data), 30L)),
          if (matrix_type) "首列为 ID", if (ncol(data) > 8L) "横向滚动查看更多列")
        shiny::tagList(shiny::span(dimension), if (length(details)) shiny::tags$small(paste(details, collapse = " · ")))
      } else if (inherits(data, "igraph")) {
        shiny::tagList(sprintf("%d 个节点 · %d 条边", igraph::vcount(data), igraph::ecount(data)),
                       workbench_link("Graph Explorer", "查看网络"))
      } else workbench_link("Export", "查看与导出")
      shiny::div(class = "hub-details",
        shiny::div(class = "hub-file-title", shiny::tags$strong(item$name),
          if (item$type != "auto") shiny::span(class = "demo-tag", hub_type_label(item$type)),
          if (pending()) shiny::span(class = "count", if (isTRUE(item$sampled)) "抽样预览" else "待导入")),
        lines)
    })
    output$tabular <- shiny::reactive({
      data <- selected()$data
      is.data.frame(data) || is.matrix(data)
    })
    shiny::outputOptions(output, "tabular", suspendWhenHidden = FALSE)
    output$preview <- DT::renderDT({
      item <- selected()
      shiny::req(is.data.frame(item$data) || is.matrix(item$data))
      DT::datatable(hub_preview_table(item), selection = "none", rownames = FALSE,
        class = "compact stripe hover", options = list(dom = "t", ordering = FALSE,
          paging = FALSE, scrollX = TRUE, searching = FALSE))
    }, server = FALSE)
  })
}
