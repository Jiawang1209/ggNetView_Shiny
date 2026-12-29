# The sample matrix is only registered on request. Switching methods
# preserves the selected matrix and never builds another example object.
mod_network_stability_ui <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(fill = FALSE, fillable = FALSE,
    sidebar = bslib::sidebar(open = "always", width = 334, title = "稳定性设置",
      radioButtons(ns("matrix_method"), NULL, inline = TRUE,
        choices = network_test_choices(c("stability", "sensitivity"))),
      selectInput(ns("multi_matrix_id"), "特征矩阵", choices = NULL),
      div(class = "test-example",
        actionButton(ns("water_example"), "载入 NatureWater 示例", class = "wb-secondary"),
        textOutput(ns("dimensions"))),
      comparison_tests_ui(ns, stability = TRUE)),
    network_test_output(ns, stability = TRUE))
}

mod_network_stability_server <- function(id, registry) {
  moduleServer(id, function(input, output, session) {
    network_test_server(input, output, session, registry, stability = TRUE)
    select_matrix <- function(preferred = NULL) {
      choices <- registry_choices(registry, "matrix")
      active <- intersect(c(preferred, isolate(input$multi_matrix_id)), unname(choices))
      updateSelectInput(session, "multi_matrix_id", choices = choices, selected = head(c(active, unname(choices)), 1))
    }
    observeEvent(registry$items, select_matrix(), priority = 10)
    output$dimensions <- renderText({
      if (!isTruthy(input$multi_matrix_id)) return("行是特征，列是独立样本。")
      item <- req(registry_get(registry, input$multi_matrix_id))
      sprintf("%d 个特征 · %d 个样本", nrow(item$data), ncol(item$data))
    })
    observeEvent(input$water_example, {
      tryCatch({
        item <- network_example_item(registry, "NatureWater", "matrix", {
          raw <- as.matrix(ggNetView::otu_NatureWater)
          rel <- sweep(raw, 2, colSums(raw), "/")
          rel[head(order(rowMeans(rel), decreasing = TRUE), 100), , drop = FALSE]
        })
        # Match ggNetView README examples 11 and 12. Set these only when
        # loading the fixture so custom matrix parameters remain untouched.
        session$onFlushed(function() isolate(select_matrix(item$id)), once = TRUE)
        method <- if (requireNamespace("WGCNA", quietly = TRUE)) "WGCNA" else "cor"
        updateSelectInput(session, "test_method", selected = method)
        updateSelectInput(session, "test_cor", selected = "spearman")
        updateSelectInput(session, "test_proc", selected = "BH")
        updateSelectInput(session, "test_transform", selected = "none")
        updateSelectInput(session, "test_partition", selected = "Fast_greedy")
        for (key in c("replacement", "stability_topology")) updateCheckboxInput(session, key, value = FALSE)
        defaults <- c(test_r = .35, test_p = .05, test_seed = 1115, stability_draws = 100, sample_fraction = .8)
        for (key in names(defaults)) updateNumericInput(session, key, value = defaults[[key]])
        updateTextInput(session, "cutoffs", value = "0.25, 0.30, 0.35, 0.40, 0.45, 0.50")
        if (method == "cor") notify("当前没有 WGCNA，示例将使用 cor。")
      }, error = function(e) notify(conditionMessage(e), "error"))
    })
  })
}
