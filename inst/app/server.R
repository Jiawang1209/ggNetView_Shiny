server <- function(input, output, session) {
  registry <- registry_new()
  demo <- registry_add(registry, "微生物共现网络", "graph", workbench_demo$graph,
      source = "ggNetView::otu_tab", params = c(workbench_demo$params,
        list(features = "top 650 by total abundance", component = "largest", annotation = "tax_tab")))
  registry$demo_id <- demo$id
  session$userData$demo_created <- demo$created_at
  output$item_count <- renderText(registry_count(registry))
  mod_landing_server("landing", registry)

  mounted <- initialized <- character()
  observeEvent(input$main_nav, {
    id <- workbench_pages$id[match(input$main_nav, workbench_pages$key)]
    req(!is.na(id), !id %in% c("landing", mounted))
    mounted <<- c(mounted, id)
    ui_fn <- get(paste0("mod_", id, "_ui"), mode = "function")
    output[[paste0("page_", id)]] <- renderUI(ui_fn(id))
  }, ignoreNULL = TRUE)
  # Selectize discards updateSelectInput messages sent before bindAll completes.
  observeEvent(input$mounted_page, {
    id <- input$mounted_page
    req(length(id) == 1L, id %in% mounted, !id %in% c("manual", initialized))
    initialized <<- c(initialized, id)
    server_fn <- get(paste0("mod_", id, "_server"), mode = "function")
    server_fn(id, registry)
  }, ignoreNULL = TRUE)
}
