# Use the small web assets shipped with ggNetView 0.3.0 in pkgdown/favicon.
workbench_logo <- function(size) {
  tags$img(class = "wb-logo", src = "ggnetview-logo-192.png", alt = "", width = size, height = size)
}

workbench_nav <- function(pages) {
  tags$aside(class = "wb-rail", id = "wb-rail",
    tags$a(class = "wb-brand", href = "#landing", `data-page` = "Introduction",
           `aria-label` = "ggNetView 网络工作台", workbench_logo(120)),
    tags$nav(`aria-label` = "功能导航",
      lapply(unique(pages$group), function(group) {
        tags$section(
          tags$h2(group),
          lapply(which(pages$group == group), function(i) {
            tags$a(href = paste0("#", pages$id[i]), `data-page` = pages$key[i],
                   class = if (i == 1) "current", wb_icon(pages$icon[i]),
                   tags$span(pages$title[i]),
                   if (pages$key[i] == "Export") textOutput("item_count", inline = TRUE))
          })
        )
      })
    ),
    div(class = "wb-version", tags$i(), paste("ggNetView", backend_version))
  )
}

workbench_panel <- function(key, id) {
  bslib::nav_panel(key, value = key,
    if (id == "landing") mod_landing_ui("landing") else uiOutput(paste0("page_", id))
  )
}
ui <- bslib::page(
  title = "ggNetView · 网络分析工作台", lang = "zh-CN", theme = app_bs_theme(),
  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css?v=39"),
    tags$link(rel = "icon", type = "image/png", sizes = "96x96", href = "ggnetview-icon-96.png"),
    tags$link(rel = "apple-touch-icon", href = "ggnetview-logo-192.png"),
    tags$script(src = "workbench.js?v=38", defer = NA)
  ),
  app_task_feedback_script(),
  workbench_nav(workbench_pages),
  tags$button(class = "wb-scrim", type = "button", `aria-label` = "关闭导航"),
  tags$main(class = "wb-main",
    tags$header(class = "wb-topbar",
      tags$button(class = "wb-icon wb-menu", type = "button", `aria-controls` = "wb-rail",
                  `aria-label` = "切换导航", wb_icon("layout-sidebar")),
      tags$a(class = "wb-compact-brand", href = "#landing", `data-page` = "Introduction",
             `aria-label` = "ggNetView 网络工作台", workbench_logo(36)),
      tags$h1(workbench_pages$title[1]),
      div(class = "wb-tools",
        bslib::input_dark_mode(id = "color_mode", mode = "light"),
        workbench_link("Gallery", "加载示例", "collection", "btn wb-secondary"),
        workbench_link("Data Hub", "导入数据", "plus-lg", "btn btn-primary wb-import")
      )
    ),
    div(class = "wb-body",
      do.call(bslib::navset_hidden, c(list(id = "main_nav", selected = "Introduction"),
        unname(Map(workbench_panel, workbench_pages$key, workbench_pages$id))))
    )
  )
)
