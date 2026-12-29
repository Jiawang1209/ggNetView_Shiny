#' Empty-state guidance card
#'
#' Shown when a panel has no object/data selected yet.
#' @param icon Workbench icon name.
#' @param title Short headline.
#' @param hint One-line guidance text.
#' @param action Optional UI (e.g. an actionButton) shown below the hint.
#' @keywords internal
ui_empty_state <- function(icon = "inbox", title = "Nothing here yet",
                           hint = "", action = NULL) {
  shiny::div(
    class = "ggnv-empty-state",
    shiny::div(class = "ggnv-empty-state-icon", wb_icon(icon)),
    shiny::div(class = "ggnv-empty-state-title", title),
    if (nzchar(hint)) shiny::div(class = "ggnv-empty-state-hint", hint),
    if (!is.null(action)) shiny::div(class = "ggnv-empty-state-action", action)
  )
}

#' Brand value box metric card
#'
#' @param title Metric label.
#' @param value Metric value (string or number).
#' @param icon Workbench icon name.
#' @keywords internal
ggnv_value_box <- function(title, value, icon = "graph-up") {
  shiny::div(class = "ggnv-value-box wb-card",
             shiny::span(wb_icon(icon), title), shiny::strong(value))
}

#' Engineering-grade DT::datatable wrapper
#'
#' Adds copy/csv/excel buttons, horizontal scroll, sensible paging, and
#' rounds numeric columns to 3 digits.
#' @param df A data.frame.
#' @param page_length Rows per page.
#' @param digits Rounding for numeric columns.
#' @param ... Passed to DT::datatable.
#' @keywords internal
dt_table <- function(df, page_length = 10, digits = 3, ..., toolbar = TRUE) {
  df <- as.data.frame(df, check.names = FALSE)
  dt <- DT::datatable(
    df,
    extensions = if (toolbar) "Buttons" else character(),
    rownames = FALSE,
    options = list(
      dom = if (toolbar) "Bfrtip" else "frtip",
      buttons = c("copy", "csv", "excel"),
      language = list(search = "搜索", info = "第 _START_ 至 _END_ 项，共 _TOTAL_ 项",
        infoEmpty = "暂无数据", zeroRecords = "无匹配记录", emptyTable = "暂无数据",
        loadingRecords = "正在加载…", processing = "处理中…", infoFiltered = "（筛选自 _MAX_ 项）",
        paginate = list(previous = "上一页", `next` = "下一页"),
        buttons = list(copy = "复制", copyTitle = "复制表格", copySuccess = list("_" = "已复制 %d 行"))),
      scrollX = TRUE,
      pageLength = page_length,
      lengthMenu = c(10, 25, 50, 100)
    ),
    ...
  )
  num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
  if (length(num_cols)) {
    dt <- DT::formatRound(dt, columns = num_cols, digits = digits)
  }
  dt
}

#' Unified toast notification
#'
#' @param message Text to show.
#' @param type One of "default","message","warning","error".
#' @param duration Seconds (NULL = sticky).
#' @keywords internal
notify <- function(message, type = "message", duration = if (type == "error") 7 else 2.5) {
  shiny::showNotification(message, type = type, duration = duration)
}

workbench_link <- function(page, label, icon = NULL, class = "wb-link") {
  shiny::tags$button(type = "button", class = class, `data-page` = page,
                    if (!is.null(icon)) wb_icon(icon), label)
}

workbench_pair <- function(...) {
  shiny::div(class = "wb-pair", ...)
}

wb_icon <- function(name) {
  shiny::tags$svg(class = "wb-svg", width = "1em", height = "1em",
    fill = "none", stroke = "currentColor", `stroke-width` = 1.8, viewBox = "0 0 24 24",
    `stroke-linecap` = "round", `stroke-linejoin` = "round", `aria-hidden` = "true",
    shiny::tags$use(href = paste0("icons.svg#", name)))
}

# Keep full precision in calculations and downloads. Preserve small nonzero
# values in the narrative even when they would round to zero.
insight_num <- function(x, digits = 3L) {
  vapply(x, function(value) {
    if (!is.finite(value)) return("—")
    rounded <- round(value, digits)
    if (rounded == 0 && value != 0) return(format(signif(value, 3L), scientific = TRUE, trim = TRUE))
    format(rounded, trim = TRUE, scientific = FALSE, digits = 15L)
  }, character(1), USE.NAMES = FALSE)
}

insight_pct <- function(x, digits = 1L) {
  out <- paste0(insight_num(100 * x, digits), "%")
  out[!is.finite(x)] <- "—"
  out
}

# Analysis modules provide plain text based on the completed calculation.
# Names and IDs from user input must be escaped just like all other text.
analysis_insight <- function(title, lead, details = NULL, note = NULL, context = NULL) {
  text <- function(x) paste(x[!is.na(x) & nzchar(x)], collapse = " ")
  details <- details[!is.na(details) & nzchar(details)]
  row <- function(i) {
    label <- text(names(details)[i])
    shiny::div(class = "insight-row",
      if (nzchar(label)) shiny::tags$strong(label),
      shiny::span(as.character(details[[i]])))
  }
  card <- shiny::tags$section(class = "analysis-insight", `aria-label` = text(title),
    shiny::div(class = "insight-heading",
      shiny::tags$h3(wb_icon("graph-up-arrow"), text(title)),
      if (nzchar(text(context))) shiny::span(class = "insight-context", text(context)),
      shiny::tags$button(type = "button", class = "insight-copy wb-link",
                         `aria-live` = "polite", "复制解读")),
    shiny::p(class = "insight-lead", text(lead)),
    lapply(seq_len(min(3L, length(details))), row),
    if (length(details) > 3L) shiny::tags$details(class = "insight-more",
      shiny::tags$summary(sprintf("更多解读（%d 项）", length(details) - 3L)),
      lapply(seq.int(4L, length(details)), row)),
    if (nzchar(text(note))) shiny::p(class = "insight-note", text(note)))
  # Keep the same text for Word without scraping HTML or depending on
  # whether the user has opened a tab or expanded its details.
  attr(card, "ggnv_insight") <- list(title = text(title), lead = text(lead), details = details,
                                      note = text(note), context = text(context))
  card
}
