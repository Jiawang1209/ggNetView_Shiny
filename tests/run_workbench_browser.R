# Browser regression test for the current workbench. Run at the checkout root.
# Uses an isolated Chrome session and never writes to the user's browser profile.
main <- function() {
  port <- httpuv::randomPort()
  logs <- tempfile()
  server <- callr::r_bg(function(port) {
    shiny::runApp(".", host = "127.0.0.1", port = port, launch.browser = FALSE)
  }, args = list(port = port), stdout = logs, stderr = logs, user_profile = FALSE)
  on.exit(server$kill(), add = TRUE)
  wait_until <- function(check, label, timeout = 45) {
    start <- Sys.time()
    repeat {
      if (isTRUE(check())) return(invisible(TRUE))
      if (!server$is_alive() || as.numeric(difftime(Sys.time(), start, units = "secs")) > timeout) {
        stop(label, "\n", paste(tail(readLines(logs, warn = FALSE), 20), collapse = "\n"))
      }
      Sys.sleep(0.08)
    }
  }
  wait_until(function() any(grepl("Listening on", readLines(logs, warn = FALSE))), "App startup")
  browser <- chromote::ChromoteSession$new()
  on.exit(browser$close(), add = TRUE)
  js <- function(code) {
    result <- browser$Runtime$evaluate(code, returnByValue = TRUE)
    if (!is.null(result$exceptionDetails)) stop(code, "\n", result$exceptionDetails$exception$description)
    result$result$value
  }
  ready <- function(condition) wait_until(function() js(paste0("Boolean(", condition, ")")), condition)
  click <- function(selector) {
    expr <- sprintf("document.querySelector(%s)", jsonlite::toJSON(selector, auto_unbox = TRUE))
    ready(expr)
    js(paste0(expr, ".click()"))
  }
  viewport <- function(width) {
    browser$Emulation$setDeviceMetricsOverride(width = as.integer(width), height = 900L,
                                               deviceScaleFactor = 1, mobile = FALSE)
  }
  viewport(1440)
  browser$Page$navigate(sprintf("http://127.0.0.1:%d", port))
  ready("document.querySelector('.layout-tile[aria-pressed=true]') && document.querySelector('.module-bars button')")
  ready("document.querySelector('.wb-brand .wb-logo')?.naturalWidth===192")
  stopifnot(js("(() => {
    const link = document.querySelector('.wb-brand')
    const logo = link.querySelector('img').getBoundingClientRect()
    const rail = document.querySelector('.wb-rail').getBoundingClientRect()
    return !link.textContent.trim() && !!link.getAttribute('aria-label') &&
      logo.height >= 110 && Math.abs(logo.x + logo.width/2 - rail.x - rail.width/2) < 1
  })()"))
  stopifnot(js("document.querySelector('link[rel=icon]').getAttribute('href')") == "ggnetview-icon-96.png")
  stopifnot(js("document.querySelectorAll('.wb-rail nav a').length") == 14,
            js("document.querySelectorAll('#page_visual_lab input').length") == 0)
  click(".module-bars button")
  ready("document.querySelector('.module-bars button.chosen')")
  click(".module-bars button.chosen")
  toggle_theme <- function() js("document.querySelector('#color_mode').shadowRoot.querySelector('button').click()")
  toggle_theme()
  ready("document.documentElement.dataset.bsTheme==='dark'")
  toggle_theme()
  ready("document.documentElement.dataset.bsTheme==='light'")
  click("[data-layout=star]")
  ready("document.querySelector('[data-layout=star]').getAttribute('aria-pressed')==='true'")
  click("#landing-edit")
  ready("document.querySelector('#visual_lab-plot img')?.naturalWidth > 0")
  stopifnot(js("document.querySelector('#visual_lab-layout').value") == "star")
  stopifnot(js("document.querySelector('#visual_lab-palette').value") == "logo")
  click("#visual_lab-draw")
  ready("document.querySelector('#visual_lab-status')?.textContent.includes('已保存')")
  ready("document.querySelector('#visual_lab-download_pdf')?.getAttribute('href')")
  visit <- function(id) {
    click(sprintf('.wb-rail a[href="#%s"]', id))
    ready(sprintf("location.hash==='#%s'", id))
    if (id != "landing") ready(sprintf("document.querySelector('#page_%s > *')", id))
    ready("!document.documentElement.classList.contains('shiny-busy')")
  }
  visit("gallery")
  click("#gallery-start_example")
  ready("document.getElementById('graph_builder-source_id')?.selectedOptions[0]?.textContent.includes('gallery_matrix')")
  click("#graph_builder-build")
  ready("document.getElementById('graph_builder-result')?.textContent.includes('已构建')")
  visit("landing")
  ready("document.querySelector('#landing-graph_id').selectedOptions[0]?.textContent.includes('network_graph')")
  visit("zipi_results")
  ready("document.getElementById('zipi_results-module_col')?.value==='Modularity'")
  click("#zipi_results-calculate_zipi")
  ready("document.querySelector('#zipi_results-zipi_plot img')?.naturalWidth > 0")
  ready("document.querySelector('#zipi_results-role_insight .insight-lead')?.textContent.length > 0")
  visit("topology_results")
  ready("document.querySelector('#topology_results-graph_id')?.selectedOptions[0]?.textContent.includes('network_graph')")
  click("#topology_results-calculate")
  ready("document.querySelector('#topology_results-topology_insight .insight-context')?.textContent.includes('network_graph')")
  ready("document.querySelector('#topology_results-topology_insight .insight-copy')")
  click("#topology_results-topology_view input[value=raw]")
  ready("document.querySelector('#topology_results-topology')?.textContent.includes('Target_network')")
  stopifnot(js("!document.querySelector('#topology_results-topology_insight').offsetWidth"))
  click("#topology_results-topology_view input[value=guide]")
  ready("document.querySelector('#topology_results-topology')?.textContent.includes('指标含义')")
  visit("export_center")
  ready("document.querySelector('#export_center-report_count')?.textContent.includes('4 步')")
  ready("document.querySelector('#export_center-report_graph')?.selectedOptions[0]?.textContent.includes('network_graph')")
  ready("document.querySelector('#export_center-download_graph_obj')?.getAttribute('href')")
  ready("document.querySelector('#export_center-download_results')?.getAttribute('href')")
  if (all(vapply(c("officer", "flextable", "ragg", "zip"), function(x) nzchar(system.file(package = x)), logical(1)))) {
    for (id in c("bundle", "report", "code")) {
      ready(sprintf("document.querySelector('#export_center-download_%s')?.getAttribute('href')", id))
    }
  }
  ids <- unlist(js("Array.from(document.querySelectorAll('.wb-rail nav a'), a => a.hash.slice(1))"))
  for (width in c(1440L, 390L)) {
    viewport(width)
    ready("Array.from(document.querySelectorAll('.wb-logo')).filter(el => el.offsetWidth && el.naturalWidth===192).length===1")
    for (id in ids) {
      visit(id)
      Sys.sleep(.22)
      errors <- js("Array.from(document.querySelectorAll('.tab-pane.active .shiny-output-error:not(.shiny-output-error-validation)'), el=>el.textContent).filter(Boolean)")
      if (length(errors)) stop(id, ": ", paste(errors, collapse = " / "))
      if (isTRUE(js("document.documentElement.scrollWidth > innerWidth + 2"))) stop("Overflow: ", id, " at ", width)
      if (id != "manual") stopifnot(isTRUE(js("document.querySelector('.shiny-disconnected-overlay')===null")))
    }
  }
  cat("Browser checks passed at 1440 and 390 pixels, including first visit, plot, build, Zi-Pi, topology readings, exports and navigation.\n")
}
main()
