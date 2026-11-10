
function(request) {
  query <- shiny::parseQueryString(request$QUERY_STRING)
  tab_valid <- c("network", "site", "download")
  tab_init <- if (isTRUE(query$tab %in% tab_valid)) query$tab else "network"
  site_init <- if (isTRUE(query$site %in% site_names$site_name)) query$site else NULL
  date_init <- suppressWarnings(as.Date(query$date))
  if (length(date_init) != 1 || is.na(date_init) ||
      date_init < as.Date(minimum_date) || date_init > Sys.Date() + 1) {
    date_init <- NULL
  }
  
  page_navbar(
    title = tags$a("ASCENT Preliminary Data", href = "./",
                   style = "color: inherit; text-decoration: none; font-size: inherit; font-weight: inherit;"),
    id = "tab",
    selected = tab_init,
    header = tagList(
      useBusyIndicators(),
      shinyjs::useShinyjs(),
      tags$head(tags$style(HTML(".bslib-value-box .value-box-value {font-size: 1.2rem;}")),
                tags$style(HTML(".bslib-value-box .value-box-showcase {padding: 0rem; font-size: 1rem;}")),
                tags$style(HTML("* {font-size: 0.9rem;}")),
                tags$link(rel = "icon",
                          type = "image/png",
                          href = "ascent-A-500.png"),
                includeHTML("www/google-analytics.html"))
    ),
    nav_panel("Network", value = "network", networkUI("network", date = date_init)),
    nav_panel("Site View", value = "site", siteUI("site", selected = site_init, date = date_init)),
    nav_panel("Download", value = "download", downloadUI("download")),
    nav_item(input_dark_mode(id = "mode"))
  )
}

