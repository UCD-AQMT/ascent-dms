
function(request) {
  query <- shiny::parseQueryString(request$QUERY_STRING)
  tab_valid <- c("network", "site", "acsm", "ae33", "smps", "xact", "pa")
  tab_init <- if (isTRUE(query$tab %in% tab_valid)) query$tab else "network"
  site_init <- if (isTRUE(query$site %in% site_list)) query$site else site_list[1]

  page_navbar(
    title = tags$a("ASCENT Operations", href = "./",
                   style = "color: inherit; text-decoration: none; font-size: inherit; font-weight: inherit;"),
    id = "tab",
    selected = tab_init,
    header = tagList(
      useBusyIndicators(),
      tags$head(tags$style(HTML(".bslib-value-box .value-box-value {font-size: 1.2rem;}")),
                tags$style(HTML(".bslib-value-box .value-box-showcase {padding: 0rem; font-size: 1rem;}")),
                tags$style(HTML("* {font-size: 0.9rem;}")),
                tags$link(rel = "icon",
                          type = "image/png",
                          href = "ascent-A-500.png")
      )
    ),
    nav_panel("Network", value = "network", networkUI("network")),
    nav_panel("Site View", value = "site", siteUI("site")),
    nav_panel("ACSM", value = "acsm", acsmUI("acsm")),
    nav_panel("AE33", value = "ae33", ae33UI("ae33")),
    nav_panel("SMPS", value= "smps", smpsUI("smps")),
    nav_panel("Xact", value = "xact", xactUI("xact")),
    nav_panel("Purple Air", value = "pa", paUI("pa")),
    #nav_panel("Intercomparison", value = "intercomparison", intercomparisonUI("intercomparison")),
    nav_spacer(),
    nav_item(selectInput("site_all", "", choices = site_list, selected = site_init)),
    nav_item(input_dark_mode(id = "mode"))
  )
}

