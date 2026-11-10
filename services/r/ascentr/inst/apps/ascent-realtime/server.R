
shinyServer(function(input, output, session) {
  
  
  # bs_themer()

  # Share the date between the Network and Site View tabs
  observeEvent(input[["network-date"]], {
    req(input[["network-date"]])
    if (!identical(input[["network-date"]], input[["site-date"]])) {
      updateDateInput(session, "site-date", value = input[["network-date"]])
    }
  })
  observeEvent(input[["site-date"]], {
    req(input[["site-date"]])
    if (!identical(input[["site-date"]], input[["network-date"]])) {
      updateDateInput(session, "network-date", value = input[["site-date"]])
    }
  })

  # Keep the address bar in sync with the current tab, site (Site View) and date
  observeEvent(list(input$tab, input[["site-site"]], input[["network-date"]]), {
    req(input$tab)
    params <- list(tab = input$tab)
    if (input$tab == "site") params$site <- input[["site-site"]]
    if (input$tab %in% c("network", "site")) params$date <- input[["network-date"]]
    params <- Filter(Negate(is.null), params)
    qs <- paste0("?", paste(names(params),
                            vapply(params, \(v) utils::URLencode(as.character(v), reserved = TRUE), ""),
                            sep = "=", collapse = "&"))
    updateQueryString(qs, mode = "replace")
  }, ignoreInit = TRUE)
  
  network <- networkServer("network")
  site <- siteServer("site")
  download <- downloadServer("download")
  
})
