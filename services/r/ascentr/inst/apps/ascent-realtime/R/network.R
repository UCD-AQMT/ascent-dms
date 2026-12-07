
networkUI <- function(id, date = NULL) {
  
  ns <- NS(id)
  
  page_fillable(
    layout_column_wrap(
      width = 1/8,
      selectInput(ns("parameter"), "Parameter", choices = grouped_parameters),
      dateInput(ns("date"), "Date", min = minimum_date, value = date),
      actionButton(ns("prev"), "< Prev", class = "btn-sm"),
      actionButton(ns("nextdt"), "Next >", class = "btn-sm"),
      p("Data are preliminary and unvalidated. All data displayed in local time.")
    ),
    layout_column_wrap(
      width = NULL,
      style = css(grid_template_columns = "3fr 5fr"),
      layout_column_wrap(
        width = 1,
        card(
          max_height = "400px",
          plotOutput(ns("map"))
        ),
        card(
          max_height = "400px",
          plotOutput(ns("historical"))
        )
      ),
      card(
        checkboxInput(ns("free_y"), "Independent y-scales", value = FALSE),
        plotOutput(ns("ts")),
        full_screen = TRUE
      )
    )
  )
  
}
networkServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    
    
    # background maps
    # (basemap and map_coords are loaded once in global.R)
    coords <- map_coords
    xdim <- 800
    ydim <- 450

    
    
    # Date navigation
    observeEvent(input$prev, {
      dt <- input$date - lubridate::days(1)
      updateDateInput(session, "date", value = dt)
    })
    
    observeEvent(input$nextdt, {
      dt <- input$date + lubridate::days(1)
      updateDateInput(session, "date", value = dt)
    })
    
    units <- reactive({
      
      p <- input$parameter
      if (p == "total_concentration") {
        u <- expression("#"/cm^3)
      } else if (p %in% c("mean", "median", "geo_mean")) {
        u <- "nm"
      } else if (p == "geo_std_dev") {
        u <- "unitless"
      } else if (nchar(p) <= 2) {
        # elemental symbol
        u <- expression(ng/m^3)
      } else if (substr(p, 1, 2) == "BC") {
        # Aethalometer
        u <- expression(mu*g/m^3)
      } else {
        # ACSM
        u <- expression(mu*g/m^3)
      }
    })
    
    instrument <- reactive({
      names(which(sapply(grouped_parameters, 
                         \(x) input$parameter %in% x)))
    }) 
    
    plot_data <- reactive({
      
      # Get a wider range of data make sure we have all hours in local time
      min_date <- input$date
      max_date <- input$date + 2
      
      if (instrument() == "ACSM") {
        
        df <- tbl(con, I("acsm.sample_analysis")) |>
          select(sample_analysis_id=id, start_date, site_number) |>
          inner_join(select(tbl(con, I("acsm.mass_loadings")),
                            sample_analysis_id, value=input$parameter),
                     by = "sample_analysis_id") |>
          inner_join(select(tbl_sites, site_number, site_code, site_name, timezone),
                     by = "site_number") |>
          filter(start_date >= min_date,
                 start_date <= max_date) |>
          collect() |>
          rename(date_utc=start_date)
        
      }
      
      if (instrument() == "Xact") {
      
        df <- tbl(con, I("xact.raw_measurements")) |>
          select(-id, -site_record_id, -site_number) |>
          inner_join(select(tbl(con, I("xact.sample_analysis")),
                            sample_analysis_id=id, sample_datetime, site_number, sample_type),
                     by = "sample_analysis_id") |>
          inner_join(select(tbl_sites, site_number, site_code, site_name, timezone),
                     by = "site_number") |>
          filter(sample_type == 1,
                 element == !!input$parameter,
                 sample_datetime >= min_date,
                 sample_datetime <= max_date) |>
          collect() |>
          rename(date_utc=sample_datetime)
        df
        
      }
      
      if (instrument() == "SMPS") {
        
        df <- tbl(con, I("smps.sample_analysis")) |>
          inner_join(select(tbl_sites, site_code, site_number, site_name, timezone), 
                     by = "site_number") |>
          filter(sample_start >= min_date,
                 sample_start <= max_date) |>
          select(site_code, site_name, date_utc=sample_start, timezone, total_concentration, mean, 
                 median, geo_mean, geo_std_dev) |>
          collect()
        
        df <- df |>
          tidyr::pivot_longer(total_concentration:geo_std_dev, names_to = "param") |>
          filter(param == input$parameter)
        
      }
      
      if (instrument() == "AE33") {
        
        flux_query <- glue::glue('from(bucket: "measurements") |> ',
                                 'range(start: {strftime(min_date, format = "%FT%TZ", tz = "UTC")},',
                                 'stop: {strftime(max_date, format = "%FT%TZ", tz = "UTC")}) |> ',
                                 'filter(fn: (r) => r._field == "{input$parameter}") |> ',
                                 'drop(columns: ["_start", "_stop"]) |> ',
                                 'aggregateWindow(every: 15m, fn: mean)')
        
        df_list <- ae33_con$query(flux_query)
        shiny::validate(need(!is.null(df_list), "No data in time period"))
       
        df <- df_list |>
          purrr::list_rbind() |>
          select(date_utc=time, influx_site=`_measurement`, value=`_value`) |>
          filter(!is.na(value)) |>
          inner_join(influx_sites, by = "influx_site") |>
          inner_join(select(tbl_sites, site_code, site_number, site_name, timezone), 
                     by = "site_code", copy = TRUE)
        
      }
      
      shiny::validate(need(nrow(df) > 0, "No data for time period"))
    
      # Trim to local time - have to split into data frames by tz because date vector has
      # a single timezone attribute for the whole vector. split, apply timezone, then
      # force to pretend UTC
      df_list <- split(df, ~timezone)
      df <- purrr::map2(names(df_list), df_list, 
                        \(x, y) mutate(y, 
                                       local_time = lubridate::with_tz(date_utc, tzone = x),
                                       local_utc = lubridate::force_tz(local_time, "UTC"))) |>
        purrr::list_rbind() |>
        filter(local_utc >= input$date,
               local_utc < input$date + 1)

    }) |>
      bindCache(input$parameter, input$date, cache_bucket())
    
    map_data <- reactive({
      
      df <- plot_data() |>
        summarise(value = mean(value, na.rm = TRUE),
                  .by = site_code)
    
      df <- df |>
        left_join(coords, by = c("site_code"="Site")) |>
        mutate(x1 = x / xdim,
               y1 = 1 - (y / ydim))
      
    })
    
    historical_month <- reactive({
      as.Date(paste(historical_year, lubridate::month(input$date), "01", sep = "-"))
    })
    
    # Monthly medians from a historical year; cached so day changes within a
    # month (or revisiting a parameter) do not requery
    historical_data <- reactive({
      
      min_date <- historical_month()
      max_date <- lubridate::rollforward(min_date, roll_to_first = TRUE)
      
      if (instrument() == "ACSM") {
        
        df <- tbl(con, I("acsm.sample_analysis")) |>
          select(sample_analysis_id=id, start_date, site_number) |>
          inner_join(select(tbl(con, I("acsm.mass_loadings")),
                            sample_analysis_id, value=input$parameter),
                     by = "sample_analysis_id") |>
          inner_join(select(tbl_sites, site_number, site_code),
                     by = "site_number") |>
          filter(start_date >= min_date,
                 start_date <= max_date) |>
          summarise(value = median(value, na.rm = TRUE),
                    .by = c(site_code)) |>
          collect() 
        
      }
      
      if (instrument() == "Xact") {
        
        df <- tbl(con, I("xact.raw_measurements")) |>
          select(-id, -site_record_id, -site_number) |>
          inner_join(select(tbl(con, I("xact.sample_analysis")),
                            sample_analysis_id=id, sample_datetime, site_number, sample_type),
                     by = "sample_analysis_id") |>
          inner_join(select(tbl_sites, site_number, site_code),
                     by = "site_number") |>
          filter(sample_type == 1,
                 element == !!input$parameter,
                 sample_datetime >= min_date,
                 sample_datetime <= max_date) |>
          summarise(value = median(value, na.rm = TRUE),
                    .by = c(site_code)) |>
          collect() 
        
      }
      
      if (instrument() == "SMPS") {
        df <- tbl(con, I("smps.sample_analysis")) |>
          inner_join(select(tbl_sites, site_code, site_number, site_name, timezone), 
                     by = "site_number") |>
          filter(sample_start >= min_date,
                 sample_start <= max_date) |>
          select(site_code, site_name, value=!!input$parameter) |>
          summarise(value = median(value, na.rm = TRUE),
                    .by = c(site_code)) |>
          collect()

      }
      
      if (instrument() == "AE33") {
        
        flux_query <- glue::glue('from(bucket: "measurements") |> ',
                                 'range(start: {strftime(min_date, format = "%FT%TZ", tz = "UTC")},',
                                 'stop: {strftime(max_date, format = "%FT%TZ", tz = "UTC")}) |> ',
                                 'filter(fn: (r) => r._field == "{input$parameter}") |> ',
                                 'drop(columns: ["_start", "_stop"]) |> ',
                                 'aggregateWindow(every: 1mo, fn: median)')
        
        df_list <- ae33_con$query(flux_query)
        shiny::validate(need(!is.null(df_list), "No data in time period"))
        
        df <- df_list |>
          purrr::list_rbind() |>
          select(date_utc=time, influx_site=`_measurement`, value=`_value`) |>
          filter(!is.na(value)) |>
          inner_join(influx_sites, by = "influx_site") |>
          inner_join(select(tbl_sites, site_code, site_number, site_name, timezone), 
                     by = "site_code", copy = TRUE)
        
      }
      
      df
      
    }) |>
      bindCache(input$parameter, historical_month())
    
    # to get shared scales between the two maps
    scale_range <- reactive({
      
      d1 <- map_data()
      d2 <- historical_data()
      c(min(d1$value, d2$value, na.rm = TRUE), max(d1$value, d2$value, na.rm = TRUE))
      
    })
    
    
    output$map <- renderPlot({

      df <- map_data()

      title_txt <- paste0(input$parameter, " - 24-hr average - ", input$date)

      ggplot(df, aes(x = x1, y = y1, color = value)) +
        background_image(basemap) +
        geom_point(size = 7) +
        scale_color_viridis_c(limits = scale_range()) +
        scale_x_continuous(limits = c(0, 1), expand = 0) +
        scale_y_continuous(limits = c(0, 1), expand = 0) +
        labs(color = units(),
             subtitle = title_txt) +
        theme(panel.grid = element_blank(),
              axis.title = element_blank(),
              axis.text = element_blank())

    }) |>
      bindCache(input$parameter, input$date, cache_bucket())
    
    output$historical <- renderPlot({
      
      df <- historical_data()
      
      df <- df |>
        left_join(coords, by = c("site_code"="Site")) |>
        mutate(x1 = x / xdim,
               y1 = 1 - (y / ydim))
      
      month <- historical_month()
      
      title_txt <- paste0(input$parameter, " - historical monthly median - ", 
                          lubridate::month(month, label = TRUE), " ", lubridate::year(month))
      
      ggplot(df, aes(x = x1, y = y1, color = value)) +
        background_image(basemap) +
        geom_point(size = 7) +
        scale_color_viridis_c(limits = scale_range()) +
        scale_x_continuous(limits = c(0, 1), expand = 0) +
        scale_y_continuous(limits = c(0, 1), expand = 0) +
        labs(color = units(),
             subtitle = title_txt) +
        theme(panel.grid = element_blank(),
              axis.title = element_blank(),
              axis.text = element_blank())
      
    }) |>
      bindCache(input$parameter, input$date, cache_bucket())
    
    output$ts <- renderPlot({
      
      df <- plot_data() |>
        mutate(site_name = factor(site_name, levels = site_names$site_name))
      
      shiny::validate(need(nrow(df) > 0, "No data for this time period"))
      
      # Always plot all sites, so add empty records for missing sites
      existing_sites <- unique(df$site_name)
      missing_sites <- site_names |>
        filter(!site_name %in% existing_sites,
               site_number < 99) |>
        pull(site_name)
      
      df_missing <- tibble(site_name = missing_sites,
                           value = NA,
                           local_utc = min(df$local_utc))
        
      # Convert to factor to put in site number order
      df <- bind_rows(df, df_missing) |>
        mutate(site_name = factor(site_name, levels = levels(existing_sites)))
  
      # What instrument is this from
      instrument <- names(which(sapply(grouped_parameters, \(x) input$parameter %in% x)))
      
      x_label = paste("local hour", input$date, sep = " - ")
      
      # pretend all local_times are UTC so we can plot all in the same local time
      g <- ggplot(df, aes(x = local_utc, y = value)) + 
        geom_line() +
        scale_x_datetime(date_labels = "%H", date_breaks = "1 hour", 
                         date_minor_breaks = "1 hour") +
        labs(y = units(),
             x = x_label)
      
      # Because Xact has so few measurements in one day
      if (instrument == "Xact") {
        g <- g + geom_point()
      }
      
      if (input$free_y) {
        g <- g +
          facet_wrap(~site_name, ncol = 2, scales = "free_y", dir = "v")
      } else {
        g <- g +
          facet_wrap(~site_name, ncol = 2, dir = "v")
      }
      
      g

    }) |>
      bindCache(input$parameter, input$date, input$free_y, cache_bucket())

  })
}

# From ggpubr - add a raster background to a ggplot
background_image <- function(raster.img) {
  annotation_raster(raster.img, interpolate = TRUE,
                    xmin = -Inf, xmax = Inf,
                    ymin = -Inf, ymax = Inf
  )
}
