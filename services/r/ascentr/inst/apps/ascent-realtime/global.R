
library(shiny)
library(bslib)
library(dplyr)
library(dbplyr)
library(ggplot2)

# future, promises, and pkgload are used with :: in R/download.R (rsconnect
# detects those for deployment), so they aren't attached here. The
# multisession plan is set lazily there too.

# Absolute path to the ascentr package source (this app lives at
# <ascentr>/inst/apps/ascent-realtime). Shiny sets the working directory to
# the app folder before sourcing global.R, and future::multisession workers
# inherit that directory, so a relative path like "./services/r/ascentr/"
# does not resolve inside future_promise(). Use this instead when reloading
# the package namespace in worker processes.
ascentr_root <- normalizePath(file.path(getwd(), "..", "..", ".."))

# Minimum date for data viewing
minimum_date <- "2024-01-01"

# Year for producing historical comparison plots
historical_year <- 2024

# Faster plot rendering/encoding than the default png device
options(shiny.useragg = TRUE)

# Set themes for all plots
# thematic_shiny seems to be breaking ggplot::geom_sf!! Try to make a reprex
thematic::thematic_shiny(font = "auto")
theme_set(theme_minimal(base_size = 18))

# Use a spinner that doesn't bounce the screen
options(spinner.type = 7)

# Connection (dataconnection for production, dataconnection_dev for dev)
datacon <- "dataconnection"
args <- config::get(datacon)
con <- pool::dbPool(RPostgres::Postgres(),
                    dbname = args$dbname,
                    user = args$user,
                    password = args$password,
                    host = args$host,
                    port = args$port
                    )

# Common tables
tbl_sites <- tbl(con, I("common.sites"))

# Keeping the test site for testing - remove on deploy
# One query for all site metadata; reused instead of re-querying per plot
site_names <- tbl_sites |>
  filter(site_code != "Test") |>
  select(site_number, site_code, site_name, timezone) |>
  arrange(site_number) |>
  collect()
site_list <- site_names$site_code

# # Testing provisional site names
# stn <- c("Alaska - Delta Junction", "Washington - Cheeka Peak", 
#          "Los Angeles, CA - Pico Rivera", "Riverside, CA - Rubidoux",
#          "Joshua Tree National Park, CA", "Yellowstone National Park, WY",
#          "Denver, CO - La Casa", "Houston, TX - Liberty",
#          "Pittsburgh, PA - Lawrenceville", "New York City, NY - Queens College",
#          "Atlanta, GA - South DeKalb", "Great Smoky Mountains Nat'l Park, TN - Look Rock")
# site_names$site_name <- stn
### TODO: These names look OK, but this won't work until we do it properly in the db

influx_sites <- tibble(site_code = site_list,
                       influx_site = paste("ae33", site_list, "raw", sep = "_"))

elems <- tbl(con, I("xact.element_params")) |>
  filter(element != "Nb") |>
  arrange(atomic_number) |>
  pull(element)
grouped_parameters <- list(`ACSM` = list("organics"="org", "sulfate"="so4",
                                         "nitrate"="no3", "ammonium"="nh4",
                                         "chloride"="chl"),
                           `AE33` = list("BC_880"="EBC_6", "BC_370"="EBC_1",
                                         "BC_470"="EBC_2", "BC_520"="EBC_3",
                                         "BC_590"="EBC_4", "BC_660"="EBC_5",
                                         "BC_950"="EBC_7"),
                           `SMPS` = list("number_concentration"="total_concentration",
                                         "mean_size"="mean",
                                         "median_size"="median",
                                         "geo_mean_size"="geo_mean",
                                         "geo_std_dev"="geo_std_dev"),
                           `Xact` = elems)  

# This is for influxdb
ae33_con <- influxdbclient::InfluxDBClient$new(url = "https://eastus-1.azure.cloud2.influxdata.com",
                                  token = args$influx_read_token,
                                  org = "ascent")

# Consider moving these into ascentr to make universal
acsm_colors <- c("chl"="violet", "nh4"="goldenrod1", "no3"="dodgerblue",
                 "org"="lightgreen", "so4"="tomato", "Xact (minus S)"="darkgray",
                 "BC"="black")

wavelength_colors <- c(`370`="#610061", `470`="#00a9ff", `520`="#36ff00",
                       `590`="#ffdf00", `660`="#ff0000", `880`="#610000", `950`="#000000")

element_colors_fixed <- c("S"="tomato", "Cl"="violet", "K"="lightgreen", "Al"="#666666",
                    "Ca"="#cccccc", "Fe"="darkred", "Ti"="dodgerblue", "Zn"="gold",
                    "Si"="darkgreen", "Br"="darkblue", "Pd"="#610061")

# Deterministic colors for remaining elements (randomcoloR loads V8, which is
# slow to start and gave different colors every session)
other_elements <- setdiff(elems, names(element_colors_fixed))
element_colors <- c(element_colors_fixed,
                    setNames(scales::hue_pal(l = 60, c = 80)(length(other_elements)),
                             other_elements))

# Static assets: read once per process rather than once per session
basemap <- png::readPNG("./data/basemap5.png")
map_coords <- read.csv("./data/static_map_coords_800x450.csv")

# Cache key component that changes every 10 minutes, so cached "real-time"
# results are never more than 10 minutes stale
cache_bucket <- function(minutes = 10) {
  as.numeric(Sys.time()) %/% (minutes * 60)
}


# Shutdown Chores
onStop(function() {
  pool::poolClose(con)
})

ae33_channels <- tibble(parameter = c("EBC_1", "EBC_2", "EBC_3", "EBC_4", "EBC_5", "EBC_6", "EBC_7"),
                        wavelength = c(370, 470, 520, 590, 660, 880, 950))
