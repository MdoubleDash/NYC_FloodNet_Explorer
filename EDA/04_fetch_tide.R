here::i_am("EDA/04_fetch_tide.R")
library(dplyr)
library(httr2)

env <- Filter(file.exists, c(here::here(".env"), here::here("..", ".env")))[1]
if (!is.na(env)) {
  x <- grep("^USGS_API_KEY=", trimws(readLines(env, warn = FALSE)), value = TRUE)
  if (length(x)) Sys.setenv(USGS_API_KEY = gsub("^[\"']|[\"']$", "", sub("^[^=]+=", "", x[1])))
}

out <- here::here("data-raw", "tide")
dir.create(out, showWarnings = FALSE)
first <- as.Date("2020-10-01")
last <- Sys.Date() - 1

gauges <- tribble(
  ~gauge, ~source, ~name, ~lat, ~lon,
  "8518750", "noaa", "The Battery", 40.70055, -74.01417,
  "8516945", "noaa", "Kings Point", 40.81030, -73.76490,
  "8531680", "noaa", "Sandy Hook", 40.46690, -74.00940,
  "01311850", "usgs", "Jamaica Bay at Inwood", 40.61747, -73.75764,
  "01311875", "usgs", "Rockaway Inlet near Floyd Bennett Field", 40.57419, -73.88550,
  "01376562", "usgs", "Great Kills Harbor", 40.53889, -74.12989
)
readr::write_csv(gauges, file.path(out, "gauges.csv"))

months <- seq(first, last, by = "month")
years <- seq(as.Date(format(first, "%Y-01-01")), last, by = "year")

# NOAA: observed water level (6-minute) and hourly tide predictions, ft NAVD88

noaa <- function(station, product, begin, end, ...) {
  request("https://api.tidesandcurrents.noaa.gov/api/prod/datagetter") |>
    req_url_query(station = station, product = product, begin_date = format(begin, "%Y%m%d"), end_date = format(end, "%Y%m%d"),
                  datum = "NAVD", units = "english", time_zone = "gmt", format = "csv", application = "data608_story", ...) |>
    req_throttle(2 / 1) |>
    req_retry(max_tries = 3) |>
    req_perform() |>
    resp_body_string() |>
    I() |>
    readr::read_csv(show_col_types = FALSE, col_types = readr::cols(.default = "c"))
}

for (g in filter(gauges, source == "noaa")$gauge) {
  f <- file.path(out, paste0(g, "_observed.csv"))
  if (!file.exists(f)) {
    lapply(months, \(m) noaa(g, "water_level", m, min(seq(m, by = "month", length.out = 2)[2] - 1, last))) |>
      bind_rows() |>
      transmute(time_utc = `Date Time`, level_ft = as.numeric(`Water Level`)) |>
      readr::write_csv(f)
  }
  f <- file.path(out, paste0(g, "_predicted.csv"))
  if (!file.exists(f)) {
    lapply(years, \(y) noaa(g, "predictions", max(y, first), min(seq(y, by = "year", length.out = 2)[2] - 1, last), interval = "h")) |>
      bind_rows() |>
      transmute(time_utc = `Date Time`, predicted_ft = as.numeric(Prediction)) |>
      readr::write_csv(f)
  }
}

# USGS: estuary water level (parameter 62620, ft NAVD88, 6-minute), one month per request.
# The old waterservices.usgs.gov endpoint kept returning 503, so this uses the newer API.

for (g in filter(gauges, source == "usgs")$gauge) {
  f <- file.path(out, paste0(g, "_observed.csv"))
  if (!file.exists(f)) {
    lapply(months, \(m) {
      request("https://api.waterdata.usgs.gov/ogcapi/v1/collections/continuous/items") |>
        req_url_query(monitoring_location_id = paste0("USGS-", g), parameter_code = "62620", f = "csv", limit = 10000,
                      time = paste0(format(m), "T00:00:00Z/", format(seq(m, by = "month", length.out = 2)[2]), "T00:00:00Z")) |>
        req_headers(`X-Api-Key` = if (nzchar(Sys.getenv("USGS_API_KEY"))) Sys.getenv("USGS_API_KEY")) |>
        req_throttle(2 / 1) |>
        req_retry(max_tries = 5, max_seconds = 3 * 3600) |>
        req_perform() |>
        resp_body_string() |>
        I() |>
        readr::read_csv(show_col_types = FALSE, col_types = readr::cols(.default = "c"))
    }) |>
      bind_rows() |>
      transmute(time_utc = format(as.POSIXct(substr(time, 1, 16), tz = "UTC"), "%Y-%m-%d %H:%M"),
                level_ft = as.numeric(value), series = time_series_id, approval = approval_status) |>
      readr::write_csv(f)
  }
}
