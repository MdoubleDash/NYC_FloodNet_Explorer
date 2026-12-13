here::i_am("EDA/07_fetch_airports.R")
library(dplyr)
library(httr2)

# Hourly airport reports from the Iowa Environmental Mesonet: Central Park, JFK, LaGuardia and Newark

out <- here::here("data-raw", "airports")
dir.create(out, showWarnings = FALSE)
first <- as.Date("2020-10-01")
until <- Sys.Date()
ids <- c("NYC", "JFK", "LGA", "EWR")

iem <- \(url, ...) request(url) |> req_url_query(...) |> req_throttle(1 / 2) |> req_retry(max_tries = 5) |> req_perform()

f <- file.path(out, "stations.csv")
if (!file.exists(f)) {
  lapply(c("NY_ASOS", "NJ_ASOS"), \(n) {
    j <- iem(paste0("https://mesonet.agron.iastate.edu/geojson/network/", n, ".geojson")) |> resp_body_string() |> jsonlite::fromJSON()
    xy <- do.call(rbind, j$features$geometry$coordinates)
    tibble(station = j$features$properties$sid, name = j$features$properties$sname, lat = xy[, 2], lon = xy[, 1])
  }) |>
    bind_rows() |>
    filter(station %in% ids) |>
    arrange(match(station, ids)) |>
    readr::write_csv(f)
}

years <- seq(as.integer(format(first, "%Y")), as.integer(format(until, "%Y")))
num <- \(x) as.numeric(if_else(x == "T", "0.001", na_if(x, "M")))
for (s in ids) {
  f <- file.path(out, paste0(s, ".csv"))
  if (file.exists(f)) next
  lapply(years, \(y) {
    a <- max(as.Date(paste0(y, "-01-01")), first); b <- min(as.Date(paste0(y + 1, "-01-01")), until + 1)
    iem("https://mesonet.agron.iastate.edu/cgi-bin/request/asos.py", station = s,
        data = c("p01i", "sknt", "drct", "gust", "mslp", "tmpf"),
        year1 = format(a, "%Y"), month1 = format(a, "%m"), day1 = format(a, "%d"),
        year2 = format(b, "%Y"), month2 = format(b, "%m"), day2 = format(b, "%d"),
        tz = "Etc/UTC", format = "onlycomma", report_type = 3, .multi = "explode") |>
      resp_body_string() |>
      I() |>
      readr::read_csv(show_col_types = FALSE, col_types = readr::cols(.default = "c"))
  }) |>
    bind_rows() |>
    transmute(station, valid_utc = valid, across(c(p01i, sknt, drct, gust, mslp, tmpf), num)) |>
    distinct() |>
    readr::write_csv(f)
}

# Key each report to the hour it ends (the 00:51 report covers the hour ending 01:00)

hourly <- lapply(ids, \(s) readr::read_csv(file.path(out, paste0(s, ".csv")), col_types = readr::cols(station = "c", valid_utc = "T", .default = "d"))) |>
  bind_rows() |>
  mutate(time_utc = lubridate::ceiling_date(valid_utc, "hour", change_on_boundary = FALSE)) |>
  arrange(station, valid_utc) |>
  summarize(across(c(p01i, sknt, drct, gust, mslp, tmpf), last), .by = c(station, time_utc)) |>
  transmute(station, time_utc = format(time_utc, "%Y-%m-%d %H:%M"), rain_in = p01i,
            wind_mph = round(sknt * 1.15078, 1), gust_mph = round(gust * 1.15078, 1), dir_deg = drct, mslp_mb = mslp, temp_f = tmpf)
readr::write_csv(hourly, file.path(out, "hourly.csv"))
print(summarize(hourly, from = min(time_utc), to = max(time_utc), hours = n(), rain_na = sum(is.na(rain_in)), wind_na = sum(is.na(wind_mph)), .by = station))
