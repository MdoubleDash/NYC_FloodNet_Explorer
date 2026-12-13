here::i_am("EDA/11_trim_app_data.R")
library(dplyr)

# Cuts data-raw/app_full/ down to what the app uses and writes App/data/.
# A few things are computed here so the app starts faster: ARI per duration, site stats, daily citywide rain.

in_dir <- here::here("data-raw", "app_full")
out_dir <- here::here("App", "data")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
rd <- \(f) readRDS(file.path(in_dir, paste0(f, ".rds")))
meta <- rd("meta"); t0 <- meta$t0; tz <- meta$tz
hour_index <- \(t) as.integer(floor((as.numeric(t) - as.numeric(t0)) / 3600)) + 1L
hour_time <- \(i) .POSIXct(as.numeric(t0) + (i - 1) * 3600, tz = tz)

sensors <- rd("sensors"); sites <- rd("sites"); tide <- rd("tide"); storm_grid <- rd("storm_grid")

# ARI for each duration the app offers, same rule as 06_prep.R
ari_durs <- c(1, 3, 6, 24)
ari_ref <- rd("ari")
ari_by_duration <- function(ev, cell, atlas, empirical, cell_years, durs) {
  out <- sapply(durs, \(d) {
    x <- ev[[paste0("rain_", d, "h")]]
    m <- empirical[[as.character(d)]]
    res <- pmin(cell_years / (length(m) - findInterval(x, m, left.open = TRUE)), 1)
    a <- atlas[atlas$hours == d, ]
    a <- split(a, a$cell)
    for (k in split(seq_along(cell), cell)) {
      ak <- a[[cell[k[1]]]]
      ak <- ak[order(ak$ari), ]
      hi <- k[!is.na(x[k]) & x[k] >= ak$depth_in[ak$ari == 1]]
      if (length(hi)) res[hi] <- exp(approx(ak$depth_in, log(ak$ari), x[hi], rule = 2)$y)
    }
    res[is.na(x) | x <= 0] <- NA
    res
  })
  colnames(out) <- paste0("ari_", durs, "h")
  out
}
events <- rd("events") |>
  mutate(across(c(tide_ft, surge_max_ft, tide_peak_i), unname),
         type = if_else(tidal, "Tidal", "Rain"),
         hour_a = as.integer(floor((as.numeric(start_utc) - as.numeric(t0)) / 3600)) + 2L,
         hour_b = as.integer(ceiling((as.numeric(end_utc) - as.numeric(t0)) / 3600)) + 1L,
         month = as.integer(format(date, "%m"))) |>
  left_join(select(sites, site_id, site), by = "site_id") |>
  left_join(select(sensors, sensor_id, sensor), by = "sensor_id")
events <- bind_cols(events, as_tibble(ari_by_duration(events, sensors$cell[match(events$sensor_id, sensors$sensor_id)],
                                                      ari_ref$atlas, ari_ref$empirical, ari_ref$cell_years, ari_durs)))

# Site stats for Hotspots and Flood types
med <- \(x) if (all(is.na(x))) NA_real_ else median(x, na.rm = TRUE)
share <- \(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
site_stats <- events |>
  summarize(depth_p90 = quantile(depth_in, 0.9), over4_share = mean(depth_in >= 4), drain_med = med(drain_min),
            duration_max = max(duration_min), rain1_med = med(rain_1h), rain24_med = med(rain_24h),
            ari1_share = share(ari >= 1), city_rain_med = med(city_rain_1h), tidal_share = mean(tidal),
            dry_share = share(rain_6h < 0.05), tide_med = med(tide_ft), surge_med = med(surge_ft), surge_top = suppressWarnings(max(surge_max_ft, na.rm = TRUE)),
            summer_share = mean(month %in% 6:9), .by = site_id) |>
  mutate(surge_top = if_else(is.finite(surge_top), surge_top, NA))
sites <- sites |>
  mutate(type = if_else(tidal, "Tidal", "Rain"), rate = cut(events_per_year, c(-Inf, 0, 1, 5, Inf), labels = c("None", "Up to 1", "1 to 5", "Over 5")),
         gauge_name = unname(setNames(tide$gauges$name, tide$gauges$gauge)[noaa_gauge])) |>
  left_join(site_stats, by = "site_id") |>
  arrange(desc(events_per_year))

# The Storms tab only needs hourly rain, tide and wind in the 49 hours around each storm day
windows <- sort(unique(unlist(lapply(unique(storm_grid$storm), \(d) hour_index(as.POSIXct(paste(d - 1, "12:00"), tz = "UTC")) + 0:48))))
rain_city <- rd("rain")$city
city_daily <- rain_city |>
  mutate(date = as.Date(hour_time(i) - 3600, tz = tz)) |>
  summarize(rain = sum(rain_city_in, na.rm = TRUE), peak = suppressWarnings(max(rain_city_in, na.rm = TRUE)), .by = date) |>
  filter(date >= as.Date("2020-10-14"), date <= meta$pulled) |>
  mutate(peak = if_else(is.finite(peak), peak, NA))
airports <- rd("airports")$hourly |>
  filter(station %in% c("JFK", "LGA", "EWR"), i %in% windows) |>
  select(station, i, wind_mph, gust_mph, dir_deg)

keep <- list(
  sensors = c("sensor_id", "sensor", "installed", "removed", "lat", "lon"),
  sites = c("site_id", "site", "borough", "tidal", "type", "lat", "lon", "n_sensors", "installed", "removed", "ground_in", "gauge", "gauge_name",
            names(sites)[startsWith(names(sites), "map_")], "sensor_years", "events", "events_per_year", "rate", "depth_med", "depth_p90", "depth_max",
            "over4_share", "duration_med", "duration_max", "drain_med", "rain1_med", "rain24_med", "storm_ari_med", "ari1_share", "city_rain_med",
            "tidal_share", "dry_share", "summer_share", "tide_med", "surge_med", "surge_top", "last_event"),
  events = c("event_id", "sensor_id", "sensor", "site_id", "site", "type", "tidal", "start", "end", "date", "month", "hour_a", "hour_b",
             "depth_in", "to_peak_min", "drain_min", "duration_min", paste0("rain_", ari_durs, "h"), "ari", paste0("ari_", ari_durs, "h"),
             "tide_ft", "surge_ft", "surge_max_ft", "wind_mph"),
  storm_days = c("date", "sensors", "events", "tidal_events", "rain_events", "ari_max", "surge_ft", "surge_max_ft", "wind_max_mph", "gust_max_mph")
)
pick <- \(d, nm) { miss <- setdiff(keep[[nm]], names(d)); if (length(miss)) stop(nm, " lacks ", paste(miss, collapse = ", ")); d[keep[[nm]]] }

out <- list(
  meta = meta,
  sensors = pick(sensors, "sensors"),
  sites = pick(sites, "sites"),
  site_year = rd("site_year"),
  events = pick(events, "events"),
  series = rd("series"),
  storm_days = pick(rd("storm_days"), "storm_days"),
  rain = list(city = filter(rain_city, i %in% windows) |> select(i, rain_city_in, rain_city_max_in), daily = city_daily),
  grid = select(rd("grid")$cells, grid, lat, lon),
  storm_grid = storm_grid,
  tide = list(gauges = tibble(gauge = tide$gauges$gauge, name = tide$gauges$name), hourly = filter(tide$hourly, i %in% windows) |> select(gauge, i, level_ft, surge_ft)),
  airports = airports
)
stopifnot(length(out$series) == max(out$events$event_id))

old <- list.files(out_dir, "\\.rds$", full.names = TRUE)
before <- sum(file.size(old))
invisible(file.remove(old))
for (f in names(out)) saveRDS(out[[f]], file.path(out_dir, paste0(f, ".rds")), compress = "xz")
files <- list.files(out_dir, "\\.rds$", full.names = TRUE)
sizes <- tibble(file = basename(files), MB = round(file.size(files) / 1e6, 2))
print(sizes)
cat("App/data:", round(before / 1e6, 2), "MB before,", round(sum(file.size(files)) / 1e6, 2), "MB now\n")
