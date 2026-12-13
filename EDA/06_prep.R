here::i_am("EDA/06_prep.R")
library(dplyr)

# Joins everything into data-raw/app_full/*.rds. 11_trim_app_data.R then cuts it down for the app.

raw_dir <- here::here("data-raw")
out_dir <- here::here("data-raw", "app_full")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
tz <- "America/New_York"
pulled <- as.Date(file.mtime(file.path(raw_dir, "events.csv")))
t0 <- as.POSIXct("2020-10-01 00:00", tz = "UTC")
hour_index <- \(t, f = floor) as.integer(f(as.numeric(difftime(t, t0, units = "hours")))) + 1L  # hour i starts at t0 + (i - 1) h
durations <- c(1, 2, 3, 6, 12, 24)

# Sensors, sites, events

sensors <- readr::read_csv(file.path(raw_dir, "sensors.csv"), show_col_types = FALSE) |>
  transmute(
    sensor_id = `Sensor ID`, sensor = `Sensor Name`, borough = Borough,
    tidal = `Tidally Influenced` == "Yes",
    installed = as.Date(`Date Installed`, "%m/%d/%Y"),
    removed = as.Date(`Date Removed`, "%m/%d/%Y"),
    lat = Latitude, lon = Longitude,
    ground_in = `Sensor Ground Height Above Local Low Point (inches)`
  ) |>
  left_join(readr::read_csv(file.path(raw_dir, "sensor_cells.csv"), show_col_types = FALSE), by = "sensor_id")

xy <- cbind(sensors$lat * 111320, sensors$lon * 111320 * cos(40.7 * pi / 180))
sensors <- sensors |>
  mutate(site_id = hclust(dist(xy), "single") |> cutree(h = 55)) |>
  mutate(n_sensors = n(), site = sensor[which.max(installed)], .by = site_id) |>
  mutate(site = if_else(n_sensors > 1, sub(" \\(?\\d\\)?$", "", site), site))

raw <- readr::read_csv(file.path(raw_dir, "events.csv"), show_col_types = FALSE)
events <- raw |>
  transmute(
    event_id = row_number(),
    sensor_id = `Sensor ID`,
    start_utc = lubridate::mdy_hms(`Flood Start Datetime (GMT)`, tz = "UTC"),
    end_utc = lubridate::mdy_hms(`Flood End Datetime (GMT)`, tz = "UTC"),
    depth_in = `Maximum Flood Depth (inches)`,
    to_peak_min = `Time to Maximum Flood Depth (minutes)`,
    drain_min = `Time to Drain From Peak (minutes)`,
    duration_min = `Total Duration (minutes)`,
    over4_min = `Duration of Flooding Greater Than 4 Inches (minutes)`,
    over12_min = `Duration of Flooding Greater Than 12 Inches (minutes)`,
    over24_min = `Duration of Flooding Greater Than 24 Inches (minutes)`
  ) |>
  mutate(to_peak_min = if_else(to_peak_min > duration_min, NA, to_peak_min),
         start = lubridate::with_tz(start_utc, tz), end = lubridate::with_tz(end_utc, tz),
         date = as.Date(start, tz = tz), year = lubridate::year(start)) |>
  left_join(select(sensors, sensor_id, site_id, tidal, cell), by = "sensor_id")

series <- raw |>
  transmute(secs = lapply(`Time Series Depth Timestamps (seconds)`, \(x) as.integer(jsonlite::fromJSON(x))),
            depth = lapply(`Time Series Depth Values (inches)`, \(x) round(jsonlite::fromJSON(x), 2)))
series <- Map(\(s, d) list(secs = s, depth = d), series$secs, series$depth)

# Hourly rain

cell_ids <- sort(unique(sensors$cell))
fill <- readr::read_csv(file.path(raw_dir, "qpe", "fill.csv"), col_types = "cccd") |>
  filter(!is.na(source)) |>
  mutate(datetime_utc = as.POSIXct(datetime_utc, tz = "UTC", format = "%Y-%m-%d %H:%M"))
stations <- readr::read_csv(file.path(raw_dir, "airports", "stations.csv"), col_types = "ccdd") |>
  mutate(cell = sprintf("g%.3fN%.3fW", floor(lat * 100) / 100 + 0.005, floor(-lon * 100) / 100 + 0.005))

# From the grid: citywide mean and max over cells on land, the sensor and airport cells, daily totals,
# and every nonzero hour-cell for the storm maps
boro_file <- file.path(raw_dir, "boroughs.geojson")
if (!file.exists(boro_file)) {
  urls <- c("https://data.cityofnewyork.us/api/geospatial/gthc-hcne?method=export&format=GeoJSON",
            "https://services5.arcgis.com/GfwWNkhOj9bNBqoJ/arcgis/rest/services/NYC_Borough_Boundary/FeatureServer/0/query?where=1%3D1&outFields=BoroName&outSR=4326&f=geojson")
  for (u in urls) if (tryCatch(download.file(u, boro_file, mode = "wb", quiet = TRUE) == 0, error = \(e) FALSE, warning = \(w) FALSE)) break
}
boroughs <- sf::st_read(boro_file, quiet = TRUE)
grid_file <- file.path(raw_dir, "qpe", "grid_full.csv")
if (!file.exists(grid_file)) stop("data-raw/qpe/grid_full.csv is missing")
grid <- data.table::fread(grid_file, colClasses = list(character = "datetime_utc"), showProgress = FALSE)
data.table::setorder(grid, datetime_utc)
grid_ids <- names(grid)[-1]
grid_cells <- tibble(grid = grid_ids, lat = as.numeric(sub("g([0-9.]+)N.*", "\\1", grid_ids)),
                     lon = -as.numeric(sub(".*N([0-9.]+)W", "\\1", grid_ids)))
grid_cells$nyc <- lengths(sf::st_intersects(sf::st_as_sf(grid_cells, coords = c("lon", "lat"), crs = 4326), boroughs)) > 0  # cell center on land
nyc_j <- which(grid_cells$nyc); st_j <- match(stations$cell, grid_ids); cell_j <- match(cell_ids, grid_ids)
stopifnot(!anyNA(cell_j), !anyNA(st_j))
cat(length(grid_ids), "grid cells,", length(nyc_j), "with centers in NYC\n")

n_max <- hour_index(Sys.time()) + 48
days <- seq(as.Date("2020-10-01"), Sys.Date() + 1, by = "day")
g_mean <- g_max <- rep(NA_real_, n_max); seen <- logical(n_max)
g_station <- matrix(NA_real_, n_max, nrow(stations))
g_cells <- matrix(NA_real_, n_max, length(cell_ids), dimnames = list(NULL, cell_ids))
g_daily <- matrix(0, length(days), length(grid_ids))
sparse <- list()
take <- function(time, m) {
  i <- hour_index(time)
  keep <- !seen[i] & !duplicated(i)  # first copy of each hour wins
  if (!any(keep)) return(invisible())
  i <- i[keep]; m <- m[keep, , drop = FALSE]; m[m < 0] <- NA
  seen[i] <<- TRUE
  nm <- m[, nyc_j, drop = FALSE]
  g_mean[i] <<- rowMeans(nm, na.rm = TRUE)
  nm[is.na(nm)] <- -1; mx <- apply(nm, 1, max)
  g_max[i] <<- ifelse(mx < 0, NA, mx)
  g_station[i, ] <<- m[, st_j]
  g_cells[i, ] <<- m[, cell_j]
  d <- rowsum(m, match(as.Date(t0 + (i - 2) * 3600, tz = tz), days), na.rm = TRUE)
  k <- as.integer(rownames(d)); g_daily[k, ] <<- g_daily[k, ] + d
  nz <- which(!is.na(m) & m >= 0.0005)
  sparse[[length(sparse) + 1]] <<- list(i = i[(nz - 1) %% nrow(m) + 1], j = as.integer((nz - 1) %/% nrow(m) + 1), v = as.integer(round(m[nz] * 1000)))
}
take(as.POSIXct(grid$datetime_utc, tz = "UTC", format = "%Y-%m-%d %H:%M"), as.matrix(grid[, -1]))
rm(grid); invisible(gc())
n_pass2 <- sum(seen)
fg <- filter(fill, cell %in% grid_ids, !seen[hour_index(datetime_utc)])
fh <- sort(unique(fg$datetime_utc))
m <- matrix(NA_real_, length(fh), length(grid_ids))
m[cbind(match(fg$datetime_utc, fh), match(fg$cell, grid_ids))] <- fg$value
take(fh, m)
sparse <- tibble(i = unlist(lapply(sparse, `[[`, "i")), j = unlist(lapply(sparse, `[[`, "j")), v = unlist(lapply(sparse, `[[`, "v")))
first_i <- hour_index(as.POSIXct("2020-10-14 00:00", tz = "UTC")) + 1L
cat("Grid hours:", n_pass2, "Pass 2,", sum(seen) - n_pass2, "from fallbacks,",
    sum(!seen[first_i:max(which(seen))]), "still missing\n")

n_hours <- max(which(seen))
rain <- g_cells[seq_len(n_hours), , drop = FALSE]
city <- g_mean[seq_len(n_hours)]
city_max <- g_max[seq_len(n_hours)]
city[!is.finite(city)] <- NA; city_max[!is.finite(city_max)] <- NA
rm(g_cells); invisible(gc())
hours <- t0 + (seq_len(n_hours) - 1) * 3600
day <- as.Date(hours - 3600, tz = tz)  # MRMS stamps are hour-ending
cat("Rain hours:", n_hours, " sensor-cell hours missing (from 2020-10-14):", sum(rowSums(is.na(rain[first_i:n_hours, ])) > 0),
    " citywide missing:", sum(is.na(city[first_i:n_hours])), "\n")

ida <- hour_index(as.POSIXct("2021-09-02 02:00", tz = "UTC"))
ida_w <- hour_index(as.POSIXct("2021-09-01 13:00", tz = "UTC")):hour_index(as.POSIXct("2021-09-02 12:00", tz = "UTC"))
ida_cells <- sparse |> filter(i %in% ida_w) |> summarize(total = sum(v) / 1000, .by = j) |> filter(j %in% nyc_j)
cat("Ida (2021-09-01 13:00 to 09-02 12:00 UTC): max hourly NYC mean", round(max(city[ida_w]), 2), "in at",
    format(hours[ida_w][which.max(city[ida_w])]), "UTC; max NYC cell 1 h", round(max(city_max[ida_w]), 2),
    "in; storm total NYC mean", round(sum(city[ida_w]), 2), "in, max NYC cell", round(max(ida_cells$total), 2), "in\n")

# d-hour running totals ending at each hour; NA if any hour in the window is missing
roll <- function(m, d) {
  na <- is.na(m); m[na] <- 0
  cs <- apply(m, 2, cumsum); cn <- apply(na, 2, cumsum)
  lag <- rbind(matrix(NA, d, ncol(m)), cs[seq_len(nrow(m) - d), , drop = FALSE])
  lagn <- rbind(matrix(NA, d, ncol(m)), cn[seq_len(nrow(m) - d), , drop = FALSE])
  r <- cs - lag; r[cn - lagn > 0] <- NA
  r
}
rolls <- setNames(lapply(durations, \(d) roll(rain, d)), durations)

# ARI: Atlas 14 at 1 year and up, below that the empirical rate of radar storms

atlas <- readr::read_csv(file.path(raw_dir, "atlas14.csv"), show_col_types = FALSE) |>
  filter(hours %in% durations)

# storms per cell: 12 dry hours apart, at least 0.15 in total
storm_max <- lapply(seq_along(cell_ids), \(j) {
  x <- rain[, j]
  wet <- which(x > 0)
  g <- cumsum(c(1, diff(wet) > 12))
  span <- tibble(g = g, i = wet) |> summarize(from = min(i), to = max(i), total = sum(x[i], na.rm = TRUE), .by = g) |>
    filter(total >= 0.15)
  idx <- unlist(Map(seq, span$from, span$to)); grp <- rep(span$g, span$to - span$from + 1)
  sapply(rolls, \(r) suppressWarnings(tapply(r[idx, j], grp, max, na.rm = TRUE))) |> as_tibble() |> mutate(cell = cell_ids[j])
}) |> bind_rows()
cell_years <- sum(!is.na(rain)) / 8766
empirical <- lapply(as.character(durations), \(d) sort(storm_max[[d]][is.finite(storm_max[[d]])]))
names(empirical) <- durations
emp_ari <- \(x, d) { m <- empirical[[as.character(d)]]; n <- length(m) - findInterval(x, m, left.open = TRUE); cell_years / n }

ari_of <- function(x, d, cell) {
  a <- atlas[atlas$cell == cell & atlas$hours == d, ]
  if (is.na(x) || x <= 0) return(NA_real_)
  one <- a$depth_in[a$ari == 1]
  if (x < one) return(min(emp_ari(x, d), 1))
  exp(approx(a$depth_in, log(a$ari), x, rule = 2)$y)
}

diag <- atlas |> filter(ari == 1) |> mutate(emp = mapply(emp_ari, depth_in, hours)) |>
  summarize(atlas_1yr_in = median(depth_in), empirical_ari_at_it = median(emp), .by = hours)
cat("Empirical ARI (years) at the Atlas 14 1-year depth:\n"); print(diag)

# Rain and ARI per event: max d-hour total ending between 2 h before the start and the end

ev_i <- cbind(hour_index(events$start_utc, ceiling) - 2L, hour_index(events$end_utc, ceiling))
ev_j <- match(events$cell, cell_ids)
in_range <- ev_i[, 2] <= n_hours
for (d in durations) {
  r <- rolls[[as.character(d)]]
  events[[paste0("rain_", d, "h")]] <- ifelse(in_range, mapply(\(a, b, j) suppressWarnings(max(r[a:b, j])), ev_i[, 1], pmin(ev_i[, 2], n_hours), ev_j), NA)
}
events$rain_total <- mapply(\(a, b, j) sum(rain[max(a - 22, 1):min(b, n_hours), j]), ev_i[, 1], ev_i[, 2], ev_j)  # 24 h before start to end
events$city_rain_1h <- round(ifelse(in_range, mapply(\(a, b) max(city[a:b]), ev_i[, 1], pmin(ev_i[, 2], n_hours)), NA), 3)
events$city_rain_total <- round(mapply(\(a, b) sum(city[max(a - 22, 1):min(b, n_hours)]), ev_i[, 1], ev_i[, 2]), 3)
ari <- sapply(durations, \(d) mapply(ari_of, events[[paste0("rain_", d, "h")]], d, events$cell))
events$ari <- apply(ari, 1, \(v) if (all(is.na(v))) NA else max(v, na.rm = TRUE))
events$ari_hours <- apply(ari, 1, \(v) if (all(is.na(v))) NA else durations[which.max(v)])

# Tide: hourly max level per gauge (ft NAVD88). Surge is observed minus predicted at the NOAA gauges.

gauges <- readr::read_csv(file.path(raw_dir, "tide", "gauges.csv"), col_types = "cccdd")
# NOAA predictions use the 1983 to 2001 epoch, so the raw residual includes sea level rise and seasonal swings.
# Subtracting a centered 30-day running median takes those out and leaves the storm surge.
detrend <- function(r, i, n = 721L) {
  x <- rep(NA_real_, max(i) - min(i) + 1L); k <- i - min(i) + 1L; x[k] <- r
  pad <- rep(NA_real_, n %/% 2L)
  r - data.table::frollmedian(c(pad, x, pad), n, align = "center", na.rm = TRUE)[k + length(pad)]
}
tide <- lapply(gauges$gauge, \(g) {
  obs <- readr::read_csv(file.path(raw_dir, "tide", paste0(g, "_observed.csv")), col_types = readr::cols(time_utc = "T", level_ft = "d", .default = "c")) |>
    filter(!is.na(level_ft))
  h <- obs |> mutate(i = hour_index(time_utc)) |>
    summarize(top = level_ft[format(time_utc, "%M") == "00"][1], level_ft = max(level_ft), .by = i)
  pf <- file.path(raw_dir, "tide", paste0(g, "_predicted.csv"))
  if (file.exists(pf)) {
    p <- readr::read_csv(pf, col_types = "Td") |> mutate(i = hour_index(time_utc))
    h <- left_join(h, select(p, i, predicted_ft), by = "i") |> mutate(surge_ft = detrend(top - predicted_ft, i))
  }
  mutate(h, gauge = g, .before = 1) |> select(-top)
}) |> bind_rows()

dist_km <- \(lat1, lon1, lat2, lon2) 6371 * sqrt(((lat2 - lat1) * pi / 180)^2 + ((lon2 - lon1) * pi / 180 * cos(40.7 * pi / 180))^2)
nearest <- \(lat, lon, g) g[[1]][which.min(dist_km(lat, lon, g$lat, g$lon))]

# Wind comes from the nearest of JFK, LGA and EWR. Central Park is only used for the rain check;
# its wind sensor is sheltered and often missing.
airports_h <- readr::read_csv(file.path(raw_dir, "airports", "hourly.csv"), col_types = readr::cols(station = "c", time_utc = "T", .default = "d")) |>
  transmute(station = factor(station, stations$station), i = hour_index(time_utc), rain_in, wind_mph, gust_mph, dir_deg, mslp_mb) |>
  filter(i >= 1)

sensors <- sensors |>
  mutate(gauge = mapply(nearest, lat, lon, MoreArgs = list(g = gauges)),
         noaa_gauge = mapply(nearest, lat, lon, MoreArgs = list(g = filter(gauges, source == "noaa"))),
         airport = mapply(nearest, lat, lon, MoreArgs = list(g = filter(stations, station != "NYC"))))

tide_window <- function(g, a, b, col) {
  v <- tide[[col]][tide$gauge == g & tide$i >= a & tide$i <= b]
  if (length(v) && any(!is.na(v))) max(v, na.rm = TRUE) else NA_real_
}
peak_hour <- function(g, a, b) {
  k <- which(tide$gauge == g & tide$i >= a & tide$i <= b & !is.na(tide$level_ft))
  if (length(k)) tide$i[k[which.max(tide$level_ft[k])]] else NA_integer_
}
events <- events |> left_join(select(sensors, sensor_id, gauge, noaa_gauge, airport), by = "sensor_id")
ti <- cbind(hour_index(events$start_utc) - 1L, hour_index(events$end_utc) + 1L)
events$tide_ft <- mapply(tide_window, events$gauge, ti[, 1], ti[, 2], MoreArgs = list(col = "level_ft"))
events$surge_max_ft <- mapply(tide_window, events$noaa_gauge, ti[, 1], ti[, 2], MoreArgs = list(col = "surge_ft"))
events$tide_peak_i <- mapply(peak_hour, events$noaa_gauge, ti[, 1], ti[, 2])
events$surge_ft <- tide$surge_ft[match(paste(events$noaa_gauge, events$tide_peak_i), paste(tide$gauge, tide$i))]
# surge is taken at the top of hour i; airport row i is the :51 report just before it
k <- match(paste(events$airport, events$tide_peak_i), paste(airports_h$station, airports_h$i))
events <- mutate(events, wind_mph = airports_h$wind_mph[k], wind_dir_deg = airports_h$dir_deg[k], gust_mph = airports_h$gust_mph[k])

# Flood maps

floodmap <- readr::read_csv(file.path(raw_dir, "sensor_floodmap.csv"), show_col_types = FALSE) |>
  mutate(flood = factor(flood, c("none", "nuisance", "deep"), ordered = TRUE))
fm_wide <- floodmap |> select(sensor_id, scenario, flood) |>
  tidyr::pivot_wider(names_from = scenario, values_from = flood, names_prefix = "map_")

# Sensor-years by site and year

exposure <- sensors |>
  mutate(off = coalesce(removed, pulled)) |>
  tidyr::crossing(year = 2020:lubridate::year(pulled)) |>
  mutate(from = pmax(installed, as.Date(paste0(year, "-01-01"))),
         to = pmin(off, as.Date(paste0(year, "-12-31"))),
         sensor_years = pmax(as.numeric(to - from), 0) / 365.25) |>
  summarize(sensor_years = sum(sensor_years), .by = c(site_id, year))
site_year <- exposure |>
  left_join(count(events, site_id, year, name = "events"), by = c("site_id", "year")) |>
  mutate(events = coalesce(events, 0L)) |>
  filter(sensor_years > 0 | events > 0)

worst <- \(x) if (all(is.na(x))) NA else max(x, na.rm = TRUE)
sites <- sensors |>
  left_join(fm_wide, by = "sensor_id") |>
  summarize(site = first(site), borough = first(borough), tidal = any(tidal),
            lat = mean(lat), lon = mean(lon), n_sensors = n(), installed = min(installed),
            removed = if (any(is.na(removed))) as.Date(NA) else max(removed),
            ground_in = median(ground_in, na.rm = TRUE),
            cell = first(cell), gauge = first(gauge), noaa_gauge = first(noaa_gauge),
            across(starts_with("map_"), worst), .by = site_id) |>
  left_join(summarize(exposure, sensor_years = sum(sensor_years), .by = site_id), by = "site_id") |>
  left_join(events |> summarize(events = n(), depth_med = median(depth_in), depth_max = max(depth_in),
                                duration_med = median(duration_min), storm_ari_med = median(ari, na.rm = TRUE),
                                last_event = max(date), .by = site_id), by = "site_id") |>
  mutate(events = coalesce(events, 0L), events_per_year = events / sensor_years)

# Storm days

storm_days <- events |>
  summarize(sensors = n_distinct(sensor_id), events = n(), tidal_events = sum(tidal), rain_events = sum(!tidal),
            ari_max = worst(ari), rain_1h_max = worst(rain_1h), surge_ft = worst(surge_ft), surge_max_ft = worst(surge_max_ft), .by = date) |>
  left_join(summarize(tibble(date = day, x = city), city_rain_1h_max = round(worst(x), 3), .by = date), by = "date") |>
  left_join(airports_h |> filter(station %in% c("JFK", "LGA")) |>
              mutate(date = as.Date(t0 + (i - 2) * 3600, tz = tz)) |>
              summarize(wind_max_mph = worst(wind_mph), gust_max_mph = worst(gust_mph), .by = date), by = "date") |>
  arrange(date)

# Rain and tide tables (hourly rain kept only where nonzero)

nz <- which(!is.na(rain) & rain > 0)
rain_hourly <- tibble(i = as.integer((nz - 1) %% n_hours + 1), cell = factor(cell_ids[(nz - 1) %/% n_hours + 1], cell_ids),
                      rain_in = round(rain[nz], 3))
rain_daily <- rowsum(rain, day, na.rm = TRUE)
rain_daily <- as_tibble(as.data.frame.table(rain_daily, responseName = "rain_in", stringsAsFactors = FALSE)) |>
  transmute(date = as.Date(Var1), cell = factor(Var2, cell_ids), rain_in = round(rain_in, 2)) |>
  filter(rain_in > 0)
cells <- tibble(cell = cell_ids, lat = as.numeric(substr(cell_ids, 2, 7)), lon = -as.numeric(substr(cell_ids, 9, 14)))

# Grid for the rain map: daily totals for every day, hourly for notable days
grid_levels <- sort(grid_ids)
nz <- which(round(g_daily, 2) > 0)
grid_daily <- tibble(date = days[(nz - 1) %% length(days) + 1], grid = factor(grid_ids[(nz - 1) %/% length(days) + 1], grid_levels),
                     rain_in = round(g_daily[nz], 2)) |> arrange(date, grid)
city_daily <- tibble(date = day, x = city) |> summarize(rain = sum(x, na.rm = TRUE), .by = date)
cat("Top 10 days by citywide rain (NYC mean, local date):\n")
print(city_daily |> left_join(grid_daily |> filter(grid %in% grid_ids[nyc_j]) |> summarize(max_cell_in = max(rain_in), .by = date), by = "date") |>
        slice_max(rain, n = 10) |> mutate(rain = round(rain, 2)))
notable <- sort(unique(c(
  storm_days$date[storm_days$sensors >= 10],
  storm_days$date[!is.na(storm_days$ari_max) & storm_days$ari_max >= 1],
  slice_max(city_daily, rain, n = 50, with_ties = FALSE)$date,
  as.Date(c("2021-08-21", "2021-08-22", "2021-09-01", "2021-09-02")))))
notable <- notable[notable >= as.Date("2020-10-14")]
storm_grid <- lapply(notable, \(d) {
  a <- hour_index(as.POSIXct(paste(d - 1, "12:00"), tz = "UTC")); b <- hour_index(as.POSIXct(paste(d + 1, "12:00"), tz = "UTC"))
  s <- sparse[sparse$i >= a & sparse$i <= b, ]
  tibble(storm = d, i = s$i, grid = s$j, rain_in = s$v / 1000)
}) |> bind_rows() |> mutate(grid = factor(grid_ids[grid], grid_levels)) |> arrange(storm, i, grid)
cat(length(notable), "notable days with hourly grids\n")

tide_hourly <- tide |> mutate(across(where(is.double), \(x) round(x, 2)))

# Radar check: grid cell over each airport against its rain gauge
paired <- lapply(seq_len(nrow(stations)), \(k) {
  tibble(i = seq_len(n_hours), radar_in = g_station[seq_len(n_hours), k]) |>
    inner_join(filter(airports_h, station == stations$station[k]) |> select(station, i, gauge_in = rain_in), by = "i")
}) |> bind_rows() |> filter(!is.na(radar_in), !is.na(gauge_in), radar_in > 0 | gauge_in > 0) |>
  mutate(radar_in = round(radar_in, 3))
radar_check <- stations |> select(station, cell) |>
  mutate(source = "full grid") |>
  left_join(summarize(paired, n = n(), cor = round(cor(radar_in, gauge_in), 3), bias = round(sum(radar_in) / sum(gauge_in), 3),
                      ida_gauge = gauge_in[i == ida][1], ida_radar = radar_in[i == ida][1],
                      ida_gauge_total = sum(gauge_in[i %in% ida_w]), ida_radar_total = sum(radar_in[i %in% ida_w]), .by = station), by = "station")
cat("Radar cell vs gauge, hours with rain in either:\n"); print(radar_check)

# Save

saveRDS(list(t0 = t0, tz = tz, pulled = pulled, durations = durations), file.path(out_dir, "meta.rds"))
saveRDS(sensors, file.path(out_dir, "sensors.rds"))
saveRDS(sites, file.path(out_dir, "sites.rds"))
saveRDS(site_year, file.path(out_dir, "site_year.rds"))
saveRDS(select(events, -cell, -gauge, -noaa_gauge, -airport), file.path(out_dir, "events.rds"))
saveRDS(series, file.path(out_dir, "series.rds"))
saveRDS(storm_days, file.path(out_dir, "storm_days.rds"))
city_tbl <- tibble(i = seq_len(n_hours), rain_city_in = round(city, 3), rain_city_max_in = round(city_max, 3))
saveRDS(list(cells = cells, hourly = rain_hourly, daily = rain_daily, city = city_tbl), file.path(out_dir, "rain.rds"))
saveRDS(list(cells = mutate(grid_cells, grid = factor(grid, grid_levels)) |> arrange(grid), daily = grid_daily, notable = notable),
        file.path(out_dir, "grid.rds"))
saveRDS(list(stations = stations, hourly = airports_h, radar_check = radar_check, radar_paired = paired), file.path(out_dir, "airports.rds"))
saveRDS(storm_grid, file.path(out_dir, "storm_grid.rds"))
saveRDS(list(gauges = gauges, hourly = tide_hourly), file.path(out_dir, "tide.rds"))
saveRDS(list(atlas = atlas, empirical = empirical, cell_years = cell_years), file.path(out_dir, "ari.rds"))

files <- list.files(out_dir, "\\.rds$", full.names = TRUE)
bad <- \(x) if (is.list(x)) any(vapply(x, bad, logical(1))) else is.numeric(x) && any(is.nan(x) | is.infinite(x))
sizes <- tibble(file = basename(files), MB = round(file.size(files) / 1e6, 2), inf_or_nan = vapply(files, \(f) bad(readRDS(f)), logical(1)))
print(sizes); cat("Total", sum(sizes$MB), "MB\n")
if (any(sizes$inf_or_nan)) stop("Inf or NaN in ", paste(sizes$file[sizes$inf_or_nan], collapse = ", "))
if (!is.null(warnings())) print(warnings())
