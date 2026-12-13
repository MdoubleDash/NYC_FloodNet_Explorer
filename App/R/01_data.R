progress("Reading data")
rd <- \(f) readRDS(file.path("data", paste0(f, ".rds")))  # built by EDA/11_trim_app_data.R
meta <- rd("meta"); tz <- meta$tz; t0 <- meta$t0
hour_time <- \(i) .POSIXct(as.numeric(t0) + (i - 1) * 3600, tz = tz)  # local time
hour_index <- \(t, f = floor) as.integer(f((as.numeric(t) - as.numeric(t0)) / 3600)) + 1L

sensors <- rd("sensors")
sites <- rd("sites")
site_year <- rd("site_year")
events <- rd("events")
series <- rd("series")
storm_days <- rd("storm_days")
rain <- rd("rain"); rain_city <- rain$city; city_daily <- rain$daily
grid_cells <- rd("grid")
storm_grid <- rd("storm_grid")
tide <- rd("tide")
airport_h <- rd("airports")

progress("Preparing sites and storms")
tide_names <- setNames(tide$gauges$name, tide$gauges$gauge)
tide_short <- setNames(c("Battery", "Kings Point", "Sandy Hook", "Inwood", "Rockaway Inlet", "Great Kills"), tide$gauges$gauge)
ari_durs <- c(1, 3, 6, 24)
site_choices <- setNames(sites$site_id, paste0(sites$site, " (", num(sites$events_per_year, 1), "/yr)"))
default_site <- sites |> filter(!tidal, sensor_years >= 1) |> slice_max(events_per_year, n = 1) |> pull(site_id)

ida <- as.Date("2021-09-01")
ida_day <- storm_days[storm_days$date == ida, ]
ida_rain <- city_daily[city_daily$date == ida, ]
active_on <- \(d) sum(sensors$installed <= d & (is.na(sensors$removed) | sensors$removed > d))

storm_names <- c("2021-08-22" = "Henri", "2021-09-01" = "Ida", "2023-09-29" = "Sept 29 flood")
storm_ids <- sort(unique(storm_grid$storm))
storm_list <- split(storm_grid[c("i", "grid", "rain_in")], factor(as.integer(storm_grid$storm), as.integer(storm_ids), as.character(storm_ids)))  # integer key, factor() on Dates is slow in webR
storm_info <- tibble(date = storm_ids) |>
  left_join(city_daily, by = "date") |>
  left_join(select(storm_days, date, sensors), by = "date") |>
  mutate(sensors = coalesce(sensors, 0L),
         label = paste0(fd(date), ifelse(is.na(storm_names[as.character(date)]), "", paste0(" ", storm_names[as.character(date)])),
                        ": ", num(rain, 1), " in citywide, ", sensors, " sensors flooded")) |>
  arrange(desc(date))
storm_choices <- setNames(as.character(storm_info$date), storm_info$label)
storm_window <- \(d) hour_index(as.POSIXct(paste(as.Date(d) - 1, "12:00"), tz = "UTC")) + 0:48

progress("Fitting flood type clusters")
clus_feats <- c("Events per sensor-year" = "rate_log", "Median depth" = "depth_med", "Median duration" = "dur_log",
                "Dry-weather share" = "dry_share", "Summer share (Jun to Sep)" = "summer_share", "Median storm ARI" = "ari_log")
clus_axes <- c("Events per sensor-year (log scale)" = "events_per_year", "Median depth (in)" = "depth_med", "Median duration (min, log scale)" = "duration_med",
               "Dry-weather share" = "dry_share", "Summer share (Jun to Sep)" = "summer_share", "Median storm ARI (yr, log scale)" = "ari_yr")
clus_log <- c("events_per_year", "duration_med", "ari_yr")
clus_sites <- sites |>
  filter(events >= 3, sensor_years >= 0.5) |>
  mutate(ari_yr = pmax(coalesce(storm_ari_med, 0.01), 0.01), rate_log = log10(events_per_year), dur_log = log10(duration_med),
         ari_log = log10(ari_yr), dry_share = coalesce(dry_share, 1))
clus_x <- scale(as.matrix(clus_sites[clus_feats]))
set.seed(608)
clus_k <- 3:6
clus_fits <- setNames(lapply(clus_k, \(k) kmeans(clus_x, k, nstart = 25, iter.max = 50)), clus_k)
clus_share <- vapply(clus_fits, \(f) f$betweenss / f$totss, 0)

stories <- read.csv(file.path("www", "stories", "manifest.csv"))
progress("Building the page")
