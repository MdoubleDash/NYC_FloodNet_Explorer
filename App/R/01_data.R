progress("Reading data")
rd <- \(f) readRDS(file.path("data", paste0(f, ".rds")))  # built by EDA/11_trim_app_data.R
meta <- rd("meta"); tz <- meta$tz; t0 <- meta$t0
hour_time <- \(i) .POSIXct(as.numeric(t0) + (i - 1) * 3600, tz = tz)  # local time
hour_index <- \(t, f = floor) as.integer(f((as.numeric(t) - as.numeric(t0)) / 3600)) + 1L

sensors <- rd("sensors")
sites <- rd("sites")
sites$type[sites$type == "Rain"] <- "Stormwater"  # FloodNet: not tidally influenced
site_year <- rd("site_year")
events <- rd("events")
events$type[events$type == "Rain"] <- "Stormwater"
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

progress("Sorting floods into kinds")
# Each flood is sorted into one of three kinds by k-means on eight event features. Site groups were tried
# and dropped: they did not beat a fair null, so each street is shown by its own mix of kinds instead.
ft_sites <- sites |> filter(events >= 3, sensor_years >= 0.5)
ft_x <- with(events, cbind(log10(pmax(depth_in, 0.1)), log10(pmax(duration_min, 1)), is.na(ari), log10(pmax(coalesce(ari, 0.01), 0.01)),
                           coalesce(rain_6h, 0) < 0.05, coalesce(surge_ft, median(surge_ft, na.rm = TRUE)), sin(2 * pi * month / 12), cos(2 * pi * month / 12)))
set.seed(608)
ft_fit <- kmeans(scale(ft_x), 3, nstart = 50, iter.max = 100)
ft_prof <- events |> mutate(k = ft_fit$cluster) |> summarize(dry = mean(coalesce(rain_6h, 0) < 0.05), surge = median(surge_ft, na.rm = TRUE), .by = k)
ft_dry <- ft_prof$k[which.max(ft_prof$dry)]
ft_storm <- setdiff(ft_prof$k[order(-ft_prof$surge)], ft_dry)[1]
ft_key <- setNames(c("dry", "storm", "rain"), c(ft_dry, ft_storm, setdiff(1:3, c(ft_dry, ft_storm))))
events$kind <- unname(ft_key[as.character(ft_fit$cluster)])
kinds <- c(storm = "Coastal-storm", rain = "Summer rain", dry = "Dry-weather")
kind_col <- c(storm = oi[["blue"]], rain = oi[["green"]], dry = oi[["vermillion"]])
kind_desc <- events |> summarize(n = n(), depth = median(depth_in), hours = median(duration_min) / 60, summer = mean(month %in% 6:9), .by = kind) |>
  arrange(match(kind, names(kinds)))
ft_cnt <- table(factor(events$site_id, ft_sites$site_id), factor(events$kind, names(kinds)))
ft_cnt <- matrix(ft_cnt, nrow(ft_cnt), dimnames = list(NULL, names(kinds)))
ft_n <- rowSums(ft_cnt)

# Streets with few floods are nudged toward the typical mix. The typical mix and the default nudge
# come from all streets' counts (Dirichlet-multinomial maximum likelihood).
ft_alpha <- local({
  nll <- function(la) { a <- exp(la); A <- sum(a); -sum(lgamma(A) - lgamma(ft_n + A) + rowSums(lgamma(sweep(ft_cnt, 2, a, "+"))) - sum(lgamma(a))) }
  setNames(exp(optim(rep(0, 3), nll, method = "L-BFGS-B", lower = -8, upper = 10)$par), names(kinds))
})
ft_typical <- ft_alpha / sum(ft_alpha)
ft_nudge0 <- round(2 * sum(ft_alpha)) / 2
# likely mix, main kind, and how sure: the share of 1,000 plausible mixes whose largest share is the same kind
ft_mix_at <- function(strength) {
  post <- sweep(ft_cnt, 2, strength * ft_typical, "+")
  mix <- post / rowSums(post)
  main <- max.col(mix, ties.method = "first")
  set.seed(608)
  sure <- rowMeans(vapply(1:1000, \(i) { g <- matrix(rgamma(length(post), post), nrow(post)); max.col(g, ties.method = "first") == main }, logical(nrow(post))))
  list(mix = mix, main = main, sure = sure)
}
ft_choices <- with(ft_sites[order(ft_sites$site), ], setNames(site_id, paste0(site, " (", ft_n[match(site_id, ft_sites$site_id)], " floods)")))

stories <- read.csv(file.path("www", "stories", "manifest.csv"))
progress("Building the page")
