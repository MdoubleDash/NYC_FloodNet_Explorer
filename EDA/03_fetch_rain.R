here::i_am("EDA/03_fetch_rain.R")
library(dplyr)
library(httr2)

# Hourly rain from the NOAA MRMS archive on AWS (bucket noaa-mrms-pds), MultiSensor QPE Pass 2 at 0.01 degree.
# Each hour is one CONUS file of 0.4 to 0.9 MB
# only the 1,266 cells in data-raw/rain_area/grid_cells.csv
# are kept (NYC plus Newark airport). The full record is about 54,000 hours: roughly 35 GB of downloads and
# about 7 to 8 hours, but only about 1 GB stays on disk. Each finished day is saved in
# data-raw/qpe/days/, so the script can be stopped and rerun and it picks up where it left off.
# If Pass 2 is missing for an hour it tries Pass 1, then radar only, then the Iowa State copy.

out <- here::here("data-raw", "qpe")
day_dir <- file.path(out, "days")
dir.create(day_dir, recursive = TRUE, showWarnings = FALSE)
first <- as.POSIXct("2020-10-14 00:00", tz = "UTC")
last <- as.POSIXct(paste(Sys.Date() - 2, "23:00"), tz = "UTC")

# A sensor's cell is named by the cell center, e.g. g40.715N73.955W
sensors <- readr::read_csv(here::here("data-raw", "sensors.csv"), show_col_types = FALSE) |>
  transmute(sensor_id = `Sensor ID`, lat = Latitude, lon = Longitude) |>
  mutate(cell = sprintf("g%.3fN%.3fW", floor(lat * 100) / 100 + 0.005, -(floor(lon * 100) / 100 + 0.005)))
readr::write_csv(select(sensors, sensor_id, cell), here::here("data-raw", "sensor_cells.csv"))

cells <- readr::read_csv(here::here("data-raw", "rain_area", "grid_cells.csv"), show_col_types = FALSE)
stopifnot(all(sensors$cell %in% cells$cell))
xy <- cbind(cells$lon, cells$lat)

sources <- c(
  aws_pass2 = "https://noaa-mrms-pds.s3.amazonaws.com/CONUS/MultiSensor_QPE_01H_Pass2_00.00/%1$s/MRMS_MultiSensor_QPE_01H_Pass2_00.00_%2$s.grib2.gz",
  aws_pass1 = "https://noaa-mrms-pds.s3.amazonaws.com/CONUS/MultiSensor_QPE_01H_Pass1_00.00/%1$s/MRMS_MultiSensor_QPE_01H_Pass1_00.00_%2$s.grib2.gz",
  aws_radar = "https://noaa-mrms-pds.s3.amazonaws.com/CONUS/RadarOnly_QPE_01H_00.00/%1$s/MRMS_RadarOnly_QPE_01H_00.00_%2$s.grib2.gz",
  ia_radar = "https://mtarchive.geol.iastate.edu/%3$s/mrms/ncep/RadarOnly_QPE_01H/RadarOnly_QPE_01H_00.00_%2$s.grib2.gz"
)

read_grib <- function(gz) {
  con <- gzfile(gz, "rb")
  b <- readBin(con, "raw", 1e8)
  close(con)
  f <- tempfile(fileext = ".grib2")
  writeBin(b, f)
  on.exit(unlink(f))
  v <- terra::extract(terra::rast(f), xy)[, 1]
  ifelse(v < 0, NA, round(v / 25.4, 6))  # mm to inches; negative means no data
}

# Download one source for a set of hours, 4 at a time. Iowa State rate-limits, so 429 and 503 are retried.
fetch <- function(h, s) {
  t <- as.POSIXct(h, tz = "UTC")
  urls <- suppressWarnings(sprintf(sources[[s]], format(t, "%Y%m%d"), format(t, "%Y%m%d-%H%M%S"), format(t, "%Y/%m/%d")))
  gz <- replicate(length(h), tempfile(fileext = ".gz"))
  on.exit(unlink(gz))
  reqs <- lapply(urls, \(u) request(u) |> req_timeout(120) |>
                   req_retry(max_tries = 6, is_transient = \(r) resp_status(r) %in% c(429, 503), backoff = \(i) 5 * 2^i))
  resps <- req_perform_parallel(reqs, paths = gz, on_error = "continue", progress = FALSE, max_active = 4)
  code <- vapply(resps, \(r) if (inherits(r, "httr2_response")) resp_status(r) else if (!is.null(r$resp)) resp_status(r$resp) else NA_integer_, 0L)
  vals <- lapply(seq_along(h), \(k) if (code[k] %in% 200) tryCatch(read_grib(gz[k]), error = \(e) NULL))
  list(vals = vals, gone = code %in% 404)
}

# One day of hour-ending stamps. The day file is only written when every hour either has values or
# was missing (404) from every source, so a network hiccup just means the day is tried again next run.
fetch_day <- function(d) {
  h <- format(seq(as.POSIXct(paste(d, "00:00"), tz = "UTC"), by = 3600, length.out = 24), "%Y-%m-%d %H:%M")
  h <- h[as.POSIXct(h, tz = "UTC") >= first & as.POSIXct(h, tz = "UTC") <= last]
  got <- setNames(vector("list", length(h)), h)
  src <- setNames(rep(NA_character_, length(h)), h)
  gone <- setNames(rep(TRUE, length(h)), h)
  for (s in names(sources)) {
    left <- h[is.na(src)]
    if (!length(left)) break
    r <- fetch(left, s)
    ok <- !vapply(r$vals, is.null, TRUE)
    got[left[ok]] <- r$vals[ok]
    src[left[ok]] <- s
    gone[left] <- gone[left] & r$gone
  }
  if (any(is.na(src) & !gone)) return(cat(d, ": some hours failed, will retry next run\n"))
  m <- do.call(rbind, lapply(got, \(v) if (is.null(v)) rep(NA_real_, nrow(cells)) else v))
  colnames(m) <- cells$cell
  data.table::fwrite(data.table::data.table(datetime_utc = h, source = src, m), file.path(day_dir, paste0(d, ".csv")))
}

days <- as.character(seq(as.Date(first), as.Date(last), by = "day"))
todo <- setdiff(days, sub("\\.csv$", "", list.files(day_dir, "\\.csv$")))
cat(length(days), "days,", length(todo), "left to download\n")
for (d in todo) {
  fetch_day(d)
  if (d == todo[length(todo)] || as.integer(substr(d, 9, 10)) == 1) cat("done through", d, "\n")
}

# Pass 2 hours go to grid_full.csv; hours from the fallbacks, or missing everywhere (source blank), go to fill.csv
g <- data.table::rbindlist(lapply(list.files(day_dir, "\\.csv$", full.names = TRUE), data.table::fread,
                                  colClasses = list(character = c("datetime_utc", "source"))))
data.table::setorder(g, datetime_utc)
data.table::fwrite(g[source %in% "aws_pass2", !"source"], file.path(out, "grid_full.csv"))
f <- data.table::melt(g[!source %in% "aws_pass2"], id.vars = c("datetime_utc", "source"), variable.name = "cell",
                      value.name = "value", variable.factor = FALSE)
data.table::fwrite(f[order(datetime_utc, cell)], file.path(out, "fill.csv"), na = "")
print(g[, .(hours = .N), by = source])

# NOAA Atlas 14 rainfall frequency at each sensor cell center
atlas_file <- here::here("data-raw", "atlas14.csv")
if (!file.exists(atlas_file)) {
  pts <- distinct(sensors, cell) |>
    mutate(lat = as.numeric(sub("g([0-9.]+)N.*", "\\1", cell)), lon = -as.numeric(sub(".*N([0-9.]+)W", "\\1", cell)))
  atlas <- purrr::pmap(pts, \(cell, lat, lon) {
    txt <- request("https://hdsc.nws.noaa.gov/cgi-bin/new/fe_text_mean.csv") |>
      req_url_query(lat = lat, lon = lon) |>
      req_user_agent("data608-floodnet-story") |>
      req_throttle(4 / 1) |>
      req_retry(max_tries = 3) |>
      req_perform() |>
      resp_body_string()
    rows <- grep("^[0-9]+-(min|hr|day):,", strsplit(txt, "\r?\n")[[1]], value = TRUE)
    m <- do.call(rbind, strsplit(sub(":,", ",", rows), ","))
    tibble(cell = cell, duration = rep(trimws(m[, 1]), 10), ari = rep(c(1, 2, 5, 10, 25, 50, 100, 200, 500, 1000), each = nrow(m)),
           depth_in = as.numeric(m[, -1]))
  }, .progress = TRUE) |>
    bind_rows() |>
    mutate(hours = as.numeric(sub("-.*", "", duration)) * c(min = 1 / 60, hr = 1, day = 24)[sub(".*-", "", duration)])
  readr::write_csv(atlas, atlas_file)
}
