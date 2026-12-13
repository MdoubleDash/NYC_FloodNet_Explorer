here::i_am("EDA/05_flood_maps.R")
library(dplyr)
library(sf)

# Which DEP stormwater flood map scenarios reach each sensor (within 50 ft).
# Three layers are read as polygons. The Limited layer's geodatabase won't open in sf, so it is read from the map tiles.

buffer_ft <- 50
sensors <- readr::read_csv(here::here("data-raw", "sensors.csv"), show_col_types = FALSE) |>
  transmute(sensor_id = `Sensor ID`, lat = Latitude, lon = Longitude)
pts <- st_as_sf(sensors, coords = c("lon", "lat"), crs = 4326)

zip <- normalizePath(here::here("data-raw", "stormwater_flood_maps.zip"), winslash = "/")
gdbs <- unzip(zip, list = TRUE)$Name |>
  grep(pattern = "\\.gdb/", value = TRUE) |>
  sub(pattern = "(\\.gdb)/.*", replacement = "\\1") |>
  unique()
scenario <- c(Limited = "limited", "Moderate.*2050" = "moderate_2050", "Moderate.*Current" = "moderate", Extreme = "extreme_2080")
names(gdbs) <- sapply(gdbs, \(g) scenario[sapply(names(scenario), grepl, x = basename(g))][1])

# Worst category within the buffer (1 nuisance, 2 deep, 3 future high tides)

from_polygons <- function(gdb) {
  p <- st_read(paste0("/vsizip/", zip, "/", gdb), quiet = TRUE)
  buf <- st_buffer(st_transform(pts, st_crs(p)), buffer_ft)
  hit <- st_intersects(buf, p)
  cat_of <- p$Flooding_Category
  tibble(sensor_id = sensors$sensor_id,
         flood = sapply(hit, \(i) if (length(i)) max(cat_of[i][cat_of[i] < 3], 0) else 0),
         high_tide = sapply(hit, \(i) any(cat_of[i] == 3)))
}

# Tiles: classify the pixels within the buffer by legend color

tile_root <- "https://tiles.arcgis.com/tiles/8cuieNI8NbqQZQVJ/arcgis/rest/services/%s/MapServer/tile/%d/%d/%d"
legend <- rbind(nuisance = c(115, 178, 255), deep = c(0, 112, 255)) / 255
z <- 17

from_tiles <- function(service) {
  dir <- here::here("data-raw", "tiles", service)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  n <- 256 * 2^z
  gx <- (sensors$lon + 180) / 360 * n
  gy <- (1 - log(tan(sensors$lat * pi / 180) + 1 / cos(sensors$lat * pi / 180)) / pi) / 2 * n
  r <- ceiling(buffer_ft * 0.3048 / (156543.03 * cos(sensors$lat * pi / 180) / 2^z))
  get_tile <- function(tx, ty) {
    f <- file.path(dir, sprintf("%d_%d_%d.png", z, tx, ty))
    if (!file.exists(f)) {
      ok <- tryCatch(download.file(sprintf(tile_root, service, z, ty, tx), f, mode = "wb", quiet = TRUE) == 0, error = \(e) FALSE)
      if (!ok) return(NULL)
    }
    img <- tryCatch(png::readPNG(f), error = \(e) NULL)  # a missing tile means no flooding
    if (is.null(img) || dim(img)[3] < 4) return(NULL)
    img
  }
  flood <- sapply(seq_along(gx), \(i) {
    dx <- -r[i]:r[i]
    win <- expand.grid(x = floor(gx[i]) + dx, y = floor(gy[i]) + dx) |> filter((x - gx[i])^2 + (y - gy[i])^2 <= r[i]^2)
    win$tx <- win$x %/% 256; win$ty <- win$y %/% 256
    cls <- unlist(lapply(split(win, list(win$tx, win$ty), drop = TRUE), \(w) {
      img <- get_tile(w$tx[1], w$ty[1])
      if (is.null(img)) return(integer())
      px <- cbind(w$y %% 256 + 1, w$x %% 256 + 1)
      rgba <- cbind(img[cbind(px, 1)], img[cbind(px, 2)], img[cbind(px, 3)], img[cbind(px, 4)])
      rgba <- rgba[rgba[, 4] > 0.5, 1:3, drop = FALSE]
      if (!nrow(rgba)) return(integer())
      apply(rgba, 1, \(v) which.min(colSums((t(legend) - v)^2)))
    }))
    if (length(cls)) max(cls) else 0
  })
  tibble(sensor_id = sensors$sensor_id, flood = flood)
}

# Check the tile method against the polygons on the Moderate map first

poly <- lapply(gdbs[names(gdbs) != "limited"], from_polygons)
check <- inner_join(poly$moderate, from_tiles("DEP_Stormwater_Flood_Moderate_SLR_2020s"), by = "sensor_id", suffix = c("_poly", "_tile"))
cat("Moderate map, polygons vs tiles:\n"); print(table(polygons = check$flood_poly, tiles = check$flood_tile))

limited <- from_tiles("DEP_Stormwater_Flood_Limited_SLR_2020s")
out <- bind_rows(c(poly, list(limited = limited)), .id = "scenario") |>
  mutate(flood = factor(flood, 0:2, c("none", "nuisance", "deep")),
         high_tide = coalesce(high_tide, FALSE))
print(count(out, scenario, flood) |> tidyr::pivot_wider(names_from = flood, values_from = n))
readr::write_csv(out, here::here("data-raw", "sensor_floodmap.csv"))
