here::i_am("EDA/01_fetch.R")

src <- c(
  events.csv = "https://data.cityofnewyork.us/api/views/aq7i-eu5q/rows.csv?accessType=DOWNLOAD",
  sensors.csv = "https://data.cityofnewyork.us/api/views/kb2e-tjy3/rows.csv?accessType=DOWNLOAD",
  stormwater_flood_maps.zip = "https://data.cityofnewyork.us/api/views/9i7c-xyvv/files/6ce7b252-a38c-47ae-a823-680f443227e5?download=true&filename=NYCFloodStormwaterFloodMaps.zip"
)

options(timeout = 600)
dir.create(here::here("data-raw"), showWarnings = FALSE)
for (n in names(src)) {
  f <- here::here("data-raw", n)
  if (!file.exists(f)) download.file(src[[n]], f, mode = "wb")
}
