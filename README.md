# NYC street flooding

This is a Shiny app about where and why streets flood in New York City. It is built on FloodNet sensor data, and each flood is matched with the radar rainfall over that block and the tide at the nearest NOAA gauge.

- GitHub Pages (shinylive, runs in the browser): [NYC FloodNet Explorer](https://mdoubledash.github.io/NYC_FloodNet_Explorer/)

## Running the app

You don't need to download anything to run it. `App/data/` already has the processed data (about 1.6 MB).

```r
install.packages(c("shiny", "bslib", "dplyr", "plotly", "leaflet", "DT", "htmltools", "jsonlite"))
shiny::runApp("App")
```

The maps load tiles from the web, so you need to be online.

## Getting the data

The scripts in `EDA/` download everything and rebuild `App/data/`. They use `here::i_am()`, so run them with this folder as the working directory. Downloads go into `data-raw/`.

| Data | Source | Script |
|---|---|---|
| FloodNet flood events and sensors | NYC Open Data, aq7i-eu5q and kb2e-tjy3 | 01_fetch.R |
| DEP Stormwater Flood Maps | NYC Open Data, 9i7c-xyvv, plus the NYC Emergency Management map tiles for the Limited scenario | 01_fetch.R, 05_flood_maps.R |
| Hourly radar rainfall | NOAA MRMS MultiSensor QPE 1 hour Pass 2, 0.01 degree grid, public archive on AWS (noaa-mrms-pds) | 03_fetch_rain.R |
| Rainfall frequency | NOAA Atlas 14 Volume 10, Precipitation Frequency Data Server | 03_fetch_rain.R |
| Water levels and tide predictions | NOAA CO-OPS 8518750 (The Battery), 8516945 (Kings Point), 8531680 (Sandy Hook); USGS 01311850 (Jamaica Bay at Inwood), 01311875 (Rockaway Inlet), 01376562 (Great Kills Harbor) | 04_fetch_tide.R |
| Airport weather | Iowa Environmental Mesonet ASOS: Central Park, JFK, LaGuardia, Newark | 07_fetch_airports.R |
| Borough boundaries | NYC Open Data, gthc-hcne | 06_prep.R (downloads it if missing) |

None of these need a login. The USGS API works without a key but has a low rate limit, so if you run into it, get a free key at api.waterdata.usgs.gov and put it in a `.env` file in this folder (see `.env.example`).

### Rainfall

The rain is the biggest download. MRMS has one file per hour for the whole country, and the record here runs from October 2020 to December 2026, so roughly 54,000 files and 35 GB. Expect it to take 7 to 8 hours. The script only keeps the 1,266 grid cells over NYC and Newark airport (listed in `data-raw/rain_area/grid_cells.csv`), so only about 1 GB stays on disk. It saves one file per day as it goes, so you can stop it and run it again and it continues where it left off.

If the Pass 2 file for an hour is missing, the script tries Pass 1, then radar only, then the copy kept by Iowa State. 15 hours are missing from every archive and stay blank.

## Run order

1. `01_fetch.R`: FloodNet events and sensors, and the flood map zip
2. `03_fetch_rain.R`: hourly radar rain and Atlas 14
3. `04_fetch_tide.R`: water levels and tide predictions
4. `05_flood_maps.R`: which flood map scenarios reach each sensor
5. `07_fetch_airports.R`: hourly airport weather
6. `06_prep.R`: joins it all into `data-raw/app_full/`
7. `11_trim_app_data.R`: cuts that down to what the app uses and writes `App/data/`

Packages for the scripts: dplyr, httr2, readr, here, data.table, lubridate, purrr, tidyr, jsonlite, sf, terra, png.

## Folders

```
App/                 the Shiny app
EDA/                 download and prep scripts, in the order above
data-raw/rain_area/  the area and grid cells used for the rainfall
.env.example         optional USGS key
```

## License

Code is under the MIT License. The data comes from FloodNet and NYC DEP (via NYC Open Data, under its terms of use), NOAA and USGS (public domain), and the Iowa Environmental Mesonet. Please credit those sources if you reuse it.

<sub> This was originally built as the final course project (Story 7) for DATA 608 - CUNY SPS Data Science graduate program. </sub>
