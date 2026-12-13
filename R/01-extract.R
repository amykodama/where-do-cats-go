library(tidyverse)
library(httr)
library(jsonlite)

options(timeout = 900)

movebank_url <- "https://datarepository.movebank.org/server/api/core/bitstreams/"
open_meteo_url <- "https://archive-api.open-meteo.com/v1/archive"

movebank_files <- tribble(
  ~country,         ~folder,        ~file,                                   ~uuid,
  "United Kingdom", "uk",           "pet-cats-uk.csv",                       "d9fd0734-901f-4d68-8e05-7f00b6427d5e",
  "United Kingdom", "uk",           "pet-cats-uk-reference.csv",             "09858589-8e88-4472-b9db-a78519ed4e5b",
  "United States",  "us",           "pet-cats-us.csv",                       "26d47a73-253a-431d-90c3-1ca4aeb28f98",
  "United States",  "us",           "pet-cats-us-reference.csv",             "7b4d6d90-5722-4e98-8e24-3fce978f88ee",
  "Australia",      "australia",    "pet-cats-australia.csv",                "7f4eddd5-d98c-4001-8487-ba3020c13c0d",
  "Australia",      "australia",    "pet-cats-australia-reference.csv",      "a2d483d7-f0df-4a56-a703-857d2b9cf18c",
  "New Zealand",    "new-zealand",  "pet-cats-new-zealand.csv",              "c8dd0f37-a3ef-44ff-99a0-9dd3b655961c",
  "New Zealand",    "new-zealand",  "pet-cats-new-zealand-reference.csv",    "2b347ffd-bfec-4ee0-8b47-344252f48682"
) |>
  mutate(path = file.path("data/raw", folder, file))

movebank_files |>
  filter(!file.exists(path)) |>
  pwalk(function(path, uuid, ...) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    download.file(paste0(movebank_url, uuid, "/content"), path, mode = "wb")
  })

gps_files <- movebank_files |>
  filter(!str_detect(file, "reference"))

cat_sites <- map2(gps_files$path, gps_files$country, function(path, country) {
  read_csv(path,
           col_select = c(visible, timestamp, `location-long`, `location-lat`, `individual-local-identifier`),
           show_col_types = FALSE) |>
    filter(visible) |>
    group_by(animal_id = `individual-local-identifier`) |>
    summarize(lat = round(median(`location-lat`), 4),
              lon = round(median(`location-long`), 4),
              start_date = as_date(min(timestamp)),
              end_date = as_date(max(timestamp))) |>
    mutate(source_country = country, .before = 1)
}) |>
  list_rbind()

get_weather <- function(lat, lon, start_date, end_date) {
  response <- RETRY("GET", open_meteo_url,
                    query = list(latitude = lat,
                                 longitude = lon,
                                 start_date = start_date,
                                 end_date = end_date,
                                 hourly = "temperature_2m,precipitation,wind_speed_10m,cloud_cover,is_day",
                                 timezone = "GMT"),
                    times = 5, pause_base = 2)
  stop_for_status(response)
  Sys.sleep(0.2)
  fromJSON(content(response, as = "text", encoding = "UTF-8"))$hourly |>
    as_tibble()
}

weather_path <- "data/raw/weather/open-meteo-hourly.csv"

if (!file.exists(weather_path)) {
  dir.create(dirname(weather_path), recursive = TRUE, showWarnings = FALSE)
  weather <- cat_sites |>
    mutate(weather = pmap(list(lat, lon, start_date, end_date), get_weather)) |>
    select(source_country, animal_id, weather) |>
    unnest(weather)
  write_csv(weather, weather_path)
}

osm_agent <- user_agent("where-do-cats-go-student-project/1.0")

get_place <- function(lat, lon) {
  response <- RETRY("GET", "https://nominatim.openstreetmap.org/reverse",
                    query = list(lat = lat, lon = lon, format = "jsonv2", zoom = 14, addressdetails = 1),
                    osm_agent, times = 5, pause_base = 2)
  stop_for_status(response)
  Sys.sleep(1.1)
  parsed <- fromJSON(content(response, as = "text", encoding = "UTF-8"))
  as_tibble(parsed$address) |>
    select(any_of(c("suburb", "neighbourhood", "quarter", "city", "town", "village", "hamlet",
                    "municipality", "county", "state", "country"))) |>
    mutate(place_type = parsed$addresstype)
}

places_path <- "data/raw/places/nominatim-reverse.csv"

if (!file.exists(places_path)) {
  dir.create(dirname(places_path), recursive = TRUE, showWarnings = FALSE)
  places <- cat_sites |>
    mutate(place = map2(lat, lon, get_place)) |>
    select(source_country, animal_id, place) |>
    unnest(place)
  write_csv(places, places_path)
}

worldcover_url <- "/vsicurl/https://esa-worldcover.s3.eu-central-1.amazonaws.com/v200/2021/map/ESA_WorldCover_10m_2021_v200_"

worldcover_tile <- function(lat, lon) {
  sprintf("%s%02d%s%03d",
          if_else(lat >= 0, "N", "S"), abs(floor(lat / 3) * 3),
          if_else(lon >= 0, "E", "W"), abs(floor(lon / 3) * 3))
}

count_land_cover <- function(raster, lat, lon) {
  lon_buffer <- 0.0046 / cos(lat * pi / 180)
  window <- terra::crop(raster, terra::ext(lon - lon_buffer, lon + lon_buffer, lat - 0.0046, lat + 0.0046))
  terra::as.data.frame(window, xy = TRUE) |>
    set_names(c("x", "y", "land_cover")) |>
    filter(sqrt(((x - lon) * cos(lat * pi / 180))^2 + (y - lat)^2) * 111320 <= 500) |>
    count(land_cover, name = "n_pixels")
}

dir.create("data/raw/places/worldcover", recursive = TRUE, showWarnings = FALSE)

cat_sites |>
  mutate(tile = worldcover_tile(lat, lon),
         path = file.path("data/raw/places/worldcover", paste0(tile, ".csv"))) |>
  filter(!file.exists(path)) |>
  group_split(tile) |>
  walk(function(tile_cats) {
    raster <- terra::rast(paste0(worldcover_url, tile_cats$tile[1], "_Map.tif"))
    tile_cats |>
      mutate(land_cover = map2(lat, lon, ~ count_land_cover(raster, .x, .y))) |>
      select(source_country, animal_id, land_cover) |>
      unnest(land_cover) |>
      write_csv(tile_cats$path[1])
  })

list.files("data/raw/places/worldcover", full.names = TRUE) |>
  map(~ read_csv(.x, show_col_types = FALSE)) |>
  list_rbind() |>
  write_csv("data/raw/places/worldcover-500m.csv")
