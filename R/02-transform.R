library(tidyverse)

sources <- tribble(
  ~source, ~source_country,  ~folder,
  "uk",    "United Kingdom", "uk",
  "us",    "United States",  "us",
  "au",    "Australia",      "australia",
  "nz",    "New Zealand",    "new-zealand"
)

make_cat_id <- function(source, name) {
  paste(source, str_to_lower(str_replace_all(name, "[^A-Za-z0-9]+", "-")), sep = "-")
}

extract_field <- function(text, key) {
  str_trim(str_match(text, paste0(key, ":\\s*([^;]*)"))[, 2])
}

haversine_m <- function(lat1, lon1, lat2, lon2) {
  to_rad <- pi / 180
  a <- sin((lat2 - lat1) * to_rad / 2)^2 +
    cos(lat1 * to_rad) * cos(lat2 * to_rad) * sin((lon2 - lon1) * to_rad / 2)^2
  2 * 6371000 * asin(sqrt(a))
}

read_reference <- function(source, source_country, folder) {
  read_csv(file.path("data/raw", folder, paste0("pet-cats-", folder, "-reference.csv")),
           col_types = cols(.default = "c")) |>
    mutate(source = source, source_country = source_country)
}

read_gps <- function(source, source_country, folder) {
  read_csv(file.path("data/raw", folder, paste0("pet-cats-", folder, ".csv")),
           col_select = c(visible, timestamp, `location-long`, `location-lat`, `individual-local-identifier`),
           show_col_types = FALSE) |>
    filter(visible) |>
    transmute(cat_id = make_cat_id(source, `individual-local-identifier`),
              timestamp,
              lat = `location-lat`,
              lon = `location-long`)
}

cats_survey <- pmap(sources, read_reference) |>
  list_rbind() |>
  mutate(hunt = extract_field(`animal-comments`, "Hunt"),
         food = extract_field(`manipulation-comments`, "Food")) |>
  transmute(cat_id = make_cat_id(source, `animal-id`),
            name = `animal-id`,
            source,
            country = case_when(`study-site` == "Denmark" ~ "Denmark",
                                `study-site` == "Newfoundland" ~ "Canada",
                                .default = source_country),
            us_state = if_else(str_detect(`study-site`, "United States"),
                               str_replace(str_remove(`study-site`, ", United States"), "UpstateNY", "NY"),
                               NA),
            sex = recode(`animal-sex`, f = "Female", m = "Male"),
            age_years = round(if_else(str_detect(`animal-life-stage`, "<"), 0.5, parse_number(`animal-life-stage`)), 3),
            fixed = case_when(str_detect(`animal-reproductive-condition`, "Not") ~ FALSE,
                              !is.na(`animal-reproductive-condition`) ~ TRUE),
            hunts = case_when(hunt == "Yes" ~ TRUE,
                              hunt %in% c("No", "0") ~ FALSE),
            prey_per_month = parse_number(extract_field(`animal-comments`, "prey_p_month"), na = c("", "N/A")),
            hrs_indoors = parse_number(extract_field(`manipulation-comments`, "hrs_indoors"), na = c("", "N/A")),
            n_cats_household = parse_number(extract_field(`manipulation-comments`, "n_cats"), na = c("", "N/A")),
            inside_overnight = case_when(extract_field(`manipulation-comments`, "inside_overnight") == "yes" ~ TRUE,
                                         extract_field(`manipulation-comments`, "inside_overnight") == "no" ~ FALSE),
            food_dry = str_detect(food, "Dry- Yes"),
            food_wet = str_detect(food, "Wet- Yes"),
            food_other = str_detect(food, "Other- Yes"))

weather <- read_csv("data/raw/weather/open-meteo-hourly.csv", show_col_types = FALSE) |>
  left_join(sources, by = "source_country") |>
  transmute(cat_id = make_cat_id(source, animal_id),
            hour = time,
            temperature_c = temperature_2m,
            precip_mm = precipitation,
            wind_kmh = wind_speed_10m,
            cloud_pct = cloud_cover,
            daylight = is_day == 1)

places <- read_csv("data/raw/places/nominatim-reverse.csv", show_col_types = FALSE) |>
  left_join(sources, by = "source_country") |>
  transmute(cat_id = make_cat_id(source, animal_id),
            setting = case_when(!is.na(city) ~ "City",
                                !is.na(town) ~ "Town",
                                .default = "Village or rural"),
            neighborhood = coalesce(suburb, neighbourhood, quarter, village, hamlet, town, city, municipality, county, state),
            town = coalesce(city, town, village, hamlet, municipality, county))

land_cover <- read_csv("data/raw/places/worldcover-500m.csv", show_col_types = FALSE) |>
  left_join(sources, by = "source_country") |>
  group_by(cat_id = make_cat_id(source, animal_id)) |>
  summarize(green_pct_500m = round(sum(n_pixels[land_cover %in% c(10, 20, 30, 40, 90, 95, 100)]) / sum(n_pixels) * 100, 1),
            built_pct_500m = round(sum(n_pixels[land_cover == 50]) / sum(n_pixels) * 100, 1))

gps <- pmap(sources, read_gps) |>
  list_rbind() |>
  distinct(cat_id, timestamp, .keep_all = TRUE) |>
  arrange(cat_id, timestamp)

homes <- gps |>
  group_by(cat_id) |>
  summarize(home_lat = median(lat),
            home_lon = median(lon))

gps_clean <- gps |>
  left_join(homes, by = "cat_id") |>
  group_by(cat_id) |>
  mutate(gap_min = as.numeric(difftime(timestamp, lag(timestamp), units = "mins")),
         step_m = haversine_m(lag(lat), lag(lon), lat, lon)) |>
  ungroup() |>
  mutate(dist_home_m = haversine_m(home_lat, home_lon, lat, lon),
         solar_hour = (hour(timestamp) + minute(timestamp) / 60 + lon / 15) %% 24,
         hour = floor_date(timestamp, "hour")) |>
  left_join(weather, by = c("cat_id", "hour")) |>
  group_by(cat_id) |>
  mutate(away = dist_home_m > 50,
         trip_start = away & (is.na(lag(away)) | !lag(away) | gap_min > 30),
         trip_id = if_else(away, cumsum(trip_start), NA)) |>
  ungroup() |>
  transmute(cat_id, timestamp, lat, lon, trip_id,
            dist_home_m = round(dist_home_m, 1),
            step_m = round(step_m, 1),
            gap_min = round(gap_min, 2),
            solar_hour = floor(solar_hour * 100) / 100,
            daylight, temperature_c, precip_mm, wind_kmh, cloud_pct)

movement <- gps_clean |>
  group_by(cat_id) |>
  summarize(n_points = n(),
            first_fix = min(timestamp),
            last_fix = max(timestamp),
            days_tracked = as.numeric(difftime(last_fix, first_fix, units = "days")),
            total_km = sum(step_m[gap_min <= 15], na.rm = TRUE) / 1000,
            roam_radius_m = quantile(dist_home_m, 0.95),
            max_from_home_m = max(dist_home_m),
            pct_night = mean(!daylight, na.rm = TRUE),
            mean_temp_c = mean(temperature_c, na.rm = TRUE)) |>
  mutate(km_per_day = total_km / days_tracked)

longest_trips <- gps_clean |>
  filter(!is.na(trip_id)) |>
  group_by(cat_id, trip_id) |>
  summarize(trip_start = min(timestamp),
            trip_minutes = as.numeric(difftime(max(timestamp), min(timestamp), units = "mins")),
            trip_km = sum(step_m[gap_min <= 15], na.rm = TRUE) / 1000,
            trip_max_m = max(dist_home_m),
            .groups = "drop_last") |>
  mutate(n_trips = n()) |>
  slice_max(trip_km, n = 1, with_ties = FALSE) |>
  ungroup() |>
  transmute(cat_id, n_trips,
            longest_trip_id = trip_id,
            longest_trip_start = trip_start,
            longest_trip_minutes = round(trip_minutes),
            longest_trip_km = round(trip_km, 2),
            longest_trip_max_m = round(trip_max_m))

busiest_days <- gps_clean |>
  mutate(solar_date = as_date(timestamp + lon / 15 * 3600)) |>
  group_by(cat_id, solar_date) |>
  summarize(day_km = sum(step_m[gap_min <= 15], na.rm = TRUE) / 1000, .groups = "drop_last") |>
  slice_max(day_km, n = 1, with_ties = FALSE) |>
  ungroup() |>
  transmute(cat_id, busiest_day = solar_date, busiest_day_km = round(day_km, 2))

cats <- cats_survey |>
  inner_join(homes, by = "cat_id") |>
  left_join(places, by = "cat_id") |>
  left_join(land_cover, by = "cat_id") |>
  left_join(movement, by = "cat_id") |>
  left_join(longest_trips, by = "cat_id") |>
  left_join(busiest_days, by = "cat_id") |>
  mutate(country = if_else(source == "nz" & home_lat > 0, "United Kingdom", country),
         across(c(days_tracked, total_km, km_per_day, roam_radius_m, max_from_home_m, mean_temp_c), \(x) round(x, 2)),
         pct_night = round(pct_night, 3),
         n_trips = replace_na(n_trips, 0)) |>
  select(-source)

dir.create("data/clean", showWarnings = FALSE)
write_csv(cats, "data/clean/cats.csv")
write_csv(gps_clean, "data/clean/gps.csv")
