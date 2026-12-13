library(tidyverse)
library(DBI)

cats <- read_csv("data/clean/cats.csv", show_col_types = FALSE)
gps <- read_csv("data/clean/gps.csv", show_col_types = FALSE)

server <- dbConnect(
  drv = RMariaDB::MariaDB(),
  user = "root",
  password = Sys.getenv("MYSQL_PASSWORD"),
  host = "localhost")

dbExecute(server, "CREATE DATABASE IF NOT EXISTS where_do_cats_go;")
dbDisconnect(server)

con <- dbConnect(
  drv = RMariaDB::MariaDB(),
  user = "root",
  password = Sys.getenv("MYSQL_PASSWORD"),
  host = "localhost",
  dbname = "where_do_cats_go")

dbWriteTable(con, "cats", cats, overwrite = TRUE)
dbWriteTable(con, "gps", gps, overwrite = TRUE)

cats_app <- dbGetQuery(con, "
  SELECT *,
         CASE WHEN max_from_home_m > 50000 THEN 1 ELSE 0 END AS unusual_track,
         RANK() OVER (PARTITION BY country ORDER BY km_per_day DESC) AS country_rank_km_per_day
  FROM cats
  ORDER BY country, country_rank_km_per_day;") |>
  mutate(across(c(fixed, hunts, inside_overnight, food_dry, food_wet, food_other), as.logical))

dbWriteTable(con, "cats_app", cats_app, overwrite = TRUE)

country_summary <- dbGetQuery(con, "
  SELECT country,
         COUNT(*) AS n_cats,
         SUM(n_points) AS n_points,
         ROUND(AVG(roam_radius_m), 1) AS avg_roam_radius_m,
         ROUND(AVG(km_per_day), 2) AS avg_km_per_day,
         ROUND(AVG(hunts) * 100, 1) AS pct_hunters,
         ROUND(AVG(prey_per_month), 1) AS avg_prey_per_month,
         ROUND(AVG(hrs_indoors), 1) AS avg_hrs_indoors,
         RANK() OVER (ORDER BY AVG(km_per_day) DESC) AS rank_km_per_day
  FROM cats_app
  WHERE unusual_track = 0
  GROUP BY country
  ORDER BY rank_km_per_day;")

hourly_activity <- dbGetQuery(con, "
  SELECT c.country,
         FLOOR(g.solar_hour) AS solar_hour,
         COUNT(*) AS n_points,
         ROUND(AVG(g.dist_home_m), 1) AS avg_dist_home_m,
         ROUND(AVG(CASE WHEN g.dist_home_m > 50 THEN 1 ELSE 0 END) * 100, 1) AS pct_away_from_home
  FROM gps AS g
  INNER JOIN cats_app AS c ON g.cat_id = c.cat_id
  WHERE c.unusual_track = 0
  GROUP BY c.country, FLOOR(g.solar_hour)
  ORDER BY c.country, solar_hour;")

weather_activity <- dbGetQuery(con, "
  SELECT c.country,
         CASE WHEN g.precip_mm > 0 THEN 'Rain' ELSE 'Dry' END AS rain,
         CASE WHEN g.daylight = 1 THEN 'Day' ELSE 'Night' END AS light,
         CASE WHEN g.temperature_c < 10 THEN 'Cold'
              WHEN g.temperature_c < 20 THEN 'Mild'
              ELSE 'Warm' END AS temperature_band,
         COUNT(*) AS n_points,
         ROUND(AVG(g.dist_home_m), 1) AS avg_dist_home_m,
         ROUND(AVG(g.step_m / g.gap_min), 2) AS avg_speed_m_per_min
  FROM gps AS g
  INNER JOIN cats_app AS c ON g.cat_id = c.cat_id
  WHERE c.unusual_track = 0 AND g.gap_min BETWEEN 1 AND 15
  GROUP BY c.country, rain, light, temperature_band
  ORDER BY c.country, rain, light, temperature_band;")

cat_names <- dbGetQuery(con, "
  SELECT REGEXP_REPLACE(name, '[0-9]+$', '') AS name,
         COUNT(*) AS n_cats,
         COUNT(DISTINCT country) AS n_countries,
         GROUP_CONCAT(DISTINCT country ORDER BY country SEPARATOR ', ') AS countries,
         RANK() OVER (ORDER BY COUNT(*) DESC) AS name_rank
  FROM cats_app
  GROUP BY REGEXP_REPLACE(name, '[0-9]+$', '')
  ORDER BY name_rank, name;")

prey_distribution <- dbGetQuery(con, "
  SELECT country,
         CASE WHEN prey_per_month = 0 THEN 'None'
              WHEN prey_per_month < 1 THEN 'Less than 1'
              WHEN prey_per_month < 4 THEN '1 to 3'
              WHEN prey_per_month < 8 THEN '4 to 7'
              ELSE '8 or more' END AS prey_band,
         COUNT(*) AS n_cats,
         ROUND(COUNT(*) * 100 / SUM(COUNT(*)) OVER (PARTITION BY country), 1) AS pct_cats
  FROM cats_app
  WHERE prey_per_month IS NOT NULL
  GROUP BY country, prey_band
  ORDER BY country, prey_band;")

green_summary <- dbGetQuery(con, "
  SELECT country,
         CASE WHEN green_pct_500m < 25 THEN 'Under 25%'
              WHEN green_pct_500m < 50 THEN '25 to 50%'
              WHEN green_pct_500m < 75 THEN '50 to 75%'
              ELSE '75% or more' END AS green_band,
         COUNT(*) AS n_cats,
         COUNT(prey_per_month) AS n_prey,
         ROUND(AVG(prey_per_month), 2) AS avg_prey_per_month,
         ROUND(AVG(hunts) * 100, 1) AS pct_hunters,
         ROUND(AVG(roam_radius_m), 1) AS avg_roam_radius_m
  FROM cats_app
  WHERE unusual_track = 0
  GROUP BY country, green_band
  ORDER BY country, green_band;")

dbDisconnect(con)

output_files <- list("cats.csv" = cats_app,
                     "gps.csv.gz" = gps,
                     "country-summary.csv" = country_summary,
                     "hourly-activity.csv" = hourly_activity,
                     "weather-activity.csv" = weather_activity,
                     "cat-names.csv" = cat_names,
                     "prey-distribution.csv" = prey_distribution,
                     "green-summary.csv" = green_summary)

for (folder in c("app/data", "slides/data")) {
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  iwalk(output_files, ~ write_csv(.x, file.path(folder, .y)))
}
