library(shiny)
library(bslib)
library(tidyverse)
library(DT)
library(leaflet)
library(plotly)
library(scales)

main_countries <- c("United States", "United Kingdom", "Australia", "New Zealand")

country_colors <- c("United States" = "#257de0",
                    "United Kingdom" = "#f47230",
                    "Australia" = "#00b894",
                    "New Zealand" = "#f2a600",
                    "Other" = "#ee7fac")

cats <- read_csv("data/cats.csv", show_col_types = FALSE) |>
  mutate(country_group = if_else(country %in% main_countries, country, "Other"),
         country_color = unname(country_colors[country_group]),
         label = paste0(name, " (", country, ")"))
gps <- read_csv("data/gps.csv.gz", show_col_types = FALSE)
country_summary <- read_csv("data/country-summary.csv", show_col_types = FALSE)
hourly_activity <- read_csv("data/hourly-activity.csv", show_col_types = FALSE)
weather_activity <- read_csv("data/weather-activity.csv", show_col_types = FALSE)
cat_names <- read_csv("data/cat-names.csv", show_col_types = FALSE)

typical_cats <- cats |>
  filter(unusual_track == 0)

stat_card <- function(value, label) {
  div(class = "stat-card", div(class = "stat-value", value), div(class = "stat-label", label))
}

plot_theme <- theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        legend.position = "top")

ui <- navbarPage(
  title = "Where Do Cats Go?",
  theme = bs_theme(version = 5, primary = "#257de0"),
  header = tags$style(HTML("
    .stat-card { background: #f5f7fa; border-radius: 8px; padding: 16px; margin-bottom: 16px; }
    .stat-value { font-size: 2rem; font-weight: 700; }
    .stat-label { color: #666666; }
    .summary { background: #f5f7fa; border-radius: 8px; padding: 12px 16px; margin: 8px 0 24px; }
  ")),

  tabPanel(
    "Overview",
    fluidPage(
      h2("Where do pet cats go when they leave home?"),
      p("Between 2013 and 2017, hundreds of cat owners in six countries clipped GPS collars onto their pets
        for about a week. This dashboard combines those tracks with hourly weather to ask how far pet cats
        roam, when they go out, and whether lifestyle or weather changes their behavior."),
      fluidRow(
        column(3, stat_card(comma(nrow(cats)), "cats tracked")),
        column(3, stat_card(n_distinct(cats$country), "countries")),
        column(3, stat_card(comma(nrow(gps)), "GPS points with weather")),
        column(3, stat_card(paste0(round(median(typical_cats$roam_radius_m)), " m"), "median roaming radius"))
      ),
      h4("Cats by country"),
      DTOutput("country_table"),
      h4("How to use this dashboard"),
      tags$ul(
        tags$li(strong("Data Explorer:"), " filter cats, search for one by name, and follow its track on the map."),
        tags$li(strong("Results:"), " compare countries on daily rhythm, indoor time, and weather."),
        tags$li(strong("About:"), " data sources, methods, and limitations.")
      )
    )
  ),

  tabPanel(
    "Data Explorer",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        checkboxGroupInput("countries", "Country", choices = sort(unique(cats$country)), selected = unique(cats$country)),
        radioButtons("sex", "Sex", choices = c("All", "Female", "Male")),
        radioButtons("hunts", "Hunting", choices = c("All", "Hunters", "Non-hunters")),
        sliderInput("age", "Age (years)", min = 0, max = max(cats$age_years, na.rm = TRUE),
                    value = c(0, max(cats$age_years, na.rm = TRUE))),
        sliderInput("indoors", "Hours indoors per day", min = 0, max = 24, value = c(0, 24)),
        selectizeInput("cat", "Find a cat", choices = NULL,
                       options = list(placeholder = "Type a name")),
        actionButton("clear_cat", "Show all cats")
      ),
      mainPanel(
        width = 9,
        div(class = "summary", textOutput("explorer_summary")),
        leafletOutput("map", height = 480),
        h4("Cat profiles"),
        p("Click a row or a map point to follow that cat."),
        DTOutput("cat_table")
      )
    )
  ),

  tabPanel(
    "Results",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        checkboxGroupInput("result_countries", "Countries to compare", choices = main_countries, selected = main_countries),
        radioButtons("light", "Time of day for the weather plot",
                     choices = c("Day and night" = "All", "Day", "Night")),
        p(class = "text-muted", "Denmark and Canada are left out here because only three cats were tracked there.")
      ),
      mainPanel(
        width = 9,
        h4("When are cats away from home?"),
        plotlyOutput("hourly_plot", height = 360),
        div(class = "summary", textOutput("hourly_summary")),
        h4("Do cats that spend more time indoors roam less?"),
        plotlyOutput("indoor_plot", height = 360),
        div(class = "summary", textOutput("indoor_summary")),
        h4("Does weather keep cats closer to home?"),
        plotlyOutput("weather_plot", height = 360),
        div(class = "summary", textOutput("weather_summary")),
        h4("Most popular cat names"),
        DTOutput("names_table")
      )
    )
  ),

  tabPanel(
    "About",
    fluidPage(
      h2("About the project"),
      p("STAT 440: Statistical Data Management, Fall 2026, University of Illinois Urbana-Champaign."),
      h4("Data"),
      tags$ul(
        tags$li("GPS tracks and owner surveys: Movebank Data Repository, Pet Cats United Kingdom, United States,
                Australia, and New Zealand (CC0)."),
        tags$li("Hourly weather: Open-Meteo Historical Weather API (ERA5 reanalysis), matched to each GPS point by hour and location.")
      ),
      h4("Methods"),
      tags$ol(
        tags$li(strong("Extract:"), " downloaded eight Movebank CSV files and made one Open-Meteo API call per cat with httr and jsonlite."),
        tags$li(strong("Transform:"), " kept the 193,000 GPS points the researchers marked valid, parsed survey answers stored as text,
                estimated each cat's home as the median of its locations, and computed distance from home, step distance with lag(),
                sun-based hour, and an hourly weather join."),
        tags$li(strong("Load:"), " loaded the clean tables into MySQL and built the summary tables in this app with SQL
                (joins, CASE WHEN, GROUP_CONCAT, and RANK() window functions).")
      ),
      h4("Limitations"),
      tags$ul(
        tags$li("Cats were volunteered by their owners, so they are not a random sample of pet cats."),
        tags$li("Hunting, prey, and hours indoors are owner-reported."),
        tags$li("Each cat was tracked for about a week, so seasonal patterns are not visible for any one cat."),
        tags$li("Weather is modeled on a grid of about 10 km and describes the area, not the backyard."),
        tags$li("A point counts as away from home when it is more than 50 m from the cat's home, which absorbs most GPS error.")
      ),
      h4("References"),
      p("Kays R, Dunn RR, Parsons AW, Mcdonald B, Perkins T, Powers S, Shell L, McDonald JL, Cole H, Kikillus H, Woods L,
        Tindle H, Roetman P (2020). The small home ranges and large local ecological impacts of pet cats.",
        em("Animal Conservation."), a("doi:10.1111/acv.12563", href = "https://doi.org/10.1111/acv.12563")),
      p("Zippenfenig P (2023). Open-Meteo.com Weather API.", a("open-meteo.com", href = "https://open-meteo.com")),
      p("Source code:", a("github.com/amykodama/where-do-cats-go", href = "https://github.com/amykodama/where-do-cats-go"))
    )
  )
)

server <- function(input, output, session) {

  filtered_cats <- reactive({
    full_age <- input$age[1] == 0 & input$age[2] == max(cats$age_years, na.rm = TRUE)
    full_indoors <- input$indoors[1] == 0 & input$indoors[2] == 24
    cats |>
      filter(country %in% input$countries,
             input$sex == "All" | sex %in% input$sex,
             input$hunts == "All" | hunts %in% (input$hunts == "Hunters"),
             full_age | between(age_years, input$age[1], input$age[2]),
             full_indoors | between(hrs_indoors, input$indoors[1], input$indoors[2]))
  })

  update_cat_choices <- function(selected = "") {
    choices <- filtered_cats() |>
      arrange(name)
    updateSelectizeInput(session, "cat", choices = setNames(choices$cat_id, choices$label),
                         selected = selected, server = TRUE)
  }

  observe({
    current <- isolate(input$cat)
    update_cat_choices(if (isTRUE(current %in% filtered_cats()$cat_id)) current else "")
  }) |>
    bindEvent(filtered_cats())

  observe(update_cat_choices("")) |>
    bindEvent(input$clear_cat)

  observe({
    req(input$map_marker_click$id %in% cats$cat_id)
    update_cat_choices(input$map_marker_click$id)
  }) |>
    bindEvent(input$map_marker_click)

  observe({
    update_cat_choices(table_data()$cat_id[input$cat_table_rows_selected])
  }) |>
    bindEvent(input$cat_table_rows_selected)

  selected_cat <- reactive({
    cats |>
      filter(cat_id == input$cat)
  })

  output$explorer_summary <- renderText({
    if (nrow(selected_cat()) == 1) {
      cat_row <- selected_cat()
      paste0(cat_row$name, " (", cat_row$country, ") was tracked for ", round(cat_row$days_tracked, 1), " days and logged ",
             comma(cat_row$n_points), " GPS points. Most of the time it stayed within ", round(cat_row$roam_radius_m),
             " m of home, its farthest trip was ", comma(round(cat_row$max_from_home_m)), " m, and it covered about ",
             cat_row$km_per_day, " km per day. ", percent(cat_row$pct_night), " of its points were recorded at night.")
    } else {
      selection <- filtered_cats()
      validate(need(nrow(selection) > 0, "No cats match these filters."))
      paste0("Showing ", comma(nrow(selection)), " cats. Half of them stay within ",
             round(median(selection$roam_radius_m)), " m of home most of the time, they cover a median of ",
             median(selection$km_per_day), " km per day, and ", percent(mean(selection$hunts, na.rm = TRUE)),
             " of their owners say they hunt.")
    }
  })

  output$map <- renderLeaflet({
    base_map <- leaflet() |>
      addProviderTiles(providers$Esri.WorldGrayCanvas)

    if (nrow(selected_cat()) == 1) {
      cat_row <- selected_cat()
      track <- gps |>
        filter(cat_id == cat_row$cat_id) |>
        mutate(period = if_else(daylight, "Day", "Night"))
      base_map |>
        addPolylines(data = track, lng = ~lon, lat = ~lat, weight = 2, opacity = 0.5,
                     color = country_colors[[cat_row$country_group]]) |>
        addCircleMarkers(data = track, lng = ~lon, lat = ~lat, radius = 4, stroke = FALSE, fillOpacity = 0.8,
                         fillColor = ~if_else(period == "Day", "#f2a600", "#6a4ce2"),
                         label = ~paste0(format(timestamp, "%b %d %H:%M UTC"), ", ", round(dist_home_m), " m from home, ",
                                         temperature_c, "°C")) |>
        addCircleMarkers(lng = cat_row$home_lon, lat = cat_row$home_lat, radius = 9, color = "#191919",
                         weight = 2, fillOpacity = 0, label = "Home") |>
        addLegend("bottomright", colors = c("#f2a600", "#6a4ce2"), labels = c("Day", "Night"), opacity = 1, title = cat_row$name)
    } else {
      selection <- filtered_cats()
      validate(need(nrow(selection) > 0, "No cats match these filters."))
      base_map |>
        addCircleMarkers(data = selection, lng = ~home_lon, lat = ~home_lat, layerId = ~cat_id,
                         radius = 6, stroke = TRUE, color = "#ffffff", weight = 1, fillOpacity = 0.85,
                         fillColor = ~country_color,
                         label = ~paste0(label, ": roams within ", round(roam_radius_m), " m")) |>
        addLegend("bottomright", colors = unname(country_colors[sort(unique(selection$country_group))]), opacity = 1,
                  labels = sort(unique(selection$country_group)), title = "Country")
    }
  })

  table_data <- reactive({
    filtered_cats() |>
      arrange(name)
  })

  output$cat_table <- renderDT({
    table_data() |>
      transmute(Name = name, Country = country, Sex = sex, Age = age_years,
                Hunts = if_else(hunts, "Yes", "No"), `Prey per month` = prey_per_month,
                `Hours indoors` = hrs_indoors, `Roaming radius (m)` = round(roam_radius_m),
                `km per day` = km_per_day, `Days tracked` = round(days_tracked, 1)) |>
      datatable(rownames = FALSE, selection = "single",
                options = list(pageLength = 10, scrollX = TRUE))
  })

  output$country_table <- renderDT({
    country_summary |>
      transmute(Country = country, Cats = n_cats, `GPS points` = n_points,
                `Avg roaming radius (m)` = avg_roam_radius_m, `Avg km per day` = avg_km_per_day,
                `% hunters` = pct_hunters, `Avg prey per month` = avg_prey_per_month,
                `Avg hours indoors` = avg_hrs_indoors) |>
      datatable(rownames = FALSE, options = list(dom = "t", ordering = TRUE)) |>
      formatRound("GPS points", digits = 0)
  })

  hourly_data <- reactive({
    validate(need(length(input$result_countries) > 0, "Pick at least one country."))
    hourly_activity |>
      filter(country %in% input$result_countries)
  })

  output$hourly_plot <- renderPlotly({
    hourly_plot <- hourly_data() |>
      ggplot(aes(x = solar_hour, y = pct_away_from_home, color = country, group = country,
                 text = paste0(country, "<br>", solar_hour, ":00<br>", pct_away_from_home, "% away from home"))) +
      geom_line(linewidth = 0.8) +
      geom_point(size = 1.5) +
      scale_color_manual(values = country_colors) +
      scale_x_continuous(breaks = seq(0, 21, 3), labels = paste0(seq(0, 21, 3), ":00")) +
      labs(x = "Sun-based hour of day", y = "% of GPS points away from home", color = NULL) +
      plot_theme
    ggplotly(hourly_plot, tooltip = "text") |>
      layout(legend = list(orientation = "h", y = 1.15)) |>
      config(displayModeBar = FALSE)
  })

  output$hourly_summary <- renderText({
    pooled <- hourly_data() |>
      group_by(solar_hour) |>
      summarize(pct_away = weighted.mean(pct_away_from_home, n_points))
    peak <- slice_max(pooled, pct_away, n = 1, with_ties = FALSE)
    low <- slice_min(pooled, pct_away, n = 1, with_ties = FALSE)
    paste0("Across the selected countries, cats are most likely to be away from home around ", peak$solar_hour,
           ":00 (", round(peak$pct_away, 1), "% of points) and least likely around ", low$solar_hour, ":00 (",
           round(low$pct_away, 1), "%).")
  })

  indoor_data <- reactive({
    validate(need(length(input$result_countries) > 0, "Pick at least one country."))
    typical_cats |>
      filter(country %in% input$result_countries, !is.na(hrs_indoors), !is.na(hunts)) |>
      mutate(hunter = if_else(hunts, "Hunters", "Non-hunters"))
  })

  output$indoor_plot <- renderPlotly({
    indoor_plot <- indoor_data() |>
      ggplot(aes(x = hrs_indoors, y = roam_radius_m, color = hunter,
                 text = paste0(label, "<br>", hrs_indoors, " h indoors<br>roams within ", round(roam_radius_m), " m"))) +
      geom_jitter(width = 0.3, height = 0, size = 2, alpha = 0.7) +
      scale_y_log10(labels = label_comma()) +
      scale_color_manual(values = c("Hunters" = "#257de0", "Non-hunters" = "#f47230")) +
      labs(x = "Hours indoors per day (owner-reported)", y = "Roaming radius (m, log scale)", color = NULL) +
      plot_theme
    ggplotly(indoor_plot, tooltip = "text") |>
      layout(legend = list(orientation = "h", y = 1.15)) |>
      config(displayModeBar = FALSE)
  })

  output$indoor_summary <- renderText({
    indoor <- indoor_data()
    rho <- cor(indoor$hrs_indoors, indoor$roam_radius_m, method = "spearman")
    by_indoors <- indoor |>
      group_by(mostly_inside = hrs_indoors >= 12) |>
      summarize(radius = median(roam_radius_m))
    paste0("For these ", nrow(indoor), " cats, the rank correlation between hours indoors and roaming radius is ",
           round(rho, 2), ". Cats inside 12 or more hours a day roam a median of ",
           round(by_indoors$radius[by_indoors$mostly_inside]), " m, compared with ",
           round(by_indoors$radius[!by_indoors$mostly_inside]), " m for cats inside less.")
  })

  weather_data <- reactive({
    validate(need(length(input$result_countries) > 0, "Pick at least one country."))
    weather_activity |>
      filter(country %in% input$result_countries, input$light == "All" | light == input$light) |>
      group_by(temperature_band, rain) |>
      summarize(avg_dist_home_m = weighted.mean(avg_dist_home_m, n_points),
                n_points = sum(n_points), .groups = "drop") |>
      mutate(temperature_band = factor(temperature_band, levels = c("Cold", "Mild", "Warm")))
  })

  output$weather_plot <- renderPlotly({
    weather_plot <- weather_data() |>
      ggplot(aes(x = temperature_band, y = avg_dist_home_m, fill = rain,
                 text = paste0(temperature_band, ", ", rain, "<br>", round(avg_dist_home_m), " m from home on average<br>",
                               comma(n_points), " GPS points"))) +
      geom_col(position = position_dodge(width = 0.8), width = 0.7) +
      scale_fill_manual(values = c("Dry" = "#f47230", "Rain" = "#257de0")) +
      labs(x = "Temperature (cold under 10°C, mild 10 to 20°C, warm 20°C and up)",
           y = "Average distance from home (m)", fill = NULL) +
      plot_theme
    ggplotly(weather_plot, tooltip = "text") |>
      layout(legend = list(orientation = "h", y = 1.15)) |>
      config(displayModeBar = FALSE)
  })

  output$weather_summary <- renderText({
    by_rain <- weather_data() |>
      group_by(rain) |>
      summarize(dist = weighted.mean(avg_dist_home_m, n_points), n = sum(n_points))
    paste0("During rainy hours cats were an average of ", round(by_rain$dist[by_rain$rain == "Rain"]),
           " m from home, compared with ", round(by_rain$dist[by_rain$rain == "Dry"]), " m in dry hours. Rain covers only ",
           percent(by_rain$n[by_rain$rain == "Rain"] / sum(by_rain$n)), " of these GPS points.")
  })

  output$names_table <- renderDT({
    cat_names |>
      transmute(Rank = name_rank, Name = name, Cats = n_cats, Countries = countries) |>
      datatable(rownames = FALSE, options = list(pageLength = 10))
  })
}

shinyApp(ui = ui, server = server)
