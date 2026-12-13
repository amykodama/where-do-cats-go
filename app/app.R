library(shiny)
library(bslib)
library(tidyverse)
library(DT)
library(leaflet)
library(plotly)
library(scales)

main_countries <- c("United States", "United Kingdom", "Australia", "New Zealand")
settings <- c("City", "Town", "Village or rural")

country_colors <- c("United States" = "#257de0",
                    "United Kingdom" = "#f47230",
                    "Australia" = "#00b894",
                    "New Zealand" = "#f2a600",
                    "Other" = "#ee7fac")

prey_colors <- c("None" = "#c8c8c8",
                 "Less than 1" = "#84b9f3",
                 "1 to 3" = "#519ced",
                 "4 to 7" = "#2370cd",
                 "8 or more" = "#0f4a96")

cats <- read_csv("data/cats.csv", show_col_types = FALSE) |>
  mutate(country_group = if_else(country %in% main_countries, country, "Other"),
         country_color = unname(country_colors[country_group]),
         label = paste0(name, " (", country, ")")) |>
  group_by(country) |>
  mutate(radius_percentile = round(percent_rank(roam_radius_m) * 100)) |>
  ungroup()
gps <- read_csv("data/gps.csv.gz", show_col_types = FALSE)
country_summary <- read_csv("data/country-summary.csv", show_col_types = FALSE)
hourly_activity <- read_csv("data/hourly-activity.csv", show_col_types = FALSE)
weather_activity <- read_csv("data/weather-activity.csv", show_col_types = FALSE)
prey_distribution <- read_csv("data/prey-distribution.csv", show_col_types = FALSE)
green_summary <- read_csv("data/green-summary.csv", show_col_types = FALSE)
cat_names <- read_csv("data/cat-names.csv", show_col_types = FALSE)

typical_cats <- cats |>
  filter(unusual_track == 0)

age_max <- ceiling(max(cats$age_years, na.rm = TRUE))
trip_max <- ceiling(quantile(cats$longest_trip_km, 0.99, na.rm = TRUE))

cluster_icon <- JS("function(cluster) {
  return new L.DivIcon({
    html: '<div><span>' + cluster.getChildCount() + '</span></div>',
    className: 'cat-cluster',
    iconSize: new L.Point(42, 42)
  });
}")

plot_theme <- theme_minimal(base_size = 13) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        legend.position = "top")

finish_plot <- function(plot) {
  ggplotly(plot, tooltip = "text") |>
    layout(legend = list(orientation = "h", y = 1.12)) |>
    config(displayModeBar = FALSE)
}

finding_card <- function(title, plot_id, summary_id, guess = NULL, height = 360) {
  card(
    card_header(title),
    plotlyOutput(plot_id, height = height),
    div(class = "summary", textOutput(summary_id)),
    if (is.character(guess)) p(class = "guess", paste("Just a guess:", guess)) else guess
  )
}

with_the <- function(country) {
  if_else(country %in% c("United States", "United Kingdom"), paste("the", country), country)
}

profile_row <- function(label, value) {
  tags$tr(tags$th(label), tags$td(value))
}

paw_icon <- HTML("<svg viewBox='0 0 100 100' width='26' height='26' style='margin-right: 8px; vertical-align: -5px;'>
  <g fill='#257de0'><ellipse cx='50' cy='68' rx='22' ry='18'/>
  <ellipse cx='21' cy='43' rx='9' ry='12' transform='rotate(-20 21 43)'/>
  <ellipse cx='39' cy='25' rx='9' ry='12' transform='rotate(-8 39 25)'/>
  <ellipse cx='61' cy='25' rx='9' ry='12' transform='rotate(8 61 25)'/>
  <ellipse cx='79' cy='43' rx='9' ry='12' transform='rotate(20 79 43)'/></g></svg>")

ui <- page_navbar(
  title = tags$span(paw_icon, "Where Do Cats Go?"),
  window_title = "Where Do Cats Go?",
  fillable = FALSE,
  theme = bs_theme(version = 5, primary = "#257de0", bg = "#fffbea", fg = "#3d2c22",
                   base_font = font_google("Playpen Sans"), heading_font = font_google("Fontdiner Swanky"),
                   font_scale = 0.95, "headings-color" = "#de6a8c",
                   "card-bg" = "#ffffff", "card-border-radius" = "16px"),
  header = tags$style(HTML("
    .navbar-brand, .card-header { color: #de6a8c; font-family: 'Fontdiner Swanky', Georgia, serif; }
    .card-header { font-size: 1.15rem; }
    .summary { background: #fffbea; border-radius: 8px; padding: 12px 16px; margin-top: 8px; }
    .guess { color: #666666; font-style: italic; margin: 8px 0 0; }
    .cat-cluster div { width: 42px; height: 42px; border-radius: 50%; background: rgba(37, 125, 224, 0.9);
                       border: 2px solid #ffffff; color: #ffffff; font-weight: 700;
                       display: flex; align-items: center; justify-content: center; }
    .profile-table th { font-weight: 500; color: #666666; padding: 4px 12px 4px 0; vertical-align: top; }
    .profile-table td { padding: 4px 0; }
  ")),

  nav_panel(
    "Overview",
    layout_columns(
      col_widths = c(7, 5),
      card(
        card_header("A mouse at Thanksgiving"),
        layout_columns(
          col_widths = c(7, 5),
          div(
            p("Over Thanksgiving in New Jersey, I watched a cat with access to the outdoors carry a live mouse
              through its cat door. The mouse got loose in the house in the middle of the holiday, and the family
              told me this happens all the time. That made me wonder: is this normal cat behavior, and how often
              does it happen?"),
            p("This project follows 930 pet cats that wore GPS collars for about a week in six countries, along
              with their owners' answers about hunting, to find out where cats go, when they go out, and how
              often they bring something back.")
          ),
          tags$img(src = "cat-door.jpg", alt = "A gray Scottish Fold cat looking through a glass door above a cat flap",
                   style = "width: 100%; border-radius: 16px;")
        )
      ),
      card(
        card_header("Questions"),
        tags$ol(
          tags$li("How often do pet cats bring prey home?"),
          tags$li("How far from home do cats actually go, and when?"),
          tags$li("Do cats in cities, towns, and rural areas behave differently?"),
          tags$li("Do green land, time indoors, or weather change how far cats roam?")
        )
      )
    ),
    layout_column_wrap(
      width = 1 / 4,
      value_box("Cats tracked", comma(nrow(cats))),
      value_box("Countries", n_distinct(cats$country)),
      value_box("Owners who say their cat hunts", percent(mean(cats$hunts, na.rm = TRUE))),
      value_box("Typical prey brought home", paste(median(cats$prey_per_month, na.rm = TRUE), "per month"))
    ),
    card(card_header("Cats by country"), DTOutput("country_table")),
    card(
      card_header("How to use this dashboard"),
      tags$ul(
        tags$li(strong("Data Explorer:"), " filter cats, search for one by name, and open its profile and GPS track."),
        tags$li(strong("Results:"), " each card answers one question and updates with the countries you pick."),
        tags$li(strong("About:"), " data sources, methods, and limitations.")
      )
    )
  ),

  nav_panel(
    "Data Explorer",
    layout_sidebar(
      sidebar = sidebar(
        width = 300,
        checkboxGroupInput("countries", "Country", choices = sort(unique(cats$country)), selected = unique(cats$country)),
        checkboxGroupInput("settings", "Where they live", choices = settings, selected = settings),
        radioButtons("sex", "Sex", choices = c("All", "Female", "Male"), inline = TRUE),
        radioButtons("hunts", "Hunting", choices = c("All", "Hunters", "Non-hunters"), inline = TRUE),
        sliderInput("age", "Age (years)", min = 0, max = age_max, value = c(0, age_max)),
        sliderInput("indoors", "Hours indoors per day", min = 0, max = 24, value = c(0, 24)),
        sliderInput("trip", "Longest single trip (km)", min = 0, max = trip_max, value = c(0, trip_max), step = 0.1),
        selectizeInput("cat", "Find a cat", choices = NULL, options = list(placeholder = "Type a name")),
        actionButton("reset", "Reset filters", class = "btn-outline-primary")
      ),
      layout_column_wrap(
        width = 1 / 4,
        value_box("Cats shown", textOutput("n_shown")),
        value_box("Median roaming radius", textOutput("median_radius")),
        value_box("Median distance per day", textOutput("median_km")),
        value_box("Hunters", textOutput("pct_hunters"))
      ),
      layout_columns(
        col_widths = c(8, 4),
        card(
          card_header("Where the cats live"),
          leafletOutput("map", height = 520),
          p(class = "text-muted small", "Zoom into a bubble to split it into individual homes. Click a home to open that cat's profile.")
        ),
        card(card_header("Cat profile"), uiOutput("profile"))
      ),
      card(
        card_header("Cat profiles table"),
        p(class = "text-muted small", "Search, sort, or click a row to open that cat's profile."),
        DTOutput("cat_table")
      )
    )
  ),

  nav_panel(
    "Results",
    layout_sidebar(
      sidebar = sidebar(
        width = 280,
        checkboxGroupInput("result_countries", "Countries to compare", choices = main_countries, selected = main_countries),
        radioButtons("light", "Time of day for the weather card", choices = c("Day and night" = "All", "Day", "Night")),
        p(class = "text-muted small", "Denmark and Canada are left out here because only three cats were tracked there.")
      ),
      finding_card("How often do cats bring prey home?", "prey_plot", "prey_summary"),
      finding_card("How far from home do cats roam?", "radius_plot", "radius_summary"),
      finding_card("When are cats away from home?", "hourly_plot", "hourly_summary",
                   guess = uiOutput("hourly_guess"), height = 480),
      finding_card("Do city cats roam less than rural cats?", "setting_plot", "setting_summary"),
      finding_card("Do cats with more green land around home bring back more prey?", "green_plot", "green_summary",
                   guess = "more grass, more mice."),
      finding_card("Do cats that spend more time indoors roam less?", "indoor_plot", "indoor_summary"),
      finding_card("Does weather keep cats closer to home?", "weather_plot", "weather_summary",
                   guess = "nobody likes wet paws."),
      card(card_header("Most popular cat names"), DTOutput("names_table"))
    )
  ),

  nav_panel(
    "About",
    card(
      card_header("About the project"),
      p("Created by Amy Kodama for STAT 440: Statistical Data Management, Fall 2026, University of Illinois Urbana-Champaign."),
      h5("Data"),
      tags$ul(
        tags$li("GPS tracks and owner surveys: Movebank Data Repository, Pet Cats United Kingdom, United States,
                Australia, and New Zealand (CC0)."),
        tags$li("Hourly weather: Open-Meteo Historical Weather API, matched to each GPS point by hour and location."),
        tags$li("Neighborhood and setting: OpenStreetMap Nominatim reverse geocoding of each cat's home area."),
        tags$li("Green land: ESA WorldCover 2021 satellite land cover at 10 m, summarized as the share of trees, shrubs,
                grass, cropland, and wetland within 500 m of each home.")
      ),
      h5("Methods"),
      tags$ol(
        tags$li(strong("Extract:"), " downloaded eight Movebank CSV files, called two web APIs with httr and jsonlite, and read satellite land cover with terra."),
        tags$li(strong("Transform:"), " kept the 193,000 GPS points the researchers marked valid, parsed survey answers stored as text,
                estimated each cat's home as the median of its locations, split each track into trips away from home,
                and joined weather, neighborhood, and land cover."),
        tags$li(strong("Load:"), " loaded the clean tables into MySQL and built the summary tables in this app with SQL
                (joins, CASE WHEN, GROUP_CONCAT, and window functions).")
      ),
      h5("Definitions"),
      tags$ul(
        tags$li(strong("Roaming radius:"), " the distance from home that a cat stays within 95% of the time."),
        tags$li(strong("Away from home:"), " more than 50 m from home, which absorbs most GPS error."),
        tags$li(strong("Trip:"), " a run of GPS points away from home, ending when the cat returns or the collar goes quiet for 30 minutes."),
        tags$li(strong("Sun-based hour:"), " clock time shifted by longitude, so noon is when the sun is highest.")
      ),
      h5("Limitations"),
      tags$ul(
        tags$li("Cats were volunteered by their owners, so they are not a random sample of pet cats."),
        tags$li("Hunting, prey, and hours indoors are owner-reported, and owners only see the prey that comes home."),
        tags$li("Each cat was tracked for about a week, in different seasons in different countries."),
        tags$li("Weather is modeled on a grid of about 10 km, and the place data describe 2021 and today, not 2013 to 2017."),
        tags$li("To protect the volunteers' privacy, the app shows neighborhoods but no addresses, and the map adds no detail beyond street level.")
      ),
      h5("References"),
      p("Kays R, Dunn RR, Parsons AW, Mcdonald B, Perkins T, Powers S, Shell L, McDonald JL, Cole H, Kikillus H, Woods L,
        Tindle H, Roetman P (2020). The small home ranges and large local ecological impacts of pet cats.",
        em("Animal Conservation."), a("doi:10.1111/acv.12563", href = "https://doi.org/10.1111/acv.12563")),
      p("Zippenfenig P (2023). Open-Meteo.com Weather API.", a("open-meteo.com", href = "https://open-meteo.com")),
      p("Zanaga D, et al. (2022). ESA WorldCover 10 m 2021 v200.", a("doi:10.5281/zenodo.7254221", href = "https://doi.org/10.5281/zenodo.7254221")),
      p("OpenStreetMap contributors. Map data available under the Open Database License.",
        a("openstreetmap.org/copyright", href = "https://www.openstreetmap.org/copyright")),
      p("Slideshow:", a("Where Do Cats Go? slides", href = "https://01a26d7f-79ee-36f4-5e56-978e3119f305.share.connect.posit.cloud/")),
      p("Source code:", a("github.com/amykodama/where-do-cats-go", href = "https://github.com/amykodama/where-do-cats-go"))
    )
  )
)

server <- function(input, output, session) {

  filtered_cats <- reactive({
    full_age <- input$age[1] == 0 & input$age[2] == age_max
    full_indoors <- input$indoors[1] == 0 & input$indoors[2] == 24
    full_trip <- input$trip[1] == 0 & input$trip[2] == trip_max
    trip_upper <- if (input$trip[2] == trip_max) Inf else input$trip[2]
    cats |>
      filter(country %in% input$countries,
             setting %in% input$settings,
             input$sex == "All" | sex %in% input$sex,
             input$hunts == "All" | hunts %in% (input$hunts == "Hunters"),
             full_age | between(age_years, input$age[1], input$age[2]),
             full_indoors | between(hrs_indoors, input$indoors[1], input$indoors[2]),
             full_trip | between(longest_trip_km, input$trip[1], trip_upper))
  })

  update_cat_choices <- function(selected = "") {
    choices <- filtered_cats() |>
      arrange(name)
    updateSelectizeInput(session, "cat", choices = setNames(choices$cat_id, choices$label),
                         selected = selected, server = TRUE)
  }

  observe(update_cat_choices("")) |>
    bindEvent(filtered_cats())

  observe({
    updateCheckboxGroupInput(session, "countries", selected = unique(cats$country))
    updateCheckboxGroupInput(session, "settings", selected = settings)
    updateRadioButtons(session, "sex", selected = "All")
    updateRadioButtons(session, "hunts", selected = "All")
    updateSliderInput(session, "age", value = c(0, age_max))
    updateSliderInput(session, "indoors", value = c(0, 24))
    updateSliderInput(session, "trip", value = c(0, trip_max))
    update_cat_choices("")
  }) |>
    bindEvent(input$reset)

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

  output$n_shown <- renderText(comma(nrow(filtered_cats())))
  output$median_radius <- renderText({
    validate(need(nrow(filtered_cats()) > 0, "None"))
    paste(round(median(filtered_cats()$roam_radius_m)), "m")
  })
  output$median_km <- renderText({
    validate(need(nrow(filtered_cats()) > 0, "None"))
    paste(median(filtered_cats()$km_per_day), "km")
  })
  output$pct_hunters <- renderText({
    validate(need(nrow(filtered_cats()) > 0, "None"))
    percent(mean(filtered_cats()$hunts, na.rm = TRUE))
  })

  output$profile <- renderUI({
    if (nrow(selected_cat()) != 1) {
      return(p(class = "text-muted", "Pick a cat from the search box, the map, or the table to see its profile and GPS track."))
    }
    cat_row <- selected_cat()
    tagList(
      h4(cat_row$name),
      p(class = "text-muted", paste0(cat_row$neighborhood, ", ", cat_row$country, " (", str_to_lower(cat_row$setting), ")")),
      tags$table(
        class = "profile-table",
        profile_row("Age", if (is.na(cat_row$age_years)) "Unknown" else paste(cat_row$age_years, if_else(cat_row$age_years == 1, "year", "years"))),
        profile_row("Sex", coalesce(cat_row$sex, "Unknown")),
        profile_row("Hunts", case_when(is.na(cat_row$hunts) ~ "Unknown",
                                       cat_row$hunts ~ paste0("Yes, about ", coalesce(cat_row$prey_per_month, 0), " prey per month"),
                                       .default = "No")),
        profile_row("Hours indoors", if (is.na(cat_row$hrs_indoors)) "Unknown" else paste(cat_row$hrs_indoors, "per day")),
        profile_row("Roaming radius", paste0(round(cat_row$roam_radius_m), " m, farther than ", cat_row$radius_percentile,
                                             "% of cats in ", with_the(cat_row$country))),
        profile_row("Green land nearby", paste0(cat_row$green_pct_500m, "% of land within 500 m")),
        profile_row("Distance per day", paste(cat_row$km_per_day, "km")),
        profile_row("Farthest point", paste(comma(round(cat_row$max_from_home_m)), "m from home")),
        profile_row("Longest trip", if (is.na(cat_row$longest_trip_id)) "No trips away from home" else
          paste0(cat_row$longest_trip_km, " km over ", cat_row$longest_trip_minutes, " minutes on ",
                 format(cat_row$longest_trip_start, "%b %d, %Y"))),
        profile_row("Busiest day", paste0(format(cat_row$busiest_day, "%A, %b %d"), ", ", cat_row$busiest_day_km, " km")),
        profile_row("Points at night", percent(cat_row$pct_night)),
        profile_row("Tracked", paste(round(cat_row$days_tracked, 1), "days"))
      ),
      actionLink("clear_cat", "Back to all cats")
    )
  })

  output$map <- renderLeaflet({
    base_map <- leaflet(options = leafletOptions(maxZoom = 19)) |>
      addProviderTiles(providers$Esri.WorldGrayCanvas,
                       options = providerTileOptions(maxNativeZoom = 16, maxZoom = 19))

    if (nrow(selected_cat()) == 1) {
      cat_row <- selected_cat()
      track <- gps |>
        filter(cat_id == cat_row$cat_id) |>
        mutate(period = if_else(daylight, "Day", "Night"))
      longest_trip <- track |>
        filter(trip_id == cat_row$longest_trip_id)
      base_map |>
        addPolylines(data = track, lng = ~lon, lat = ~lat, weight = 1.5, opacity = 0.4, color = "#666666") |>
        addPolylines(data = longest_trip, lng = ~lon, lat = ~lat, weight = 4, opacity = 0.9, color = "#ec4647") |>
        addCircleMarkers(data = track, lng = ~lon, lat = ~lat, radius = 4, stroke = FALSE, fillOpacity = 0.8,
                         fillColor = ~if_else(period == "Day", "#f2a600", "#6a4ce2"),
                         label = ~paste0(format(timestamp, "%b %d %H:%M UTC"), ", ", round(dist_home_m), " m from home, ",
                                         temperature_c, "°C")) |>
        addCircleMarkers(lng = cat_row$home_lon, lat = cat_row$home_lat, radius = 9, color = "#191919",
                         weight = 2, fillOpacity = 0, label = "Home") |>
        addLegend("bottomright", colors = c("#f2a600", "#6a4ce2", "#ec4647"),
                  labels = c("Day", "Night", "Longest trip"), opacity = 1, title = cat_row$name) |>
        fitBounds(min(track$lon), min(track$lat), max(track$lon), max(track$lat))
    } else {
      selection <- filtered_cats()
      validate(need(nrow(selection) > 0, "No cats match these filters."))
      base_map |>
        addCircleMarkers(data = selection, lng = ~home_lon, lat = ~home_lat, layerId = ~cat_id,
                         radius = 7, stroke = TRUE, color = "#ffffff", weight = 1, fillOpacity = 0.9,
                         fillColor = ~country_color,
                         label = ~paste0(label, ", ", neighborhood, ": roams within ", round(roam_radius_m), " m"),
                         clusterOptions = markerClusterOptions(iconCreateFunction = cluster_icon,
                                                               showCoverageOnHover = FALSE)) |>
        fitBounds(min(selection$home_lon), min(selection$home_lat), max(selection$home_lon), max(selection$home_lat)) |>
        addLegend("bottomright", colors = unname(country_colors[sort(unique(selection$country_group))]),
                  labels = sort(unique(selection$country_group)), opacity = 1, title = "Country")
    }
  })

  table_data <- reactive({
    filtered_cats() |>
      arrange(name)
  })

  output$cat_table <- renderDT({
    table_data() |>
      transmute(Name = name, Country = country, Neighborhood = neighborhood, Setting = setting,
                Sex = sex, Age = age_years, Hunts = if_else(hunts, "Yes", "No"),
                `Prey per month` = prey_per_month, `Hours indoors` = hrs_indoors,
                `Roaming radius (m)` = round(roam_radius_m), `km per day` = km_per_day,
                `Green land (%)` = green_pct_500m, `Longest trip (km)` = longest_trip_km) |>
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

  result_countries <- reactive({
    validate(need(length(input$result_countries) > 0, "Pick at least one country."))
    input$result_countries
  })

  result_cats <- reactive({
    typical_cats |>
      filter(country %in% result_countries())
  })

  prey_data <- reactive({
    prey_distribution |>
      filter(country %in% result_countries()) |>
      mutate(prey_band = factor(prey_band, levels = names(prey_colors)))
  })

  output$prey_plot <- renderPlotly({
    prey_plot <- prey_data() |>
      ggplot(aes(x = pct_cats, y = country, fill = fct_rev(prey_band),
                 text = paste0(country, "<br>", prey_band, " prey per month<br>", pct_cats, "% of cats (", n_cats, ")"))) +
      geom_col(width = 0.6) +
      scale_fill_manual(values = prey_colors, breaks = names(prey_colors)) +
      labs(x = "% of cats", y = NULL, fill = "Prey brought home per month") +
      plot_theme +
      theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line())
    finish_plot(prey_plot)
  })

  output$prey_summary <- renderText({
    pooled <- prey_data() |>
      group_by(prey_band) |>
      summarize(n_cats = sum(n_cats)) |>
      mutate(share = n_cats / sum(n_cats))
    weekly <- sum(pooled$share[pooled$prey_band %in% c("4 to 7", "8 or more")])
    none <- pooled$share[pooled$prey_band == "None"]
    paste0("Across the selected countries, ", percent(1 - none), " of owners say their cat brings home at least some prey, and ",
           percent(weekly), " say it happens about once a week or more. A mouse at the cat door is common, not strange.")
  })

  output$radius_plot <- renderPlotly({
    radius_plot <- result_cats() |>
      ggplot(aes(x = country, y = roam_radius_m)) +
      geom_boxplot(outlier.shape = NA, fill = "#cce3fd", color = "#1b64be", width = 0.5) +
      geom_jitter(aes(text = paste0(label, "<br>roams within ", round(roam_radius_m), " m")),
                  width = 0.15, height = 0, size = 1.2, alpha = 0.35, color = "#1b64be") +
      scale_y_log10(labels = label_comma()) +
      labs(x = NULL, y = "Roaming radius (m, log scale)") +
      plot_theme
    finish_plot(radius_plot)
  })

  output$radius_summary <- renderText({
    medians <- result_cats() |>
      group_by(country) |>
      summarize(radius = median(roam_radius_m)) |>
      arrange(desc(radius))
    paste0("Half of these cats stay within ", round(median(result_cats()$roam_radius_m)), " m of home 95% of the time. ",
           "By country, the median radius runs from ", round(last(medians$radius)), " m in ", with_the(last(medians$country)),
           " to ", round(first(medians$radius)), " m in ", with_the(first(medians$country)), ".")
  })

  hourly_data <- reactive({
    hourly_activity |>
      filter(country %in% result_countries())
  })

  output$hourly_plot <- renderPlotly({
    hourly_plot <- hourly_data() |>
      ggplot(aes(x = solar_hour, y = pct_away_from_home, color = country, group = country,
                 text = paste0(country, "<br>", solar_hour, ":00<br>", pct_away_from_home, "% away from home"))) +
      geom_line(linewidth = 0.8) +
      geom_point(size = 1.2) +
      facet_wrap(~country, ncol = 2) +
      scale_color_manual(values = country_colors) +
      scale_x_continuous(breaks = seq(0, 18, 6), labels = paste0(seq(0, 18, 6), ":00")) +
      labs(x = "Sun-based hour of day", y = "% of GPS points away from home") +
      plot_theme +
      theme(legend.position = "none")
    finish_plot(hourly_plot)
  })

  output$hourly_summary <- renderText({
    pooled <- hourly_data() |>
      group_by(solar_hour) |>
      summarize(pct_away = weighted.mean(pct_away_from_home, n_points))
    peak <- slice_max(pooled, pct_away, n = 1, with_ties = FALSE)
    low <- slice_min(pooled, pct_away, n = 1, with_ties = FALSE)
    country_peaks <- hourly_data() |>
      group_by(country) |>
      slice_max(pct_away_from_home, n = 1, with_ties = FALSE)
    paste0("Across the selected countries, cats are most likely to be away from home around ", peak$solar_hour,
           ":00 (", round(peak$pct_away, 1), "% of points) and least likely around ", low$solar_hour, ":00 (",
           round(low$pct_away, 1), "%). Each country has its own peak: ",
           paste0(country_peaks$country, " at ", country_peaks$solar_hour, ":00", collapse = ", "), ".")
  })

  output$hourly_guess <- renderUI({
    low_hour <- hourly_data() |>
      group_by(solar_hour) |>
      summarize(pct_away = weighted.mean(pct_away_from_home, n_points)) |>
      slice_min(pct_away, n = 1, with_ties = FALSE)
    if (between(low_hour$solar_hour, 6, 10)) {
      p(class = "guess", "Just a guess: the morning dip might be breakfast time.")
    }
  })

  output$setting_plot <- renderPlotly({
    setting_plot <- result_cats() |>
      mutate(setting = factor(setting, levels = settings)) |>
      ggplot(aes(x = setting, y = roam_radius_m)) +
      geom_boxplot(outlier.shape = NA, fill = "#cce3fd", color = "#1b64be", width = 0.5) +
      geom_jitter(aes(text = paste0(label, ", ", neighborhood, "<br>roams within ", round(roam_radius_m), " m")),
                  width = 0.15, height = 0, size = 1.2, alpha = 0.35, color = "#1b64be") +
      scale_y_log10(labels = label_comma()) +
      labs(x = NULL, y = "Roaming radius (m, log scale)") +
      plot_theme
    finish_plot(setting_plot)
  })

  output$setting_summary <- renderText({
    by_setting <- result_cats() |>
      mutate(setting = factor(setting, levels = settings)) |>
      group_by(setting) |>
      summarize(n = n(), radius = median(roam_radius_m), prey = median(prey_per_month, na.rm = TRUE))
    paste0(paste0(by_setting$setting, " cats (", by_setting$n, ") have a median roaming radius of ",
                  round(by_setting$radius), " m and bring home a median of ", by_setting$prey, " prey per month",
                  collapse = "; "), ".")
  })

  green_data <- reactive({
    green_summary |>
      filter(country %in% result_countries()) |>
      group_by(green_band) |>
      summarize(avg_prey_per_month = weighted.mean(avg_prey_per_month, n_prey, na.rm = TRUE),
                pct_hunters = weighted.mean(pct_hunters, n_cats, na.rm = TRUE),
                n_cats = sum(n_cats)) |>
      mutate(green_band = factor(green_band, levels = c("Under 25%", "25 to 50%", "50 to 75%", "75% or more")))
  })

  output$green_plot <- renderPlotly({
    green_plot <- green_data() |>
      ggplot(aes(x = green_band, y = avg_prey_per_month,
                 text = paste0(green_band, " green land<br>", round(avg_prey_per_month, 1), " prey per month on average<br>",
                               n_cats, " cats"))) +
      geom_col(width = 0.6, fill = "#00b894") +
      labs(x = "Share of green land within 500 m of home", y = "Average prey per month") +
      plot_theme
    finish_plot(green_plot)
  })

  output$green_summary <- renderText({
    green <- green_data()
    least <- slice_min(green, green_band, n = 1)
    most <- slice_max(green, green_band, n = 1)
    paste0("Cats with ", str_to_lower(least$green_band), " green land around home bring back an average of ",
           round(least$avg_prey_per_month, 1), " prey per month (", least$n_cats, " cats), compared with ",
           round(most$avg_prey_per_month, 1), " for cats with ", most$green_band, " green land (", most$n_cats, " cats).")
  })

  indoor_data <- reactive({
    result_cats() |>
      filter(!is.na(hrs_indoors), !is.na(hunts)) |>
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
    finish_plot(indoor_plot)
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
    weather_activity |>
      filter(country %in% result_countries(), input$light == "All" | light == input$light) |>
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
    finish_plot(weather_plot)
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
