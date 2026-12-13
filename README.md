# Where Do Cats Go?

How weather, country, and lifestyle shape where pet cats roam, using GPS tracks of 930 pet cats from six countries.

STAT 440: Statistical Data Management, Fall 2026, University of Illinois Urbana-Champaign.

## Products

| Product | Source | Link |
|---|---|---|
| Interactive Shiny dashboard | `app/app.R` | coming soon |
| Quarto slideshow | `slides/slides.qmd` | coming soon |

## Project structure

```
R/            ETL scripts, run in order: extract, transform, load
app/          Shiny dashboard, with its tables in app/data
slides/       Quarto slideshow, with its tables in slides/data
data/raw/     original downloads (not tracked, see SOURCES.md)
data/clean/   cleaned cat and GPS tables
```

## Data

GPS tracking and owner survey data come from the Movebank Data Repository (CC0). Hourly weather comes from the Open-Meteo Historical Weather API, neighborhoods from OpenStreetMap Nominatim, and land cover from ESA WorldCover 2021. Full citations are in [`data/raw/SOURCES.md`](data/raw/SOURCES.md).

> Kays R, et al. (2020) The small home ranges and large local ecological impacts of pet cats. *Animal Conservation*. https://doi.org/10.1111/acv.12563
