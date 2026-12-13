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
R/          ETL scripts, run in order
app/        Shiny dashboard
slides/     Quarto slideshow
data/raw/   original downloads (not tracked, see SOURCES.md)
data/clean/ cleaned data used by the app and slides
```

## Data

GPS tracking and owner survey data come from the Movebank Data Repository (CC0), and hourly weather comes from the Open-Meteo Historical Weather API. Full citations are in [`data/raw/SOURCES.md`](data/raw/SOURCES.md).

> Kays R, et al. (2020) The small home ranges and large local ecological impacts of pet cats. *Animal Conservation*. https://doi.org/10.1111/acv.12563
