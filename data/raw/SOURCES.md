# Raw data sources

Downloaded 2026-12-12 from the Movebank Data Repository (Max Planck Institute of Animal Behavior).
All four datasets are licensed **CC0 1.0 Universal** (public domain). Do not edit these files; all cleaning happens in code.

| Folder | Files | Size | Dataset DOI |
|---|---|---|---|
| `uk/` | `pet-cats-uk.csv`, `pet-cats-uk-reference.csv`, `README.txt` | 2.5 MB | [10.5441/001/1.pf315732](https://doi.org/10.5441/001/1.pf315732) |
| `us/` | `pet-cats-us.csv`, `pet-cats-us-reference.csv`, `README.txt` | 97 MB | [10.5441/001/1.bg0v5531](https://doi.org/10.5441/001/1.bg0v5531) |
| `australia/` | `pet-cats-australia.csv`, `pet-cats-australia-reference.csv`, `README.txt` | 144 MB | [10.5441/001/1.289p5s77](https://doi.org/10.5441/001/1.289p5s77) |
| `new-zealand/` | `pet-cats-new-zealand.csv`, `pet-cats-new-zealand-reference.csv`, `README.txt` | 52 MB | [10.5441/001/1.8q8m8q2f](https://doi.org/10.5441/001/1.8q8m8q2f) |

Files were downloaded through the repository's REST API:
`https://datarepository.movebank.org/server/api/core/bitstreams/<bitstream-uuid>/content`

| File | Bitstream UUID |
|---|---|
| Pet Cats United Kingdom.csv | d9fd0734-901f-4d68-8e05-7f00b6427d5e |
| Pet Cats United Kingdom-reference-data.csv | 09858589-8e88-4472-b9db-a78519ed4e5b |
| Pet Cats United States.csv | 26d47a73-253a-431d-90c3-1ca4aeb28f98 |
| Pet Cats United States-reference-data.csv | 7b4d6d90-5722-4e98-8e24-3fce978f88ee |
| Pet Cats Australia.csv | 7f4eddd5-d98c-4001-8487-ba3020c13c0d |
| Pet Cats Australia-reference-data.csv | a2d483d7-f0df-4a56-a703-857d2b9cf18c |
| Pet Cats New Zealand.csv | c8dd0f37-a3ef-44ff-99a0-9dd3b655961c |
| Pet Cats New Zealand-reference-data.csv | 2b347ffd-bfec-4ee0-8b47-344252f48682 |

## Other sources pulled by `R/01-extract.R`

| Output | Source | License |
|---|---|---|
| `weather/open-meteo-hourly.csv` | Open-Meteo Historical Weather API, one call per cat | CC BY 4.0 |
| `places/nominatim-reverse.csv` | OpenStreetMap Nominatim reverse geocoding at suburb level, one call per cat | ODbL |
| `places/worldcover-500m.csv` | ESA WorldCover 10 m 2021 v200, land cover pixels within 500 m of each home | CC BY 4.0 |

## Citations

Study:
> Kays R, Dunn RR, Parsons AW, Mcdonald B, Perkins T, Powers S, Shell L, McDonald JL, Cole H, Kikillus H, Woods L, Tindle H, Roetman P (2020) The small home ranges and large local ecological impacts of pet cats. *Animal Conservation*. https://doi.org/10.1111/acv.12563

Data packages:
> McDonald JL, Cole H (2020) Data from: The small home ranges and large local ecological impacts of pet cats [United Kingdom]. Movebank Data Repository. https://doi.org/10.5441/001/1.pf315732

> Kays R, Dunn RR, Parsons AW, Mcdonald B, Perkins T, Powers S, Shell L (2020) Data from: The small home ranges and large local ecological impacts of pet cats [United States]. Movebank Data Repository. https://doi.org/10.5441/001/1.bg0v5531

> Roetman P, Tindle H (2020) Data from: The small home ranges and large local ecological impacts of pet cats [Australia]. Movebank Data Repository. https://doi.org/10.5441/001/1.289p5s77

> Kikillus H, Woods L (2019) Data from: The small home ranges and large local ecological impacts of pet cats [New Zealand]. Movebank Data Repository. https://doi.org/10.5441/001/1.8q8m8q2f

Other data:
> Zippenfenig P (2023) Open-Meteo.com Weather API. https://open-meteo.com

> OpenStreetMap contributors. Nominatim. Open Database License. https://www.openstreetmap.org/copyright

> Zanaga D, et al. (2022) ESA WorldCover 10 m 2021 v200. https://doi.org/10.5281/zenodo.7254221

## Quirks found on first inspection

- Column names use hyphens (`location-lat`, `individual-local-identifier`). They need backticks in R and SQL, or renaming.
- Most GPS rows are flagged as outliers by the researchers. Keep only `visible == TRUE`. That leaves about 193,000 of 2.14 million rows.
- Survey answers are packed into text fields:
  - `animal-comments` holds hunting answers, e.g. `Hunt: Yes; prey_p_month: 12.5`.
  - `manipulation-comments` holds lifestyle answers, e.g. `hrs_indoors: 12.5; n_cats: 2; Food: ...`.
  - Both need string parsing.
- `animal-life-stage` is text like `"11 years"`. It has to be parsed into a number.
- The US file also contains cats from Denmark (2) and Newfoundland, Canada (1).
- The New Zealand file contains one cat in Cornwall, UK (`CornwallLola`).
- Some `deploy-on-date` and `deploy-off-date` values are blank.
