# Democracy Around the World App

## About the App

An interactive dashboard for exploring democracy and related indicators from the
[Varieties of Democracy (V-Dem) Project](https://www.v-dem.net/), built with Shiny and
[bslib](https://rstudio.github.io/bslib/).

- **Interactive map:** a choropleth on a fixed 0–1 scale, so colours are comparable across years. Click a country to focus on it.
- **Headline numbers:** value boxes for the current score, the 10-year change, and the global rank or regional leader.
- **Trends:** a country's trajectory against its regional and world averages.
- **Rankings:** countries in a region, or the regional averages. Click a bar to drill in.
- **Democracy and income:** each indicator plotted against GDP per capita (World Bank, PPP).
- **Table and CSV download** for the current view, plus light and dark modes.
- **Indicators:** the five V-Dem high-level democracy indices plus civil liberties, rule of law, clientelism, corruption and women's empowerment, 1990–2025 (V-Dem v16).

## Using the App

1. **Pick a year** with the slider, or press ▶ to animate.
2. **Choose an indicator** and, optionally, **a region**.
3. **Select a country** by clicking the map, a bar or a point, or by searching in the sidebar. Use *Clear country* to go back.

## Project structure

```
app.R                 # data loading, page layout, sidebar, value boxes, shared state
R/                    # sourced automatically by Shiny
  indicators.R        # indicator metadata and formatting helpers
  theme.R             # bslib theme + light/dark chart colour tokens
  mod_map.R           # leaflet map (restyled in place via leafletProxy)
  mod_trend.R         # trend line chart
  mod_ranking.R       # ranking bar chart
  mod_scatter.R       # indicator vs. GDP scatter
  mod_table.R         # data table + CSV download
  ui_about.R          # About page
data/app_data.rds     # built by data-wrangling.qmd
data-wrangling.qmd    # builds the data file
```

## Running the Code

Package versions are pinned with [renv](https://rstudio.github.io/renv/). Run `renv::restore()`, then `shiny::runApp()`.

### Updating the data

V-Dem publishes a new release each March. To refresh:

1. Install the latest `vdemdata` with `pak::pak("vdeminstitute/vdemdata")`, along with `WDI`, `rnaturalearth`, `rnaturalearthdata` and `countrycode`. These are only needed to build the data, so `.renvignore` keeps them out of the app's lockfile and deployment.
2. Run all chunks in `data-wrangling.qmd`. This writes `data/app_data.rds`, which is about 0.4 MB.
3. Restart the app. The year range and data-source notes update automatically.

## Data Sources

- **Democracy indicators:** V-Dem Country-Year dataset v16, via [vdemdata](https://github.com/vdeminstitute/vdemdata).
- **GDP per capita:** World Bank WDI, `NY.GDP.PCAP.PP.KD` (PPP, constant international $), via [WDI](https://vincentarelbundock.github.io/WDI/).
- **Borders:** [Natural Earth](https://www.naturalearthdata.com/) 1:50m, via [rnaturalearth](https://docs.ropensci.org/rnaturalearth/).

## License
This project is licensed under the Creative Commons Attribution-ShareAlike 4.0 International License. See the [LICENSE](LICENSE.md) file for details.

## Acknowledgements

Special thanks to the V-Dem Project for providing the data, and to the World Bank and Natural Earth for GDP and map data.
