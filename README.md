# MBTA Station Catchments: Development, Population and Ridership

**DS5110 Final Project (Northeastern University)**
Authors: Hanpeng Yang, Alex Ren, Tayln Novotney, Alex Ponteri, Akash Jangra

## Overview

This project asks how MBTA rapid-transit ridership changed from before COVID-19 to after it, and whether stations with more new development nearby recovered more riders.

Each station gets a **0.5-mile catchment** (a buffer around the station). We then combine three data sources inside those catchments:

1. **Development:** completed building projects from MassBuilds (2010–2024): project counts, housing units and commercial square footage.
2. **Population:** American Community Survey (ACS) 5-year estimates for 2015–2019 and 2020–2024: total population, workers and transit commuters, interpolated by area from census block groups.
3. **Ridership:** MBTA gated station entries (GSE), summed into annual totals per station. The main measure is the **recovery ratio**: 2024 ridership divided by 2019 ridership.

The final analysis builds a station × year panel and a one-row-per-station summary. It then maps the catchments, plots trends over time and compares development with ridership recovery (scatter plots and Spearman correlations).

Green Line Extension (GLX) stations are left out because they did not exist in 2019, so there is no "before" to compare against.

All analysis is written in **R** (tidyverse, sf, tidycensus, ggplot2).

## File descriptions

### Analysis code

| File                                            | What it does                                                                                                                                                                                                                                                                                                                                                                                                                   |
| ----------------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ |
| `Data Science Final Project.Rmd`                | **The main analysis.** It loads all inputs, cleans the MassBuilds data down to completed projects from 2010–2024, and draws the 0.5-mile catchments. It counts development per catchment, adjusting for overlapping catchments, and joins on population and ridership. It writes `station_summary.csv` and `station_year_panel.csv`, then makes the maps, trend charts and development-vs-ridership comparisons. Knits to PDF. |
| `population_change.R`                           | Pulls ACS block-group data with `tidycensus` for Suffolk, Middlesex, Norfolk and Essex counties (2019 and 2024). It splits each block group across station catchments by area and writes `station_population_change.csv`. **Needs a Census API key** (see line 6).                                                                                                                                                             |
| `mbta stops.R`                                  | Removes the seven GLX stations from the full station list and maps the 800 m catchments on an OpenStreetMap basemap.                                                                                                                                                                                                                                                                                                           |
| `permit_merge_mbta_map.Rmd`                     | Early working draft of the permit-to-station join (nearest station, distance, counts per buffer, system trend). The main Rmd replaces it.                                                                                                                                                                                                                                                                                      |
| `extra_ridership_data/Ridershipdat.R`           | Stacks the yearly 2019–2024 GSE CSVs, standardizes dates, and saves `gse_2019_2024.rds`.                                                                                                                                                                                                                                                                                                                                       |
| `extra_ridership_data/Ridershipcleanup.R`       | Removes bad and duplicate rows and totals entries per station per day. It keeps normal weekdays only (no weekends, holidays or disruption days) and keeps stations with enough data in both 2019 and 2024. It then computes median weekday ridership by month and year, plus each station's 2024/2019 recovery ratio, and saves several `.rds` files. Boston stations are kept for the final table.                            |
| `extra_ridership_data/visualizationridership.R` | Reads the cleaned `.rds` files and saves the yearly, quarterly and monthly charts and heatmaps, plus one chart per station, to `plots/`.                                                                                                                                                                                                                                                                                       |
| `misc/Hanpeng_s Notes.rmd`                      | Exploratory notebook looking at gated entries at daily, monthly, quarterly and yearly levels. The `.html` file is its rendered output.                                                                                                                                                                                                                                                                                         |

### Data

| File                                                     | Description                                                                                                                                                                                            |
| -------------------------------------------------------- | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------ |
| `massbuilds.csv`                                         | Export from the MassBuilds development database (~6,800 projects): status, completion year, location, housing units, commercial square footage and more.                                               |
| `MBTA_Systemwide_GTFS_Map_WFL1_-1626807091921385667.csv` | MBTA rapid-transit station list from GTFS (125 stations): stop ID, name, latitude/longitude, municipality.                                                                                             |
| `MBTA_NOGLX.csv`                                         | The station list above without the GLX stations (118 stations). Used by the main analysis.                                                                                                             |
| `station_population_change.csv`                          | Output of `population_change.R`: estimated population, workers and transit commuters (with margins of error) within each catchment for 2019 and 2024, plus the change.                                 |
| `ridership_station_year.csv`                             | Annual gated entries per station, 2014–2026, with a `months_covered` column so partial years can be dropped. The main Rmd rebuilds this from `GSE_by_year/` if it is missing.                          |
| `GSE_YYYY.csv`                                           | Raw MBTA gated-station-entry data: entries per station, line and 30-minute period. Source: [MBTA Open Data](https://mbta-massdot.opendata.arcgis.com/datasets/7859894afb5641ce91a2bb03599fdf5b/about). |

## Setup and dependencies

This project uses R 4.x and RStudio or Positron. From an R console, install the required R packages with:

```r
install.packages(c(
  "tidyverse", "sf", "ggspatial", "prettymapr", "rosm",
  "patchwork", "janitor", "lubridate", "tidycensus", "tinytex"
))
```
