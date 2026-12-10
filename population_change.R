library(tidyverse)
library(sf)
library(tidycensus)

# uncomment Line 6 the first time you run this to install my API key, then comment it out again
# census_api_key("bb0535a4400bed47a2edd7205c0f8b9148562cd4", install = TRUE) 

options(tigris_use_cache = TRUE)

radius_m        <- 0.5 * 1609.34 #census data uses meters - conversion factor to half-miles
ma_crs          <- 26986
counties        <- c("Suffolk", "Middlesex", "Norfolk", "Essex")

acs_vars <- c(
  pop     = "B01003_001",   # total population
  workers = "B08301_001",   # workers 16+ (commuters)
  transit = "B08301_010"    # number of transit commuters
)
est_cols <- paste0(names(acs_vars), "E")
moe_cols <- paste0(names(acs_vars), "M")

# generate 0.5mi buffers around stations
stations <- read_csv("MBTA_NOGLX.csv", show_col_types = FALSE) |>
  filter(!is.na(stop_lat), !is.na(stop_lon)) |>
  distinct(stop_id, .keep_all = TRUE) |>
  select(stop_id, stop_name, municipality = municipali, stop_lat, stop_lon) |>
  st_as_sf(coords = c("stop_lon", "stop_lat"), crs = 4326) |>
  st_transform(ma_crs)

buffers <- stations |>
  st_buffer(dist = radius_m) |>
  select(stop_id)

# pull block groups
get_bg <- function(yr) {
  get_acs(
    geography = "block group",
    variables = acs_vars,
    state     = "MA",
    county    = counties,
    year      = yr,
    survey    = "acs5",
    geometry  = TRUE,
    output    = "wide"
  ) |>
    st_transform(ma_crs) |>
    st_make_valid()
}

# two different boundaries are used since 2010/2020 block groups are different
bg_2019 <- get_bg(2019)
bg_2024 <- get_bg(2024)

# find block groups overlapping each station buffer and sum their populations
interp_to_buffers <- function(bg, buffers) {
  bg <- bg |>
    mutate(bg_area = st_area(geometry)) |>
    select(GEOID, all_of(c(est_cols, moe_cols)), bg_area)

  pieces <- st_intersection(buffers, bg) |>
    mutate(share = as.numeric(st_area(geometry) / bg_area)) |>
    st_drop_geometry()

  pieces |>
    group_by(stop_id) |>
    summarise(
      across(all_of(est_cols), ~ sum(.x * share, na.rm = TRUE)),
      across(all_of(moe_cols), ~ sqrt(sum((.x * share)^2, na.rm = TRUE))),
      n_block_groups = n_distinct(GEOID),
      .groups = "drop"
    )
}

pop_2019 <- interp_to_buffers(bg_2019, buffers) |>
  rename_with(~ paste0(.x, "_2019"), -stop_id)

pop_2024 <- interp_to_buffers(bg_2024, buffers) |>
  rename_with(~ paste0(.x, "_2024"), -stop_id)

# 
station_pop <- stations |>
  st_drop_geometry() |>
  left_join(pop_2019, by = "stop_id") |>
  left_join(pop_2024, by = "stop_id") |>
  mutate(
    pop_change      = popE_2024 - popE_2019,
    pop_pct_change  = popE_2024 / popE_2019 - 1,
  ) |>
  arrange(stop_name)

write_csv(station_pop, "station_population_change.csv")

# Map of population change by station
stations |>
  left_join(select(station_pop, stop_id, pop_pct_change), by = "stop_id") |>
  ggplot() +
  geom_sf(data = buffers, fill = NA, colour = "grey80") +
  geom_sf(aes(colour = pop_pct_change), size = 2.5) +
  scale_colour_gradient2(
    labels = scales::label_percent(), midpoint = 0,
    low = "#b2182b", mid = "grey90", high = "#2166ac"
  ) +
  labs(
    title  = "Population change within 0.5 mile of MBTA stations",
    subtitle = "ACS 5-year 2015-2019 vs. 2020-2024",
    colour = "Change"
  ) +
  theme_minimal()

