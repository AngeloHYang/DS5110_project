library(readr)
library(dplyr)
library(sf)
library(ggspatial)
library(prettymapr)
MBTA_STOPS <- read_csv( 
  "C:/Users/Tayln/Downloads/MBTA_Systemwide_GTFS_Map_WFL1_-1626807091921385667.csv")


MBTA_NOGLX <- MBTA_STOPS |>
  filter(!stop_name %in% c(
    "Lechmere", "Union Square", "East Somerville", "Gilman Square", "Magoun Square", "Ball Square", "Medford/Tufts"))

# 1. Turn the data frame into points
MBTA_pts <- MBTA_NOGLX |>
  filter(!is.na(stop_lat), !is.na(stop_lon)) |>
  st_as_sf(coords = c("stop_lon", "stop_lat"), crs = 4326)

# 2. Project to meters (Massachusetts Mainland State Plane)
MBTA_pts <- st_transform(MBTA_pts, 26986)

# 3. Buffer each stop by 800 m (about 0.5 mile)
catchments <- st_buffer(MBTA_pts, dist = 800)

# 4. Optional: merge overlapping buffers into one combined area
catchment_union <- st_union(catchments)

ggplot() +
  annotation_map_tile(type = "osm", zoom = 12) +
  geom_sf(data = catchments, fill = "steelblue", alpha = 0.25, color = NA) +
  geom_sf(data = MBTA_pts, size = 0.5)
