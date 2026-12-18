# ============================================================
# Active Travel in Warming Worlds
# Green and blue space exposure 
#
# Input:
# - analysis_dataset.csv
# - Sentinel-2 imagery (Copernicus)
# - OpenStreetMap water bodies
#
# Output: analysis_dataset_green_blue.csv
# ============================================================

library(readr)
library(sf)
library(wkb)
library(dplyr)
library(terra)
library(exactextractr)
library(osmdata)
library(stringr)

# ------------------------------------------------------------------
# Load analytical dataset and retain active travel trips
# ------------------------------------------------------------------

trips <- read_csv("analysis_dataset.csv")

active_trips <- trips %>%
  filter(length >= 100) %>%
  mutate(
    mode_group = case_when(
      main_mode == "Walk" ~ "Walk",
      main_mode %in% c("Bicycle", "Ebicycle", "Bikesharing") ~ "Bike",
      TRUE ~ "Other"
    )
  ) %>%
  filter(mode_group %in% c("Walk", "Bike"))

active_trips <- st_sf(
  active_trips,
  geometry = st_as_sfc(
    lapply(active_trips$merged_geometry, wkb::hex2raw),
    crs = 4326
  )
)

# ------------------------------------------------------------------
# Green-space exposure (NDVI)
# ------------------------------------------------------------------

red <- mosaic(
  rast("sentinel_tile1_B04.jp2"),
  rast("sentinel_tile2_B04.jp2")
)

nir <- mosaic(
  rast("sentinel_tile1_B08.jp2"),
  rast("sentinel_tile2_B08.jp2")
)

ndvi <- (nir - red) / (nir + red)

active_trips <- st_transform(
  active_trips,
  crs(ndvi)
)

trip_buffer <- st_buffer(
  active_trips,
  dist = 20
)

active_trips$ndvi_mean <- exact_extract(
  ndvi,
  trip_buffer,
  "mean"
)

# ------------------------------------------------------------------
# Blue-space exposure
# ------------------------------------------------------------------

bbox <- st_bbox(
  st_transform(
    st_as_sfc(st_bbox(active_trips)),
    4326
  )
)

water_polygons <- opq(bbox = bbox) |>
  add_osm_feature(
    key = "natural",
    value = "water"
  ) |>
  osmdata_sf()

water_lines <- opq(bbox = bbox) |>
  add_osm_feature(
    key = "waterway"
  ) |>
  osmdata_sf()

water_bodies <- rbind(
  water_polygons$osm_multipolygons |>
    select(geometry),
  water_lines$osm_lines |>
    st_buffer(5) |>
    select(geometry)
) |>
  st_transform(st_crs(active_trips)) |>
  st_make_valid()

water_20m <- st_buffer(
  st_union(water_bodies),
  dist = 20
)

active_trips$water_presence_20m <- lengths(
  st_intersects(
    active_trips,
    water_20m
  )
) > 0

intersections <- st_intersection(
  active_trips |> select(trip_id, length),
  water_20m
)

water_length <- intersections |>
  mutate(
    water_length_20m =
      as.numeric(st_length(geometry))
  ) |>
  st_drop_geometry() |>
  group_by(trip_id) |>
  summarise(
    water_length_20m =
      sum(water_length_20m),
    .groups = "drop"
  )

active_trips <- active_trips |>
  left_join(
    water_length,
    by = "trip_id"
  ) |>
  mutate(
    water_length_20m =
      coalesce(water_length_20m, 0),
    prop_water_20m =
      pmin(
        water_length_20m / length,
        1
      )
  )
# ------------------------------------------------------------------
# Merge environmental exposures back to trip dataset
# ------------------------------------------------------------------
active_trips <- active_trips %>%
  st_drop_geometry() %>%
  select(
    trip_id,
    ndvi_mean,
    prop_water_20m
  )

trips <- trips %>%
  left_join(
    active_trips,
    by = "trip_id")

# ------------------------------------------------------------------
# Export trip-level analytical dataset
# ------------------------------------------------------------------

write_csv(trips, "analysis_dataset_green_blue.csv")
