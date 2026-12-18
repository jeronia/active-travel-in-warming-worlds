# ============================================================
# Active Travel in Warming Worlds
# Data preparation and participant selection
#
# Input:
# Confidential mobility dataset containing individual trips
# (not publicly available due to data protection agreements).
#
# UTCI data:
# Thermal comfort indices derived from ERA5 reanalysis 
# (Copernicus Climate Data Store: https://cds.climate.copernicus.eu/)
#
# Output: analysis_dataset.csv
# ============================================================

library(dplyr)
library(lubridate)
library(readr)
library(terra)
library(stringr)
library(tidyr)
library(purrr)

# ------------------------------------------------------------------
# Load and clean mobility data
# ------------------------------------------------------------------

trips <- read_csv("trips_raw.csv")

trips <- trips %>%
  filter(
    trip_in_mvv,
    !main_mode %in% c("Airplane", "Boat")
  ) %>%
  mutate(
    started_at = ymd_hms(started_at),
    finished_at = ymd_hms(finished_at),
    duration_min = as.numeric(
      difftime(
        finished_at,
        started_at,
        units = "mins"
      ))
  ) %>%
  filter(
    started_at >= ymd("2022-06-01"),
    started_at < ymd("2023-09-01"),
    month(started_at) %in% 6:8,
    duration_min >= 2,
    duration_min <= 120
  ) %>%
  mutate(
    hour = floor_date(started_at, "hour"),
    date = as.Date(started_at),
    lon = as.numeric(
      str_extract(
        location_start,
        "(?<=\\()[-0-9.]+"
      )
    ),
    lat = as.numeric(
      str_extract(
        location_start,
        "(?<=,\\s)[-0-9.]+")),
    mode_group = case_when(
      main_mode == "Walk" ~ "Walk",
      main_mode %in% c("Bicycle", "Ebicycle", "Bikesharing") ~ "Bike",
      main_mode %in% c("Bus", "Tram", "Subway",
                       "LightRail", "RegionalTrain", "Train") ~ "Public transport",
      main_mode %in% c("Car", "Ecar", "Carsharing", "Motorbike", 'TaxiUber') ~
        "Motorised transport",
      TRUE ~ "Other"))
      
# ------------------------------------------------------------------
# Thermal exposure (UTCI)
# ------------------------------------------------------------------

utci_files <- list.files(
  "UTCI_data",
  pattern = "ECMWF_utci_.*\\.nc$",
  full.names = TRUE
)
stopifnot(length(utci_files) > 0)

# Assign each trip to a UTCI grid cell based on its start location.
# All files are assumed to share the grid of the first one.
trips <- trips %>%
  mutate(
    lon = as.numeric(str_extract(location_start, "(?<=\\()[-0-9.]+")),
    lat = as.numeric(str_extract(location_start, "(?<=,\\s)[-0-9.]+")),
    weather_hour = floor_date(started_at, "hour")
  )

trips$cell_id <- cellFromXY(
  rast(utci_files[1]),
  cbind(trips$lon, trips$lat)
)

cells_needed <- unique(trips$cell_id)

# Hourly UTCI (converted from Kelvin to Celsius) for those cells
utci_hourly <- map_dfr(utci_files, function(file) {
  r <- rast(file)
  
  as.data.frame(r, cells = TRUE) %>%
    filter(cell %in% cells_needed) %>%
    pivot_longer(
      starts_with("utci_"),
      names_to = "layer",
      values_to = "utci"
    ) %>%
    transmute(
      cell,
      datetime = time(r)[as.integer(str_remove(layer, "utci_"))],
      utci_c = utci - 273.15
    )
})

# Daily summaries per grid cell, over all available hours
utci_daily <- utci_hourly %>%
  group_by(cell, date = as.Date(datetime)) %>%
  summarise(
    utci_daily_mean = mean(utci_c, na.rm = TRUE),
    utci_daily_max = max(utci_c, na.rm = TRUE),
    utci_daily_min = min(utci_c, na.rm = TRUE),
    .groups = "drop"
  )

# Attach hourly (utci_c) and daily values to each trip, and
# classify thermal stress at the time of departure
trips <- trips %>%
  left_join(
    utci_hourly,
    by = c("cell_id" = "cell", "weather_hour" = "datetime")
  ) %>%
  left_join(
    utci_daily,
    by = c("cell_id" = "cell", "date")
  ) %>%
  mutate(
    utci_class = cut(
      utci_c,
      breaks = c(-Inf, 9, 26, 32, 38, 46, Inf),
      labels = c(
        "cold_stress",
        "no_thermal_stress",
        "moderate_heat_stress",
        "strong_heat_stress",
        "very_strong_heat_stress",
        "extreme_heat_stress"
      ),
      right = FALSE
    )
  )

# utci_max: highest UTCI on each date,
# across all participants and grid cells
daily_trip_utci <- trips %>%
  filter(!is.na(utci_c)) %>%
  group_by(date) %>%
  summarise(utci_max = max(utci_c), .groups = "drop")

trips <- trips %>%
  left_join(daily_trip_utci, by = "date")

# ------------------------------------------------------------------
# Participant eligibility
# At least 30 days with recorded trips, and at least 3 hot days
# (utci_max >= 32) between the first and last recorded day
# ------------------------------------------------------------------

heat_dates <- daily_trip_utci$date[daily_trip_utci$utci_max >= 32]

eligible_participants <- trips %>%
  group_by(user_id) %>%
  summarise(
    observed_days = n_distinct(date),
    heat_days_in_window = sum(
      heat_dates >= min(date) & heat_dates <= max(date)
    ),
    .groups = "drop"
  ) %>%
  filter(observed_days >= 30, heat_days_in_window >= 3)

trips <- trips %>%
  semi_join(eligible_participants, by = "user_id") %>%
  mutate(
    mode_group = case_when(
      main_mode == "Walk" ~ "Walk",
      main_mode %in% c("Bicycle", "Ebicycle", "Bikesharing") ~ "Bike",
      TRUE ~ "Other"
    )
  )

write_csv(trips, "analysis_dataset.csv")
