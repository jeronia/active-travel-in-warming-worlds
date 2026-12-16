# ============================================================
# Active Travel in Warming Worlds
# Person-day panel construction
#
# Inputs:
# - analysis_dataset_green_blue.csv
# - mobility_survey.dta
#
# Output:
# - person_day_panel.rds
# ============================================================

library(dplyr)
library(lubridate)
library(readr)
library(haven)

# ------------------------------------------------------------------
# Load data
# ------------------------------------------------------------------

trips <- read_csv("analysis_dataset_green_blue.csv")

survey <- read_dta("mobility_survey.dta")

# ------------------------------------------------------------------
# Prepare participant characteristics
# ------------------------------------------------------------------

survey <- survey %>%
  rename(
    user_id = motiontagid
  ) %>%
  mutate(
    
    gender = case_when(
      gender == 1 ~ "man",
      gender == 2 ~ "woman",
      TRUE ~ NA_character_
    ),
    
    age_group = case_when(
      age < 30 ~ "18-29",
      age < 45 ~ "30-44",
      age < 60 ~ "45-59",
      age >= 60 ~ "60-74",
      TRUE ~ NA_character_
    ),
    
    household_income = coalesce(
      hh_income_fourlevel_w5,
      hh_income_fourlevel_w1
    ),
    
    income_group = case_when(
      household_income == 1 ~ "<1500",
      household_income == 2 ~ "1500-2499",
      household_income == 3 ~ "2500-3999",
      household_income == 4 ~ "4000+",
      TRUE ~ NA_character_
    )
  ) %>%
  select(
    user_id,
    gender,
    age_group,
    income_group
  ) %>%
  distinct(
    user_id,
    .keep_all = TRUE
  )

# ------------------------------------------------------------------
# Trip-level variables
# ------------------------------------------------------------------

trips <- trips %>%
  mutate(
    
    started_at = ymd_hms(started_at),
    
    departure_hour =
      hour(started_at) +
      minute(started_at) / 60 +
      second(started_at) / 3600,
    
    mode_group = case_when(
      
      main_mode == "Walk" ~ "Walk",
      
      main_mode %in%
        c(
          "Bicycle",
          "Ebicycle",
          "Bikesharing"
        ) ~ "Bike",
      
      main_mode %in%
        c(
          "Bus",
          "Tram",
          "Subway",
          "LightRail",
          "RegionalTrain",
          "Train"
        ) ~ "Public transport",
      
      main_mode %in%
        c(
          "Car",
          "Ecar",
          "Carsharing",
          "Motorbike",
          "TaxiUber"
        ) ~ "Motorised transport",
      
      TRUE ~ "Other"
    )
  )

# ------------------------------------------------------------------
# Aggregate to person-day level
# ------------------------------------------------------------------

person_day <- trips %>%
  group_by(
    user_id,
    date
  ) %>%
  summarise(
    
    n_trips = n(),
    
    n_trips_active =
      sum(
        mode_group %in%
          c("Walk", "Bike")
      ),
    
    n_car_trips =
      sum(
        mode_group ==
          "Motorised transport"
      ),
    
    n_pt_trips =
      sum(
        mode_group ==
          "Public transport"
      ),
    
    worked_or_studied =
      any(
        purpose_next_stay %in%
          c("work", "study")
      ),
    
    cool_hour_share =
      mean(
        departure_hour < 10 |
          departure_hour >= 18
      ),
    
    active_time =
      sum(
        total_time_walking +
          total_time_bike,
        na.rm = TRUE
      ),
    
    active_distance =
      sum(
        total_distance_walking +
          total_distance_bike,
        na.rm = TRUE
      ),
    
    max_utci_daily =
      max(
        utci_daily_max,
        na.rm = TRUE
      ),
    
    active_green =
      weighted.mean(
        ndvi_mean[
          mode_group %in%
            c("Walk", "Bike")
        ],
        length[
          mode_group %in%
            c("Walk", "Bike")
        ],
        na.rm = TRUE
      ),
    
    active_blue =
      weighted.mean(
        prop_water_20m[
          mode_group %in%
            c("Walk", "Bike")
        ],
        length[
          mode_group %in%
            c("Walk", "Bike")
        ],
        na.rm = TRUE
      ),
    
    .groups = "drop"
  )

# ------------------------------------------------------------------
# Merge participant sociodemographic information
# ------------------------------------------------------------------

person_day <- person_day %>%
  left_join(
    survey,
    by = "user_id"
  ) %>%
  filter(
    !is.na(gender),
    !is.na(age_group),
    !is.na(income_group)
  )

# ------------------------------------------------------------------
# Export panel dataset
# ------------------------------------------------------------------

saveRDS(person_day, "person_day_panel.rds")