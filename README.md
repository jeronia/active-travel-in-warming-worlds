# Active Travel in Warming Worlds

R code for the analysis in:

> Cubells, J. & Loder, A. (2027). Active Travel in Warming Worlds: Empirical evidence from Munich. 

The study examines how thermal stress, measured with the Universal Thermal Climate Index (UTCI), relates to daily active travel (walking and cycling) in the Munich region during June to August of 2022 and 2023. It uses Bayesian mediation and moderated mediation models on a person-day panel.

## Data availability

The mobility and survey data from the Mobilität.Leben Study are **not included** in this repository. They are confidential and protected by data protection agreements. 

The code can be adapted to similar data with the structure described below.

## Scripts

Run them in this order, from the repository root.

| Script | Purpose | Main inputs | Main outputs |
|---|---|---|---|
| `1_data_cleaning.R` | Cleans trips, assigns UTCI, selects participants | `trips_raw.csv`, `UTCI_data/*.nc` | `analysis_dataset.csv` |
| `2_green_and_blue_exposure.R` | Calculates green and blue space exposure along active trips | `analysis_dataset.csv`, Sentinel-2 bands, OpenStreetMap | `analysis_dataset_green_blue.csv` |
| `3_panel_data.R` | Builds the person-day panel and adds participant characteristics | `analysis_dataset_green_blue.csv`, `mobility_survey.dta` | `person_day_panel.rds` |
| `4_mediation_models.R` | Fits the models, predictions and counterfactuals | `person_day_panel.rds` | Model and result files (`.rds`) |
| `5_model_evaluation.R` | Compares models (LOO, WAIC, Bayesian R², Pareto-k) | Fitted models | Diagnostics |
| `6_tables_figures.R` | Produces tables and figures | Trip data and results | Table 1, figures |

## Input data

### Trips (`trips_raw.csv`), one row per trip

| Variable | Description |
|---|---|
| `user_id`, `trip_id` | Participant and trip identifiers |
| `trip_in_mvv` | Whether the trip is within the MVV (Munich transport network) area |
| `main_mode` | Main transport mode |
| `started_at`, `finished_at` | Trip start and end time [state time zone] |
| `location_start` | Start point, text containing `(longitude, latitude)` |
| `merged_geometry` | Route geometry as hexadecimal WKB, WGS84 |
| `length` | Trip length in metres |
| `total_time_walking`, `total_time_bike` | Time walking and cycling [minutes] |
| `total_distance_walking`, `total_distance_bike` | Distance walking and cycling [meters] |

### Survey (`mobility_survey.dta`), one row or more per participant

`motiontagid` (matches `user_id`), `gender`, `age`, `hh_income_fourlevel_w1`, `hh_income_fourlevel_w5`.

### Environmental data (public)

| Source | Use | Version |
|---|---|---|
| [Copernicus Climate Data Store](https://cds.climate.copernicus.eu/), ERA5-derived UTCI | Thermal exposure | [dataset version, download date] |
| Copernicus Sentinel-2, bands B04 and B08 | NDVI | [S2B_MSIL2A_20220725T101559_N0510_R065_T32UPU_20240714T123150.SAFE, S2B_MSIL2A_20220725T101559_N0510_R065_T32UQU_20240714T123150.SAFE] |
| OpenStreetMap, © OpenStreetMap contributors (ODbL) | Water bodies | October 2026 |

## Requirements

R 4.5.0 and CmdStan 0.9.0.9002, with these packages:

```r
install.packages(c(
  "dplyr", "tidyr", "purrr", "readr", "stringr", "lubridate", "haven",
  "sf", "wkb", "terra", "exactextractr", "osmdata",
  "brms", "loo", "marginaleffects",
  "ggplot2", "ggbeeswarm", "patchwork", "DiagrammeR"
))
install.packages("cmdstanr",
  repos = c("https://stan-dev.r-universe.dev", getOption("repos")))
cmdstanr::install_cmdstan()
```

## Licence and contact

If you use this code or build upon it, please cite our paper: (citation to be added upon publication)

Contact: Jerònia Cubells, Technical University of Munich, jeronia.cubells@tum.de
