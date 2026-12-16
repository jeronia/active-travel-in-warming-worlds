# Active Travel in Warming Worlds

R code for the analysis in:

> [Authors] ([Year]). [Article title]. *[Journal]*. [DOI]

The study examines how thermal stress, measured with the Universal Thermal Climate Index (UTCI), relates to daily active travel (walking and cycling) in the Munich region during June to August of 2022 and 2023. It uses Bayesian mediation and moderated mediation models on a person-day panel.

## Data availability

The mobility and survey data are **not included** in this repository. They are confidential and protected by data protection agreements. [State whether and how researchers can request access.]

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
| `purpose_next_stay` | Purpose of the following stay |
| `total_time_walking`, `total_time_bike` | Time walking and cycling [units] |
| `total_distance_walking`, `total_distance_bike` | Distance walking and cycling [units] |

### Survey (`mobility_survey.dta`), one row or more per participant

`motiontagid` (matches `user_id`), `gender`, `age`, `hh_income_fourlevel_w1`, `hh_income_fourlevel_w5`.

### Environmental data (public)

| Source | Use | Version |
|---|---|---|
| [Copernicus Climate Data Store](https://cds.climate.copernicus.eu/), ERA5-derived UTCI | Thermal exposure | [dataset version, download date] |
| Copernicus Sentinel-2, bands B04 and B08 | NDVI | [scene IDs, acquisition dates] |
| OpenStreetMap, © OpenStreetMap contributors (ODbL) | Water bodies | [download date] |

## Main methodological choices

- **Trips:** 2 to 120 minutes; airplane and boat trips excluded.
- **Participants:** at least 30 days with recorded trips and at least 3 heat days (UTCI of 32 °C or more) within their observation window.
- **Thermal categories:** no stress, moderate heat stress (from 26 °C) and strong heat stress (from 32 °C, including higher categories).
- **Active modes:** walking, bicycle, e-bike and bike sharing.
- **Green exposure:** NDVI within a 20 m route buffer [state the threshold and definition of `prop_green_05`].
- **Blue exposure:** proportion of route length within 20 m of water.
- **Cool-hour adaptation:** share of a day's trips starting before 10:00 or from 18:00, centred on each participant's mean.
- **Moderators:** gender, age group and household income.
- **Estimation:** `brms` with `cmdstanr`, 4 chains of 2,000 iterations (1,000 warm-up) [state priors and seed].

## Requirements

R [version] and CmdStan [version], with these packages:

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

Code released under the [licence name] licence (see `LICENSE`).

Contact: [name, affiliation, email]
