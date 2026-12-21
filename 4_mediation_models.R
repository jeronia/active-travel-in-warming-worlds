# ============================================================
# Active Travel in Warming Worlds
# Bayesian mediation models
#
# Outcomes:
# - Model 1: Mediation model for AT frequency
# - Model 2: Mediation model for AT duration
# - Model 3: Mediation model for AT frequency with moderators
# - Model 4: Mediation model for AT duration with moderators
# - 1-Sd Counterfactual analysis
# ============================================================

library(dplyr)
library(brms)
library(cmdstanr)
library(marginaleffects)

# ------------------------------------------------------------------
# Load and prepare panel
# ------------------------------------------------------------------

dat <- readRDS("person_day_panel.rds") %>%
  mutate(
    
    utci_cat = cut(
      max_utci_daily,
      breaks = c(-Inf, 9, 26, 32, 38, 46, Inf),
      labels = c(
        "Cold",
        "No_Stress",
        "Moderate_Heat",
        "Strong_Heat",
        "Very_Strong_Heat",
        "Extreme_Heat"
      )
    ),
    
    heat = factor(
      case_when(
        utci_cat == "No_Stress" ~ "No_Stress",
        utci_cat == "Moderate_Heat" ~ "Moderate_Heat",
        TRUE ~ "Strong_Heat"
      ),
      levels = c(
        "No_Stress",
        "Moderate_Heat",
        "Strong_Heat"
      )
    ),
    
    y_active = n_trips_active,
    y_active_time = log1p(active_time * 60),
    
    worked_or_studied = factor(
      worked_or_studied,
      levels = c(FALSE, TRUE),
      labels = c("NoWorkStudy", "WorkStudy")
    ),
    
    age_group = relevel(
      factor(age_group),
      ref = "30-44"
    ),
    
    income_group = relevel(
      factor(income_group),
      ref = "2500-3999"
    ),
    
    M_green = coalesce(active_green, 0),
    M_blue = coalesce(active_blue, 0),
    
    M_car = n_car_trips,
    M_transit = n_pt_trips,
    
    M_avg_distance =
      active_distance /
      pmax(n_trips_active, 1)
  ) %>%
  group_by(user_id) %>%
  mutate(
    M_cool_hour_dev =
      cool_hour_share -
      mean(cool_hour_share, na.rm = TRUE)
  ) %>%
  ungroup() %>%
  mutate(
    M_green_z = scale(M_green)[,1],
    M_blue_z = scale(M_blue)[,1],
    M_distance_log_z =
      scale(log1p(M_avg_distance))[,1]
  )

# ------------------------------------------------------------------
# Common mediation components
# ------------------------------------------------------------------

bf_green <- bf(
  M_green_z ~ heat + worked_or_studied +
    (1 | user_id)
)

bf_blue <- bf(
  M_blue_z ~ heat + worked_or_studied +
    (1 | user_id)
)

bf_time <- bf(
  M_cool_hour_dev ~
    heat * worked_or_studied +
    (1 | user_id)
)

bf_car <- bf(
  M_car ~ heat + worked_or_studied +
    (1 | user_id),
  family = negbinomial()
)

bf_pt <- bf(
  M_transit ~ heat + worked_or_studied +
    (1 | user_id),
  family = negbinomial()
)

bf_distance <- bf(
  M_distance_log_z ~
    heat + worked_or_studied +
    (1 | user_id)
)

# ------------------------------------------------------------------
# Model 1: Daily active travel frequency
# ------------------------------------------------------------------
set.seed(1234)

model_frequency <- brm(
  bf_green +
    bf_blue +
    bf_time +
    bf_car +
    bf_pt +
    bf_distance +
    bf(
      y_active ~
        heat * worked_or_studied +
        M_green_z +
        M_blue_z +
        M_cool_hour_dev +
        M_car +
        M_transit +
        M_distance_log_z +
        (1 | user_id),
      family = negbinomial()
    ) +
    set_rescor(FALSE),
  data = dat,
  chains = 4,
  cores = 4,
  iter = 2000,
  warmup = 1000,
  backend = "cmdstanr"
)

saveRDS(
  model_frequency,
  "model1.rds"
)

# ------------------------------------------------------------------
# Model 2: Daily active travel duration
# ------------------------------------------------------------------

model_duration <- brm(
  bf_green +
    bf_blue +
    bf_time +
    bf_car +
    bf_pt +
    bf(
      y_active_time ~
        heat * worked_or_studied +
        M_green_z +
        M_blue_z +
        M_cool_hour_dev +
        M_car +
        M_transit +
        (1 | user_id),
      family = gaussian()
    ) +
    set_rescor(FALSE),
  data = dat,
  chains = 4,
  cores = 4,
  iter = 2000,
  warmup = 1000,
  backend = "cmdstanr"
)

saveRDS(
  model_duration,
  "model2.rds"
)

# ------------------------------------------------------------------
# Moderated mediation components
# ------------------------------------------------------------------

moderators <-
  "heat * gender +
   heat * age_group +
   heat * income_group"

# ------------------------------------------------------------------
# Model 3: Moderated daily active travel frequency
# ------------------------------------------------------------------

model_frequency_moderated <- brm(
  
  bf(M_green_z ~
       heat * gender +
       heat * age_group +
       heat * income_group +
       worked_or_studied +
       (1 | user_id)) +
    
    bf(M_blue_z ~
         heat * gender +
         heat * age_group +
         heat * income_group +
         worked_or_studied +
         (1 | user_id)) +
    
    bf(M_cool_hour_dev ~
         heat * worked_or_studied +
         heat * gender +
         heat * age_group +
         heat * income_group +
         (1 | user_id)) +
    
    bf(M_car ~
         heat * gender +
         heat * age_group +
         heat * income_group +
         worked_or_studied +
         (1 | user_id),
       family = negbinomial()) +
    
    bf(M_transit ~
         heat * gender +
         heat * age_group +
         heat * income_group +
         worked_or_studied +
         (1 | user_id),
       family = negbinomial()) +
    
    bf(M_distance_log_z ~
         heat * gender +
         heat * age_group +
         heat * income_group +
         worked_or_studied +
         (1 | user_id)) +
    
    bf(
      y_active ~
        heat * worked_or_studied +
        heat * gender +
        heat * age_group +
        heat * income_group +
        M_green_z +
        M_blue_z +
        M_cool_hour_dev +
        M_car +
        M_transit +
        M_distance_log_z +
        (1 | user_id),
      family = negbinomial()
    ) +
    
    set_rescor(FALSE),
  
  data = dat,
  chains = 4,
  cores = 4,
  iter = 2000,
  warmup = 1000,
  backend = "cmdstanr"
)

saveRDS(
  model_frequency_moderated,
  "model3.rds"
)

# ------------------------------------------------------------------
# Model 4: Moderated daily active travel duration
# ------------------------------------------------------------------

model_duration_moderated <- update(
  model_frequency_moderated,
  formula. =
    bf(
      y_active_time ~
        heat * worked_or_studied +
        heat * gender +
        heat * age_group +
        heat * income_group +
        M_green_z +
        M_blue_z +
        M_cool_hour_dev +
        M_car +
        M_transit +
        (1 | user_id),
      family = gaussian()
    ),
  newdata = dat,
  recompile = FALSE
)

saveRDS(
  model_duration_moderated,
  "model4.rds"
)

# ------------------------------------------------------------------
# Calculate marginal effects
# ------------------------------------------------------------------

make_pred <- function(model, resp, time = FALSE){
  
  age <- avg_predictions(model, by = c("age_group","heat"), resp = resp) %>%
    transmute(
      moderator = "Age",
      category = factor(age_group,
                        levels = c("18-29","30-44","45-59","60-74")),
      heat, estimate, conf.low, conf.high
    )
  
  gender <- avg_predictions(model, by = c("gender","heat"), resp = resp) %>%
    transmute(
      moderator = "Gender",
      category = recode(as.character(gender),
                        "man" = "Man",
                        "woman" = "Woman",
                        "male" = "Man",
                        "female" = "Woman"),
      heat, estimate, conf.low, conf.high
    )
  
  income <- avg_predictions(model, by = c("income_group","heat"), resp = resp) %>%
    transmute(
      moderator = "Income",
      category = factor(income_group,
                        levels = c("<1500","1500-2499",
                                   "2500-3999","4000+")),
      heat, estimate, conf.low, conf.high
    )
  
  out <- bind_rows(age, gender, income) %>%
    filter(heat %in% c("No_Stress","Moderate_Heat","Strong_Heat")) %>%
    mutate(
      moderator = factor(moderator,
                         levels = c("Age","Gender","Income")),
      heat = factor(
        heat,
        levels = c("No_Stress","Moderate_Heat","Strong_Heat"),
        labels = c("No stress",
                   "Moderate heat stress",
                   "Strong heat stress")
      )
    )
  
  if(time){
    out <- out %>%
      mutate(
        estimate  = exp(estimate) - 1,
        conf.low  = exp(conf.low) - 1,
        conf.high = exp(conf.high) - 1
      )
  }
  
  out
}

pred_freq <- make_pred(
  model_frequency_moderated,
  resp = "yactive"
)

saveRDS(
  pred_freq,
  "pred_freq.rds"
)

pred_time <- make_pred(
  model_duration_moderated,
  resp = "yactivetime",
  time = TRUE
)

saveRDS(
  pred_time,
  "pred_time.rds"
)

# ------------------------------------------------------------------
# 1-Sd Counterfactual analysis
# ------------------------------------------------------------------

cool_sd <- sd(dat$M_cool_hour_dev, na.rm = TRUE)
car_sd  <- sd(dat$M_car, na.rm = TRUE)
pt_sd   <- sd(dat$M_transit, na.rm = TRUE)


cf_strong <- dat %>%
  filter(heat == "Strong_Heat")

counterfactual_sd <- function(
    model,
    response,
    mediator,
    shift,
    label,
    backtransform = FALSE,
    ndraws = 500
){
  
  cf_alt <- cf_strong
  
  cf_alt[[mediator]] <-
    cf_alt[[mediator]] + shift
  
  pred_base <- posterior_epred(
    model,
    newdata = cf_strong,
    resp = response,
    ndraws = ndraws
  )
  
  pred_cf <- posterior_epred(
    model,
    newdata = cf_alt,
    resp = response,
    ndraws = ndraws
  )
  
  if(backtransform){
    
    pred_base <- exp(pred_base) - 1
    pred_cf   <- exp(pred_cf) - 1
    
  }
  
  effect <-
    rowMeans(pred_cf) -
    rowMeans(pred_base)
  
  tibble(
    Mediator = label,
    SD_shift = shift,
    Estimate = mean(effect),
    Low = quantile(effect, .025),
    High = quantile(effect, .975)
  )
}

frequency_results_sd <- bind_rows(
  
  counterfactual_sd(
    model = model_frequency,
    response = "yactive",
    mediator = "M_green_z",
    shift = 1,
    label = "Green exposure"
  ),
  
  counterfactual_sd(
    model = model_frequency,
    response = "yactive",
    mediator = "M_blue_z",
    shift = 1,
    label = "Blue exposure"
  ),
  
  counterfactual_sd(
    model = model_frequency,
    response = "yactive",
    mediator = "M_cool_hour_dev",
    shift = cool_sd,
    label = "Cool-hour adaptation"
  ),
  
  counterfactual_sd(
    model = model_frequency,
    response = "yactive",
    mediator = "M_car",
    shift = car_sd,
    label = "Car trips"
  ),
  
  counterfactual_sd(
    model = model_frequency,
    response = "yactive",
    mediator = "M_transit",
    shift = pt_sd,
    label = "Transit trips"
  ),
  
  counterfactual_sd(
    model = model_frequency,
    response = "yactive",
    mediator = "M_distance_log_z",
    shift = 1,
    label = "Travel distance"
  )
  
)

saveRDS(
  frequency_results_sd,
  "frequency_results_sd.rds"
)

duration_results_sd <- bind_rows(
  
  counterfactual_sd(
    model = model_duration,
    response = "yactivetime",
    mediator = "M_green_z",
    shift = 1,
    label = "Green exposure",
    backtransform = TRUE
  ),
  
  counterfactual_sd(
    model = model_duration,
    response = "yactivetime",
    mediator = "M_blue_z",
    shift = 1,
    label = "Blue exposure",
    backtransform = TRUE
  ),
  
  counterfactual_sd(
    model = model_duration,
    response = "yactivetime",
    mediator = "M_cool_hour_dev",
    shift = cool_sd,
    label = "Cool-hour adaptation",
    backtransform = TRUE
  ),
  
  counterfactual_sd(
    model = model_duration,
    response = "yactivetime",
    mediator = "M_car",
    shift = car_sd,
    label = "Car trips",
    backtransform = TRUE
  ),
  
  counterfactual_sd(
    model = model_duration,
    response = "yactivetime",
    mediator = "M_transit",
    shift = pt_sd,
    label = "Transit trips",
    backtransform = TRUE
  )
  
)

saveRDS(
  duration_results_sd,
  "duration_results_sd.rds"
)
