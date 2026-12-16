# ============================================================
# Active Travel in Warming Worlds
# Model evaluation and comparison
# ============================================================

library(brms)
library(loo)

# ------------------------------------------------------------------
# Load fitted models
# ------------------------------------------------------------------

model_frequency <- readRDS(
  "model1.rds"
)

model_frequency_moderated <- readRDS(
  "model2.rds"
)

model_duration <- readRDS(
  "model3.rds"
)

model_duration_moderated <- readRDS(
  "model4.rds"
)

# ------------------------------------------------------------------
# Leave-one-out cross-validation
# ------------------------------------------------------------------

loo_frequency <- loo_compare(
  loo(model_frequency),
  loo(model_frequency_moderated)
)

loo_duration <- loo_compare(
  loo(model_duration),
  loo(model_duration_moderated)
)

# ------------------------------------------------------------------
# WAIC comparison
# ------------------------------------------------------------------

waic_frequency <- loo_compare(
  waic(model_frequency),
  waic(model_frequency_moderated)
)

waic_duration <- loo_compare(
  waic(model_duration),
  waic(model_duration_moderated)
)

# ------------------------------------------------------------------
# Variance explained (Bayesian R²)
# ------------------------------------------------------------------

r2_frequency <- rbind(
  NoModeration =
    bayes_R2(
      model_frequency,
      resp = "yactive"
    ),
  Moderation =
    bayes_R2(
      model_frequency_moderated,
      resp = "yactive"
    )
)

r2_duration <- rbind(
  NoModeration =
    bayes_R2(
      model_duration,
      resp = "yactivetime"
    ),
  Moderation =
    bayes_R2(
      model_duration_moderated,
      resp = "yactivetime"
    )
)

# ------------------------------------------------------------------
# Pareto-k diagnostics
# ------------------------------------------------------------------

pareto_k_table(
  loo(model_frequency)
)

pareto_k_table(
  loo(model_frequency_moderated)
)

pareto_k_table(
  loo(model_duration)
)

pareto_k_table(
  loo(model_duration_moderated)
)

