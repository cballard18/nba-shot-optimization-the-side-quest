library(tidyverse)
library(arrow)
source("model_code/ensemble_utils.R")
source("model_code/ewp_utils.R")

#recommend a shot when its edge is > 1% and at least 90% of the models agree
EWP_THRESHOLD <- 0.01
AGREE_SHARE <- 0.90

ens <- load_wp_ensemble()
rates <- load_shot_rates()

#home team shooting, last 6 minutes, spread of 0
grid <- expand_grid(home_margin = -16:16, end_game_seconds_remaining = 360:0)
owp <- outcome_wp(ens, grid, rates)
edge <- ewp(owp, rates, "3PT") - ewp(owp, rates, "2PT")

grid_results <- grid |>
  mutate(
    ewp3_net = rowMeans(edge),
    ewp3_lo = apply(edge, 1, quantile, probs = 0.05),
    ewp3_hi = apply(edge, 1, quantile, probs = 0.95),
    share_models_3 = rowMeans(edge > 0),
    rec = case_when(
      ewp3_net > EWP_THRESHOLD & share_models_3 >= AGREE_SHARE ~ "3",
      ewp3_net < -EWP_THRESHOLD & share_models_3 <= 1 - AGREE_SHARE ~ "2",
      TRUE ~ "neutral"
    )
  )
print(count(grid_results, rec))

write_parquet(grid_results, "datasets/eWP3_results.parquet")
