library(tidyverse)
library(arrow)
source("model_code/ensemble_utils.R")

#brier, log loss and accuracy of the ensemble by split
ens <- load_wp_ensemble()
df <- read_parquet("datasets/clean_pbp.parquet")
df$wp <- predict_wp(ens, df)

df |>
  left_join(read_parquet("models/split_games.parquet"), by = "game_id") |>
  filter(!is.na(wp)) |>
  mutate(wp_c = pmin(pmax(wp, 1e-7), 1 - 1e-7)) |>
  group_by(split) |>
  summarise(
    n_games = n_distinct(game_id),
    brier = mean((wp - home_win)^2),
    log_loss = -mean(home_win * log(wp_c) + (1 - home_win) * log(1 - wp_c)),
    accuracy = mean(as.integer(wp > 0.5) == home_win)
  ) |>
  print()
