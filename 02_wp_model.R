library(arrow)
library(tidyverse)
library(recipes)
library(keras3)

df <- read_parquet("datasets/clean_pbp.parquet") |>
  filter(!is.na(home_team_pos))

#split by game: 70% train, 15% validation (early stopping), 15% test
set.seed(123)
keras3::set_random_seed(123)
games <- sample(unique(df$game_id))
n_train <- floor(0.70 * length(games))
n_valid <- floor(0.15 * length(games))
split_assign <- tibble(
  game_id = games,
  split = rep(c("train", "validation", "test"),
    times = c(n_train, n_valid, length(games) - n_train - n_valid))
)

train <- df |> semi_join(filter(split_assign, split == "train"), by = "game_id")
valid <- df |> semi_join(filter(split_assign, split == "validation"), by = "game_id")
test <- df |> semi_join(filter(split_assign, split == "test"), by = "game_id")

#oversample the last minute 10x in train
train_os <- train |>
  mutate(os_wt = if_else(end_game_seconds_remaining <= 60, 10L, 1L)) |>
  uncount(os_wt)

#scale predictors to 0-1, fit on train
rec_prep <- recipe(
  home_win ~ home_margin + home_team_spread + end_game_seconds_remaining + home_team_pos,
  data = train_os
) |>
  step_range(all_predictors(), min = 0, max = 1) |>
  prep()

to_xy <- function(data) {
  baked <- bake(rec_prep, new_data = data)
  list(x = as.matrix(select(baked, -home_win)), y = as.numeric(baked$home_win))
}
train_xy <- to_xy(train_os)
valid_xy <- to_xy(valid)
test_xy <- to_xy(test)

model <- keras_model_sequential() |>
  layer_dense(units = 16, activation = "relu", input_shape = ncol(train_xy$x)) |>
  layer_dense(units = 8, activation = "relu") |>
  layer_dense(units = 1, activation = "sigmoid")

model |> compile(
  optimizer = optimizer_adam(learning_rate = 0.001),
  loss = "binary_crossentropy"
)

model |> fit(
  x = train_xy$x, y = train_xy$y,
  validation_data = list(valid_xy$x, valid_xy$y),
  epochs = 100,
  batch_size = 1024,
  verbose = 2,
  callbacks = list(callback_early_stopping(
    monitor = "val_loss", mode = "min", patience = 5, restore_best_weights = TRUE
  ))
)

score_split <- function(xy, name) {
  wp <- as.numeric(predict(model, xy$x, batch_size = 32768, verbose = 0))
  wp_c <- pmin(pmax(wp, 1e-7), 1 - 1e-7)
  tibble(
    split = name,
    brier = mean((wp - xy$y)^2),
    log_loss = -mean(xy$y * log(wp_c) + (1 - xy$y) * log(1 - wp_c)),
    accuracy = mean(as.integer(wp >= 0.5) == xy$y)
  )
}
print(bind_rows(score_split(valid_xy, "validation"), score_split(test_xy, "test")))

#the ensemble (neural_net_ensemble.R) reuses the recipe and split
saveRDS(rec_prep, "models/wp_recipe.rds")
write_parquet(split_assign, "models/split_games.parquet")
