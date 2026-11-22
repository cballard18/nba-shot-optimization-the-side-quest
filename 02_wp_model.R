#win probability model: one net to fix the split and scaling recipe, then a 20-net bootstrap
#ensemble. reads data/clean_pbp.parquet (from 01_data.R), writes models/
library(arrow)
library(tidyverse)
library(recipes)
library(keras3)

df <- read_parquet("data/clean_pbp.parquet") |>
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

#the ensemble below reuses the recipe and split
saveRDS(rec_prep, "models/wp_recipe.rds")
write_parquet(split_assign, "models/split_games.parquet")


#### ensemble ####

#20 copies of the wp net, each trained on a bootstrap resample of training games
#with its own seed. uses the split and recipe saved above
N_MODELS <- 20

dir.create("models/ensemble", showWarnings = FALSE, recursive = TRUE)
invisible(file.remove(list.files("models/ensemble", pattern = "^wp_b\\d+\\.keras$", full.names = TRUE)))

to_x <- function(d) bake(rec_prep, new_data = d) |> select(-home_win) |> as.matrix()
x_train <- to_x(train_os); y_train <- as.numeric(train_os$home_win)
x_valid <- to_x(valid); y_valid <- as.numeric(valid$home_win)
x_test <- to_x(test); y_test <- as.numeric(test$home_win)
train_games <- train_os$game_id
rm(df, train, train_os); invisible(gc())

score <- function(wp, y) {
  wp_c <- pmin(pmax(wp, 1e-7), 1 - 1e-7)
  tibble(
    brier = mean((wp - y)^2),
    log_loss = -mean(y * log(wp_c) + (1 - y) * log(1 - wp_c)),
    accuracy = mean(as.integer(wp >= 0.5) == y)
  )
}

game_pool <- unique(train_games)
valid_preds <- matrix(NA_real_, nrow(x_valid), N_MODELS)
test_preds <- matrix(NA_real_, nrow(x_test), N_MODELS)
per_model <- list()

for (b in seq_len(N_MODELS)) {
  cat("\nmodel", b, "of", N_MODELS, "\n")
  set.seed(1000 + b)
  keras3::set_random_seed(1000 + b)

  #a game drawn k times gets weight k
  draws <- table(sample(game_pool, length(game_pool), replace = TRUE))
  w <- as.numeric(draws[as.character(train_games)])
  w[is.na(w)] <- 0

  model <- keras_model_sequential() |>
    layer_dense(units = 16, activation = "relu", input_shape = ncol(x_train)) |>
    layer_dense(units = 8, activation = "relu") |>
    layer_dense(units = 1, activation = "sigmoid")
  model |> compile(optimizer = optimizer_adam(learning_rate = 0.001),
    loss = "binary_crossentropy")

  hist <- model |> fit(
    x = x_train, y = y_train, sample_weight = w,
    validation_data = list(x_valid, y_valid),
    epochs = 100, batch_size = 1024, verbose = 0,
    callbacks = list(callback_early_stopping(monitor = "val_loss", mode = "min",
      patience = 5, restore_best_weights = TRUE))
  )

  valid_preds[, b] <- as.numeric(predict(model, x_valid, batch_size = 32768, verbose = 0))
  test_preds[, b] <- as.numeric(predict(model, x_test, batch_size = 32768, verbose = 0))
  per_model[[b]] <- bind_cols(tibble(model = b, epochs = length(hist$metrics$loss)),
    score(valid_preds[, b], y_valid) |> rename_with(~ paste0("val_", .x)))
  print(per_model[[b]])
  keras3::save_model(model, sprintf("models/ensemble/wp_b%02d.keras", b), overwrite = TRUE)
}

per_model <- bind_rows(per_model)
write_csv(per_model, "models/ensemble_per_model_validation.csv")

summary_tbl <- bind_rows(
  bind_cols(tibble(model = "single models (mean)", split = "validation"),
    per_model |> summarise(brier = mean(val_brier), log_loss = mean(val_log_loss),
      accuracy = mean(val_accuracy))),
  bind_cols(tibble(model = "ensemble", split = "validation"), score(rowMeans(valid_preds), y_valid)),
  bind_cols(tibble(model = "ensemble", split = "test"), score(rowMeans(test_preds), y_test))
)
write_csv(summary_tbl, "models/ensemble_summary.csv")
print(summary_tbl)
