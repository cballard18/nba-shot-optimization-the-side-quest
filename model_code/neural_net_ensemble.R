library(arrow)
library(tidyverse)
library(recipes)
library(keras3)

#20 copies of the wp net, each trained on a bootstrap resample of training games
#with its own seed. uses the split and recipe saved by neural_net.R
N_MODELS <- 20

dir.create("models/ensemble", showWarnings = FALSE, recursive = TRUE)
dir.create("results", showWarnings = FALSE)
invisible(file.remove(list.files("models/ensemble", pattern = "^wp_b\\d+\\.keras$", full.names = TRUE)))

df <- read_parquet("datasets/clean_pbp.parquet",
  col_select = c(game_id, home_margin, home_team_spread,
    end_game_seconds_remaining, home_team_pos, home_win)) |>
  filter(!is.na(home_team_pos))

split_assign <- read_parquet("models/split_games.parquet")
rec_prep <- readRDS("models/wp_recipe.rds")

train <- df |> semi_join(filter(split_assign, split == "train"), by = "game_id")
valid <- df |> semi_join(filter(split_assign, split == "validation"), by = "game_id")
test <- df |> semi_join(filter(split_assign, split == "test"), by = "game_id")

train_os <- train |>
  mutate(os_wt = if_else(end_game_seconds_remaining <= 60, 10L, 1L)) |>
  uncount(os_wt)

to_x <- function(d) bake(rec_prep, new_data = d) |> select(-home_win) |> as.matrix()
x_train <- to_x(train_os); y_train <- as.numeric(train_os$home_win)
x_valid <- to_x(valid); y_valid <- as.numeric(valid$home_win)
x_test <- to_x(test); y_test <- as.numeric(test$home_win)
train_games <- train_os$game_id
rm(train, train_os); invisible(gc())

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
write_csv(per_model, "results/ensemble_per_model_validation.csv")

summary_tbl <- bind_rows(
  bind_cols(tibble(model = "single models (mean)", split = "validation"),
    per_model |> summarise(brier = mean(val_brier), log_loss = mean(val_log_loss),
      accuracy = mean(val_accuracy))),
  bind_cols(tibble(model = "ensemble", split = "validation"), score(rowMeans(valid_preds), y_valid)),
  bind_cols(tibble(model = "ensemble", split = "test"), score(rowMeans(test_preds), y_test))
)
write_csv(summary_tbl, "results/ensemble_summary.csv")
print(summary_tbl)
