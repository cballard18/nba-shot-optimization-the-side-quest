library(keras3)
library(recipes)
library(dplyr)

load_wp_ensemble <- function(dir = "models/ensemble") {
  paths <- sort(list.files(dir, pattern = "^wp_b\\d+\\.keras$", full.names = TRUE))
  if (length(paths) == 0) stop("no models in ", dir, ", run model_code/neural_net_ensemble.R")
  list(recipe = readRDS("models/wp_recipe.rds"), models = lapply(paths, load_model))
}

#n x 20 matrix of win probabilities, one column per model
predict_wp_matrix <- function(ens, newdata, batch_size = 32768) {
  outcomes <- ens$recipe$var_info$variable[ens$recipe$var_info$role == "outcome"]
  x <- bake(ens$recipe, new_data = newdata) |>
    select(-any_of(outcomes)) |>
    as.matrix()
  vapply(ens$models, \(m) as.numeric(predict(m, x, batch_size = batch_size, verbose = 0)),
    numeric(nrow(x))) |>
    matrix(nrow = nrow(x))
}

#ensemble win probability
predict_wp <- function(ens, newdata, batch_size = 32768) {
  rowMeans(predict_wp_matrix(ens, newdata, batch_size))
}
