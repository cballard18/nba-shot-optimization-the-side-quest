library(tidyverse)
library(arrow)
source("functions.R")

set.seed(2026)

#shooting team has the ball, last 3 minutes, margin within 10, no home court (spread 0)
grid <- expand_grid(home_margin = -10:10, end_game_seconds_remaining = 180:0)
sims <- simulate_shots(grid)

#cells x 20: one edge per WP net, all scored on the same simulated possessions
edge <- ewp(sims, "3PT") - ewp(sims, "2PT")

#recommend a shot when its edge is > 1% and at least 90% of the models agree (classify_edge)
grid_results <- bind_cols(grid, classify_edge(edge))
print(count(grid_results, rec))

write_parquet(grid_results, "data/eWP3_results.parquet")
