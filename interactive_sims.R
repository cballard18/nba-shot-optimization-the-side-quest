#data for the "make the call" game (interactive/index.html). run after 03_ewp.R.
#
#every spot in the last 2:30 of Q4 (1-150 seconds left), down 6 to up 4 (shooting team's ball, after a defensive rebound, no
#home court): simulate a forced 2 and a forced 3 to the final buzzer (overtime included) with
#nbasim, and write one json per spot to interactive/spots/:
#  the model's verdict at that spot (eWP edge, recommendation, share of the 20 models agreeing,
#  from data/eWP3_results.parquet, so the game matches the article), the win % to the buzzer for
#  each choice, and REPLAYS full games per choice for the page to play back, each with its win
#  probability once the first possession ends and that value's percentile among all N_RUNS runs
#  (the "luck"). interactive/spots/index.json lists every spot and its recommendation for the
#  page's draw. resumable: spots already written are skipped.
library(tidyverse)
library(arrow)
library(data.table, exclude = c("first", "last", "between", "transpose"))
library(nbasim)
library(jsonlite)

N_RUNS <- 2000L    #sims per spot and choice, for win % and luck
REPLAYS <- 50L     #of those, games kept for the page to play back
SECS <- 1:150
MARGINS <- -6:4
OUT <- "interactive/spots"
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)

spots <- read_parquet("data/eWP3_results.parquet") |>
  filter(end_game_seconds_remaining %in% SECS, home_margin %in% MARGINS) |>
  transmute(m = home_margin, t = end_game_seconds_remaining, rec, edge = ewp3_net,
    agree = if_else(ewp3_net < 0, 1 - share_models_3, share_models_3))

#the page's draw list, with the win probability before the shot (start of the page's chart)
spots$wp0 <- round(win_prob(rbindlist(map2(spots$t, spots$m,
  \(t, m) game_state(period = 4, secs_left = t, off_score = m, def_score = 0)))), 3)
write_json(select(spots, m, t, rec, wp0), file.path(OUT, "index.json"), dataframe = "columns")

#a game's events as compact rows: period, clock, offense (1 = reader), timeout before the play,
#event, fta, ftm, rebound, points, reader's score, opponent's score, reader's win prob after
pack_events <- function(pb) {
  pb[, .(p = period, c = clock, o = offense, to = as.integer(timeout %in% TRUE), e = event,
    fta, ftm, r = fifelse(is.na(rebound), "", substr(rebound, 1, 1)), pts = points,
    s1 = score1, s2 = score2, wp = round(wp, 3))]
}

sim_choice <- function(m, t, shot) {
  state <- game_state(period = 4, secs_left = t, off_score = m, def_score = 0)
  g <- simulate_games(games_from_states(state, N_RUNS), until = "game", pbp = TRUE, action = shot)
  pb <- as.data.table(g$pbp)
  setorder(pb, game)  #keeps play order within a game
  #win prob once the reader's first possession ends: the last play before the opponent has the ball
  poss <- pb[, .(pwp = wp[min(c(which(offense != 1)[1] - 1L, .N), na.rm = TRUE)]), by = game]
  res <- pb[, .(won = as.integer(last(score1) > last(score2))), by = game][poss, on = "game"]
  res[, pct := round(100 * frank(pwp, ties.method = "average") / .N)]
  keep <- sample(res$game, REPLAYS)
  list(
    win = round(mean(res$won), 4),
    pwp = round(mean(res$pwp), 4),
    runs = lapply(keep, \(k) c(as.list(res[game == k, .(won, pwp = round(pwp, 3), pct)]),
      list(ev = lapply(pack_events(pb[game == k]), I)))))  #I(): keep one-play games as arrays
}

set.seed(2026)
todo <- spots |> filter(!file.exists(file.path(OUT, sprintf("m%d_t%d.json", m, t))))
message(nrow(todo), " of ", nrow(spots), " spots to simulate")
for (i in seq_len(nrow(todo))) {
  s <- todo[i, ]
  out <- c(as.list(s), list(two = sim_choice(s$m, s$t, "fg2a"), three = sim_choice(s$m, s$t, "fg3a")))
  write_json(out, file.path(OUT, sprintf("m%d_t%d.json", s$m, s$t)), auto_unbox = TRUE, digits = NA)
  if (i %% 25 == 0) message(sprintf("%d / %d  (%s)", i, nrow(todo), format(Sys.time(), "%H:%M")))
}


#### win probability calculator (interactive/win-probability.html) ####

#the article's WP model for the browser: the 20 ensemble nets' weights and the recipe's 0-1 scaling, so
#the calculator runs the same model client-side. predictors, in order: home margin, home pregame spread
#(positive = home favored), seconds left in the game, home possession (1/0)
library(keras3)
library(recipes)
rec <- readRDS("models/wp_recipe.rds")
rng <- rec$steps[[1]]$ranges
paths <- sort(list.files("models/ensemble", pattern = "^wp_b\\d+\\.keras$", full.names = TRUE))
nets <- lapply(paths, \(p) {
  w <- get_weights(load_model(p))
  #kernel (inputs x units) as one array per input row, then the bias
  #I() keeps the one-unit output layer's values as arrays (auto_unbox would make them scalars)
  lapply(seq(1, length(w), 2), \(k) list(W = lapply(seq_len(nrow(w[[k]])), \(i) I(round(w[[k]][i, ], 7))),
    b = I(round(as.numeric(w[[k + 1]]), 7))))
})
write_json(list(inputs = colnames(rng), min = unname(rng["mins", ]), max = unname(rng["maxs", ]), nets = nets),
  "interactive/wp_model.json", auto_unbox = TRUE, digits = NA)
message("wrote interactive/wp_model.json: ", length(nets), " nets")
