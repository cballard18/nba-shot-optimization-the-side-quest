library(tidyverse)

#expected win probability of a home team shot, used by eWP.R and charts.R
OUTCOMES <- c("Made", "And-1", "Fouled (missed)",
  "Missed: offensive rebound", "Missed: defensive rebound")
DT_REB <- 2L   #seconds for a rebound
DT_MAKE <- 2L  #seconds the clock runs on the inbound after a make (before 2:00)

#outcome rates per attempt from shot_outcomes.R; misses with no rebound are dropped
load_shot_rates <- function() {
  ft <- read_csv("results/ft_rates.csv", show_col_types = FALSE)
  list(
    shot = read_csv("results/shot_outcomes.csv", show_col_types = FALSE) |>
      filter(outcome %in% OUTCOMES) |>
      group_by(shot) |> mutate(p = n / sum(n)) |> ungroup(),
    ft_pct = ft$ft_pct,
    ft_oreb = ft$ft_last_miss_oreb
  )
}

#win probability after each outcome of a 2 and a 3, for the home team shooting
#from each row of grid (home_margin, end_game_seconds_remaining).
#returns list(`2PT` = list(outcome = n x 20 matrix), `3PT` = ...)
outcome_wp <- function(ens, grid, rates) {
  t0 <- grid$end_game_seconds_remaining
  times <- list(
    make = if_else(t0 > 120L, pmax(0L, t0 - DT_MAKE), t0),
    now = t0,
    reb = pmax(0L, t0 - DT_REB)
  )
  #every state a shot leads to, home up j more. home_team_pos is the team with the
  #ball after the play (get_pbp.R): 0 after a make or a made last free throw (the
  #other team inbounds) and after a defensive rebound, 1 after an offensive rebound.
  #free throws happen with the clock stopped
  states <- bind_rows(
    tibble(state = "made_fg", j = 2:3, pos = 0L, time = "make"),
    tibble(state = "made_ft", j = 1:4, pos = 0L, time = "now"),
    tibble(state = "dreb", j = 0:3, pos = 0L, time = "reb"),
    tibble(state = "oreb", j = 0:3, pos = 1L, time = "reb")
  )
  newdata <- pmap_dfr(states, \(state, j, pos, time) tibble(
    home_team_pos = pos,
    home_margin = grid$home_margin + j,
    end_game_seconds_remaining = times[[time]],
    home_team_spread = 0
  ))
  n <- nrow(grid)
  preds <- predict_wp_matrix(ens, newdata)
  wp <- map(seq_len(nrow(states)), \(k) preds[((k - 1) * n + 1):(k * n), , drop = FALSE]) |>
    set_names(paste0(states$state, "_", states$j))

  ft <- rates$ft_pct
  #missed last free throw at +j, then a rebound
  ft_miss <- function(j) rates$ft_oreb * wp[[paste0("oreb_", j)]] +
    (1 - rates$ft_oreb) * wp[[paste0("dreb_", j)]]
  #k free throws, m makes before the last one
  ft_trip <- function(k) reduce(map(0:(k - 1), \(m) dbinom(m, k - 1, ft) *
    (ft * wp[[paste0("made_ft_", m + 1)]] + (1 - ft) * ft_miss(m))), `+`)

  map(c("2PT" = 2L, "3PT" = 3L), \(k) list(
    "Made" = wp[[paste0("made_fg_", k)]],
    "And-1" = ft * wp[[paste0("made_ft_", k + 1)]] + (1 - ft) * ft_miss(k),
    "Fouled (missed)" = ft_trip(k),
    "Missed: offensive rebound" = wp$oreb_0,
    "Missed: defensive rebound" = wp$dreb_0
  ))
}

#expected win probability of a shot: sum of outcome chance x outcome wp
ewp <- function(owp, rates, shot_type) {
  p <- filter(rates$shot, shot == shot_type)
  reduce(map(OUTCOMES, \(o) p$p[p$outcome == o] * owp[[shot_type]][[o]]), `+`)
}
