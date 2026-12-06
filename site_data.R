#data for the article site's interactive charts (docs/index.html) -> docs/data/. run after 03_ewp.R
source("functions.R")
library(jsonlite)

OUT <- "docs/data"
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
#7 digits so 1-decimal percents round the same as the article's
write_rows <- function(x, file) write_json(x, file.path(OUT, file), dataframe = "values", digits = 7)

#### recommendation map + peak edges: the eWP grid, last 3 minutes, margin within 10 ####
#rows: [margin, seconds left, net eWP of a 3 vs a 2, 90% lo, 90% hi, share of nets favoring a 3, rec]

ewp_grid <- read_parquet("data/eWP3_results.parquet") |>
  filter(end_game_seconds_remaining <= 180, abs(home_margin) <= 10) |>
  arrange(home_margin, desc(end_game_seconds_remaining))
write_rows(transmute(ewp_grid, home_margin, end_game_seconds_remaining, unname(ewp3_net), unname(ewp3_lo),
  unname(ewp3_hi), unname(share_models_3), rec), "ewp_grid.json")

#### knicks at spurs, 2026 finals: model win probability play by play ####

g <- open_dataset("data/clean_pbp.parquet") |>
  filter(game_id == 401859966) |>
  select(game_id, game_play_number, period_number, clock_display_value, text, home_team_abbrev,
    away_team_abbrev, home_score, away_score, home_margin, home_team_spread, end_game_seconds_remaining,
    home_team_pos, home_win) |>
  collect() |>
  arrange(game_play_number) |>
  filter(!is.na(home_team_pos), period_number <= 4)
g$wp <- predict_wp(load_wp_ensemble(), g)
write_json(list(
  home = g$home_team_abbrev[1], away = g$away_team_abbrev[1], home_win = g$home_win[1],
  #[seconds left, home wp, home score, away score, quarter, clock, play]
  plays = transmute(g, end_game_seconds_remaining, round(wp, 4), home_score, away_score, period_number,
    clock_display_value, text)
), file.path(OUT, "knicks_spurs.json"), dataframe = "values", auto_unbox = TRUE)

#### real shot mix: Q4 field goal attempts by the shooting team's margin and second ####
#rows: [margin, seconds left, 2s, 3s]

shots <- load_shots() |>
  filter(period_number == 4, secs <= 180, abs(off_margin) <= 10) |>
  summarise(twos = sum(fg3a == 0), threes = sum(fg3a == 1), .by = c(off_margin, secs)) |>
  arrange(off_margin, desc(secs))
write_rows(shots, "shot_counts.json")

#the zone chart's rows: each margin's main recommendation window and its real shot mix
write_rows(select(zone_shot_data(ewp_grid), off_margin, zone, from, to, n_shots, share_3, share_3_outside),
  "zone_shots.json")

message("wrote ", paste(list.files(OUT), collapse = ", "))
