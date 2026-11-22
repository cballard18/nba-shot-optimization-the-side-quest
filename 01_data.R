library(tidyverse)
library(hoopR)
library(arrow)

#raw pbp was pulled once from hoopR and saved
#df <- hoopR::load_nba_pbp(seasons = 2016:2026)
#write_parquet(df, "datasets/raw_pbp.parquet")
df <- read_parquet("datasets/raw_pbp.parquet")

#fix one cell for a matt bonner foul in 2016
df$team_id[90503] <- 24
#fix score error in pistons hawks game in dec 2017
df$home_score[1603184] <- 26
df$home_score[1603185] <- 26

clean_df <- df |>
  filter(home_team_id < 100, away_team_id < 100) |>
  mutate(
    #hoopR's end_game_seconds_remaining is off from the game clock, so rebuild it
    #for regulation from the period and clock (OT keeps hoopR's value)
    end_game_seconds_remaining = if_else(
      period_number <= 4,
      (4 - period_number) * 720 + clock_minutes * 60 + clock_seconds,
      end_game_seconds_remaining
    ),
    end_game_seconds_remaining = if_else(
      text == "End of the 4th Quarter" | type_text == "End Game",
      0, end_game_seconds_remaining
    )
  ) |>
  fill(end_game_seconds_remaining, .direction = "down") |>
  mutate(
    home_margin = home_score - away_score,
    home_win = if_else(max(home_score) > max(away_score), 1L, 0L),
    fta = as.integer(str_detect(text, regex("free throw", ignore_case = TRUE))),

    #espn text often leaves "three" off 3s, so makes use score_value and misses
    #use the text, then the listed distance, then the coordinates for 22-24 ft
    shot_ft = as.numeric(str_match(text, "(\\d+)-foot")[, 2]),
    shot_ax = abs(coordinate_x_raw - 25),
    shot_dist = sqrt(shot_ax^2 + coordinate_y_raw^2),
    corner3 = shot_ax >= 22 & coordinate_y_raw <= 9,
    fg3a = coalesce(as.integer(shooting_play & fta == 0 & if_else(
      scoring_play,
      score_value == 3,
      str_detect(text, regex("three", ignore_case = TRUE)) |
        coalesce(shot_ft >= 25, FALSE) |
        coalesce(shot_ft %in% 22:24 & (corner3 | shot_dist >= 24), FALSE)
    )), 0L),

    .by = game_id
  ) |>
  #possession: the team with the ball AFTER the row, to match the score and clock on the row.
  #turnovers go to the other team, fouls to the fouled team, rebounds to the rebounder. any
  #other row (shots, free throws, timeouts, subs, violations) goes to the team of the next
  #shot, free throw or turnover in the period (for a miss, that is the rebounding team). rows
  #with nothing after them in the period keep the acting team (fouled team on fouls)
  group_by(game_id, period_number) |>
  mutate(
    other_team = if_else(team_id == home_team_id, away_team_id, home_team_id),
    foul = str_detect(type_text, regex("Foul", ignore_case = TRUE)) &
      !str_detect(type_text, regex("Technical Foul|No Foul|Double", ignore_case = TRUE)),
    tov = str_detect(paste(type_text, text), regex("turnover", ignore_case = TRUE)) &
      type_text != "No Turnover",
    reb = str_detect(type_text, "Rebound"),
    #rows whose team_id has the ball when they happen: field goal tries, free throws (not
    #technicals), turnovers
    anchor = coalesce(shooting_play & (fta == 0L | !str_detect(type_text, "Technical")), FALSE) | tov,
    next_anchor = lead(if_else(anchor, team_id, NA_integer_))
  ) |>
  fill(next_anchor, .direction = "up") |>
  ungroup() |>
  mutate(
    pos_team = case_when(
      tov ~ other_team,
      foul ~ other_team,
      reb ~ team_id,
      !is.na(next_anchor) ~ next_anchor,
      TRUE ~ team_id
    ),
    home_team_pos = as.integer(pos_team == home_team_id)
  ) |>
  select(-shot_ft, -shot_ax, -shot_dist, -corner3, -other_team, -foul, -tov, -reb, -anchor,
    -next_anchor, -pos_team)

rm(df)
gc()

write_parquet(clean_df, "datasets/clean_pbp.parquet")
