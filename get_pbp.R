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

    #possession: the team credited with the action, flipped on fouls
    foul = str_detect(type_text, regex("Foul", ignore_case = TRUE)) &
      !str_detect(type_text, regex("Technical Foul|No Foul", ignore_case = TRUE)),
    pos_team = case_when(
      foul & team_id == home_team_id ~ away_team_id,
      foul & team_id != home_team_id ~ home_team_id,
      TRUE ~ team_id
    ),
    home_team_pos = as.integer(pos_team == home_team_id),
    .by = game_id
  ) |>
  select(-shot_ft, -shot_ax, -shot_dist, -corner3, -foul, -pos_team)

rm(df)
gc()

write_parquet(clean_df, "datasets/clean_pbp.parquet")
