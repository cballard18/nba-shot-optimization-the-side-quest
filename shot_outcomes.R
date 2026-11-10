library(tidyverse)
library(arrow)

#how each field goal attempt ends: made, and-1, fouled on a miss, or a miss
#with an offensive or defensive rebound. also free throw rates for the eWP tree
d <- open_dataset("datasets/clean_pbp.parquet") |>
  select(game_id, season, season_type, game_play_number, period_number, clock_display_value,
    type_text, scoring_play, shooting_play, fta, fg3a) |>
  collect() |>
  arrange(game_id, game_play_number) |>
  mutate(
    t = paste(period_number, clock_display_value),
    fga = coalesce(shooting_play & fta == 0, FALSE),
    is_ft = str_starts(type_text, "Free Throw"),
    is_reb = type_text %in% c("Offensive Rebound", "Defensive Rebound"),
    row = row_number()
  ) |>
  group_by(game_id) |>
  mutate(
    #next free throw / rebound at or after each row (subs and timeouts can sit in between)
    next_ft_row = rev(cummin(rev(if_else(is_ft, row, .Machine$integer.max)))),
    next_reb_row = rev(cummin(rev(if_else(is_reb, row, .Machine$integer.max))))
  ) |>
  ungroup()

look <- function(r, col) d[[col]][pmin(r, nrow(d))]

#free throw trip that follows each shooting foul at the same clock
fouls <- d |>
  filter(type_text == "Shooting Foul") |>
  mutate(ft_type = look(next_ft_row, "type_text")) |>
  filter(next_ft_row < .Machine$integer.max, look(next_ft_row, "t") == t,
    look(next_ft_row, "game_id") == game_id)

#fouled on a miss: a 2 or 3 shot trip
fouled <- fouls |>
  filter(ft_type %in% c("Free Throw - 1 of 2", "Free Throw - 1 of 3")) |>
  transmute(season, season_type,
    shot = if_else(ft_type == "Free Throw - 1 of 3", "3PT", "2PT"),
    outcome = "Fouled (missed)")

fga <- d |>
  filter(fga) |>
  mutate(
    next_fga_row = lead(row),
    #and-1: a 1 of 1 free throw at the same clock before the next shot
    and1 = coalesce(scoring_play & next_ft_row < next_fga_row &
      look(next_ft_row, "type_text") == "Free Throw - 1 of 1" & look(next_ft_row, "t") == t, FALSE),
    #rebound before the next shot or free throw
    reb = if_else(next_reb_row < pmin(next_fga_row, next_ft_row, na.rm = TRUE),
      look(next_reb_row, "type_text"), "other"),
    outcome = case_when(
      scoring_play & and1 ~ "And-1",
      scoring_play ~ "Made",
      reb == "Offensive Rebound" ~ "Missed: offensive rebound",
      reb == "Defensive Rebound" ~ "Missed: defensive rebound",
      TRUE ~ "Missed: other"),
    shot = if_else(fg3a == 1, "3PT", "2PT"))

by_season <- bind_rows(select(fga, season, season_type, shot, outcome), fouled) |>
  count(season, season_type, shot, outcome)
write_csv(by_season, "results/shot_outcomes_by_season.csv")

tab <- by_season |>
  count(shot, outcome, wt = n) |>
  group_by(shot) |> mutate(pct = n / sum(n), total = sum(n)) |> ungroup()
print(tab, n = Inf)
print(fga |> group_by(shot) |> summarise(fg_pct = mean(scoring_play), fga = n()))
write_csv(tab, "results/shot_outcomes.csv")

#ft% on shooting foul trips and how often the shooting team rebounds a missed last ft
ft <- d |>
  filter(str_detect(type_text, "^Free Throw - [123] of [123]$")) |>
  mutate(
    last = str_sub(type_text, -6, -6) == str_sub(type_text, -1),
    next_reb = if_else(next_reb_row - row <= 3 & look(next_reb_row, "game_id") == game_id,
      look(next_reb_row, "type_text"), NA_character_)
  )
ft_rates <- tibble(
  ft_pct = mean(ft$scoring_play),
  ft_last_miss_oreb = with(filter(ft, last, !scoring_play, !is.na(next_reb)),
    mean(next_reb == "Offensive Rebound"))
)
print(ft_rates)
write_csv(ft_rates, "results/ft_rates.csv")
