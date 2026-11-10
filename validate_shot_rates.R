library(tidyverse)

#check shot outcome rates against pbpstats.com league totals
#(api.pbpstats.com/get-totals/nba?Season=YYYY-YY&SeasonType=...&Type=Team, saved
#to datasets/pbpstats_totals.csv). regular season and playoffs only.
#pbpstats shooting fouls include and-1s, so fouled misses = fouls - and-1 trips

pbps <- read_csv("datasets/pbpstats_totals.csv", show_col_types = FALSE)
ours <- read_csv("results/shot_outcomes_by_season.csv", show_col_types = FALSE) |>
  filter(season_type %in% c(2, 3)) |>
  pivot_wider(names_from = outcome, values_from = n, values_fill = 0) |>
  mutate(
    fga = `Made` + `And-1` + `Missed: offensive rebound` + `Missed: defensive rebound` + `Missed: other`,
    fgm = `Made` + `And-1`,
    fouled_miss = `Fouled (missed)`, and1 = `And-1`,
    oreb = `Missed: offensive rebound`, dreb = `Missed: defensive rebound`
  ) |>
  select(season, season_type, shot, fga, fgm, fouled_miss, and1, oreb, dreb)

theirs <- bind_rows(
  pbps |> transmute(season, season_type, shot = "2PT", fga = FG2A, fgm = FG2M,
    fouled_miss = TwoPtShootingFoulsDrawn - `2pt_And_1_Free_Throw_Trips`,
    and1 = `2pt_And_1_Free_Throw_Trips`,
    oreb = OffTwoPtReboundPct * (OffTwoPtRebounds + DefTwoPtRebounds),
    dreb = (1 - OffTwoPtReboundPct) * (OffTwoPtRebounds + DefTwoPtRebounds)),
  pbps |> transmute(season, season_type, shot = "3PT", fga = FG3A, fgm = FG3M,
    fouled_miss = ThreePtShootingFoulsDrawn - `3pt_And_1_Free_Throw_Trips`,
    and1 = `3pt_And_1_Free_Throw_Trips`,
    oreb = OffThreePtReboundPct * (OffThreePtRebounds + DefThreePtRebounds),
    dreb = (1 - OffThreePtReboundPct) * (OffThreePtRebounds + DefThreePtRebounds))
)

rates <- function(d) d |>
  summarise(.groups = "drop", across(c(fga, fgm, fouled_miss, and1, oreb, dreb), sum)) |>
  mutate(
    fg_pct = fgm / fga,
    #shares of all attempts, including fouled misses
    attempts = fga + fouled_miss,
    made_no_foul = (fgm - and1) / attempts, and1_rate = and1 / attempts,
    fouled_miss_rate = fouled_miss / attempts,
    oreb_rate = oreb / attempts, dreb_rate = dreb / attempts,
    oreb_pct_of_reb = oreb / (oreb + dreb)
  )

cmp_totals <- bind_rows(
  ours |> group_by(shot) |> rates() |> mutate(source = "hoopR (ours)"),
  theirs |> group_by(shot) |> rates() |> mutate(source = "pbpstats")
) |>
  select(source, shot, fga, fg_pct, made_no_foul, and1_rate, fouled_miss_rate,
    oreb_rate, dreb_rate, oreb_pct_of_reb) |>
  arrange(shot, source)
print(cmp_totals |> mutate(across(fg_pct:oreb_pct_of_reb, ~ round(100 * .x, 2))), width = 200)

#ours minus pbpstats by season, in percentage points
cmp_season <- inner_join(
  ours |> group_by(season, shot) |> rates(),
  theirs |> group_by(season, shot) |> rates(),
  by = c("season", "shot"), suffix = c("_ours", "_pbps")
) |>
  transmute(season, shot,
    fga_ratio = fga_ours / fga_pbps,
    d_fg_pct = 100 * (fg_pct_ours - fg_pct_pbps),
    d_fouled = 100 * (fouled_miss_rate_ours - fouled_miss_rate_pbps),
    d_and1 = 100 * (and1_rate_ours - and1_rate_pbps),
    d_oreb_pct = 100 * (oreb_pct_of_reb_ours - oreb_pct_of_reb_pbps))
print(cmp_season |> mutate(across(where(is.double), ~ round(.x, 2))), n = Inf)

write_csv(cmp_totals, "results/shot_rates_vs_pbpstats.csv")
write_csv(cmp_season, "results/shot_rates_vs_pbpstats_by_season.csv")
