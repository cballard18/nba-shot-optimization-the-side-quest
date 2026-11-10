# You Don't Need a Three Here

When does a 2 beat a 3 late in NBA games? This repo builds a win probability model from play-by-play data, then uses it to compare the expected win probability (eWP) of shooting a 2 vs. a 3 for every time and score in the last six minutes of regulation.

## Method

- **Win probability:** a 20-model bagged ensemble of small neural nets. Inputs are home margin, time remaining, possession, and pregame spread, using hoopR play-by-play from 2016-2026 with a 70/15/15 train/validation/test split by game. On the 2,125 held-out test games it scores 0.147 Brier, 0.442 log loss, and 78.0% accuracy.
- **Shot outcomes:** league rates for a make, an and-1, a foul on a miss, an offensive rebound, and a defensive rebound, checked against [pbpstats.com](https://www.pbpstats.com). Free throws and rebounds off a missed last free throw are included.
- **eWP:** each outcome's chance times the win probability of the state it leads to. A shot is recommended when its edge is above 1% and at least 90% of the 20 models agree.

## Run order

| Script | Does |
|---|---|
| `get_pbp.R` | cleans `datasets/raw_pbp.parquet` into `datasets/clean_pbp.parquet` |
| `model_code/neural_net.R` | game split and feature scaling (`models/split_games.parquet`, `models/wp_recipe.rds`) |
| `model_code/neural_net_ensemble.R` | trains the 20 models in `models/ensemble/` |
| `nn_testing.R` | ensemble metrics by split |
| `shot_outcomes.R` | shot outcome and free throw rates in `results/` |
| `validate_shot_rates.R` | compares those rates to pbpstats (`datasets/pbpstats_totals.csv`) |
| `eWP.R` | eWP grid in `datasets/eWP3_results.parquet` |
| `charts.R` | every figure in `plots/` |

`model_code/ensemble_utils.R` loads and predicts from the ensemble. `model_code/ewp_utils.R` holds the eWP decision tree.

## Figures

| Figure | File |
|---|---|
| Single-game win probability (Knicks–Spurs) | `plots/game_wp_401859966.png` |
| Average win probability by time and score | `plots/wp_heatmap_full.png` |
| Calibration by quarter | `plots/brier_by_quarter.png` |
| How each shot type ends | `plots/shot_outcome_table.png` |
| eWP decision tree, tied at 1:45 | `plots/ewp_example_table.png` |
| Optimal shot by game situation | `plots/shot_type_recommendation.png` |
| Largest edge at each margin | `plots/ewp_peak_by_margin.png` |
| What teams actually shoot | `plots/share3_by_model_edge.png` |

To chart another game, call `game_wp_chart(game_id)` from `charts.R`. `game_wp_chart(random_test_game(2026, close = TRUE))` picks a random close held-out game from 2026.

## Caveats

- Not causal. Shot choice also reflects defense, personnel, and the shot clock.
- Shooting and rebounding rates are league averages, not team or player specific, and shots are only split into 2s and 3s.
- Recommendations assume a pregame spread of 0, with the shooting team treated as the home team.
