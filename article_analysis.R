#every figure and number in the article, in article order. run after 01_data.R, 02_wp_model.R
#and 03_ewp.R
source("functions.R")

#the eWP grid from 03_ewp.R: last 3 minutes, margin within 10, shooting team's view
ewp_grid <- read_parquet("data/eWP3_results.parquet") |>
  filter(end_game_seconds_remaining <= 180, abs(home_margin) <= 10)


#### figure 1: down 2, 40s left, shooting team's ball ####

ewp_table(secs_left = 40, margin = -2, period = 4, file = "figures/fig1_down2_ewp.png")


#### figure 2: up 2, 40s left, shooting team's ball ####

ewp_table(secs_left = 40, margin = 2, period = 4, file = "figures/fig2_up2_ewp.png")


#### figure 3: knicks at spurs, 2026 finals, model win probability ####

game_wp_chart(401859966, flip = TRUE, file = "figures/fig3_knicks_spurs_wp.png")


#### model fit: brier and log loss on the held-out test games (from 02_wp_model.R) ####

print(read_csv("models/ensemble_summary.csv", show_col_types = FALSE))


#### calibration: how often teams win at a given model win probability (held-out test games) ####

split_games <- read_parquet("models/split_games.parquet")
test_pbp <- read_parquet("data/clean_pbp.parquet") |>
  filter(!is.na(home_team_pos)) |>
  semi_join(filter(split_games, split == "test"), by = "game_id")
test_pbp$wp <- predict_wp(load_wp_ensemble(), test_pbp)
test_pbp <- mutate(test_pbp, window = if_else(end_game_seconds_remaining <= 180, "Last 3 minutes", "All plays"))
#plays in the last 3 minutes count in both
calib_data <- bind_rows(mutate(test_pbp, window = "All plays"), filter(test_pbp, window == "Last 3 minutes"))

#win rate for plays within 2.5 points of each model win probability
calib_check <- function(d) map_dfr(c(.10, .25, .50, .75, .90), \(t) {
  b <- filter(d, abs(wp - t) <= 0.025)
  tibble(model_wp = t, plays = nrow(b), games = n_distinct(b$game_id), win_rate = mean(b$home_win))
})
print(calib_data |> group_by(window) |> group_modify(\(d, k) calib_check(d)) |> ungroup())

#figure: 5-point bins, model win probability vs actual win rate
calib_bins <- calib_data |>
  mutate(bin = pmin(floor(wp * 20), 19)) |>
  summarise(model_wp = mean(wp), win_rate = mean(home_win), plays = n(), .by = c(window, bin)) |>
  filter(plays >= 100)
#direct labels in the open space either side of the diagonal
calib_labs <- tribble(
  ~window,          ~model_wp, ~win_rate, ~hjust,
  "Last 3 minutes",  0.40,      0.60,      1,
  "All plays",       0.62,      0.40,      0
)

p_calib <- ggplot(calib_bins, aes(model_wp, win_rate, color = window)) +
  geom_abline(slope = 1, intercept = 0, color = "gray75", linewidth = 0.5, linetype = "dashed") +
  geom_line(linewidth = 0.8) +
  geom_point(size = 2.2) +
  geom_text(data = calib_labs, aes(label = window, hjust = hjust), size = 3.8, fontface = "bold") +
  scale_color_manual(values = c("All plays" = "gray60", "Last 3 minutes" = INK), guide = "none") +
  scale_x_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25), labels = scales::percent) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.25), labels = scales::percent) +
  coord_equal() +
  labs(
    title = "Win Probability Model Calibration",
    subtitle = "How often the home team won at each model win probability, held-out test games",
    x = "Model win probability",
    y = "Actual win rate",
    caption = "Plays grouped in 5-point bins; bins with fewer than 100 plays dropped. Dashed line: perfect calibration."
  ) +
  theme_article() +
  theme(
    plot.title = element_text(face = "bold", size = 17, color = INK),
    axis.text = element_text(color = MUTED, size = 9.5),
    axis.title = element_text(color = MUTED, size = 10),
    panel.grid.major = element_line(color = "gray92", linewidth = 0.4)
  )
ggsave("figures/fig_calibration.png", p_calib, width = 7, height = 7.5, dpi = 300)
rm(test_pbp, calib_data); invisible(gc())


#### figure 4: outcome paths after a two, up 2 with 40s left ####

outcome_path_chart(secs_left = 40, margin = 2, shot = "fg2a", file = "figures/fig4_outcome_path_up2.png")

#real shot mix at the same spot, for comparison
print(shot_mix(secs_left = 40, margin = 2, period = 4, window = 0))


#### how often each shot is clearly recommended ####

#overall: share of (second, margin) spots in the window where the model makes each call
print(count(ewp_grid, rec) |> mutate(share = n / sum(n)))

#by game state: twos and threes for trailing, tied and leading teams
print(ewp_grid |>
  mutate(state = case_when(home_margin < 0 ~ "trailing", home_margin == 0 ~ "tied", TRUE ~ "leading")) |>
  summarise(spots = n(), share_3 = mean(rec == "3"), share_2 = mean(rec == "2"),
    share_none = mean(rec == "neutral"), .by = state))


#### figure 5: optimal shot by game situation ####

margin_lab <- function(m) case_when(m < 0 ~ paste("Down", -m), m == 0 ~ "Tied", TRUE ~ paste("Up", m))
PLOT_SECS <- 180L
PLOT_MARGINS <- -7:5   #every call falls between down 6 and up 4, plus a row of context each side

#diverging scale: how much win probability the better shot adds. each arm is a one-hue ramp around
#the article's 2/3 colors (validated with the dataviz skill: monotone, even steps, colorblind-safe
#against the other arm), with the neutral gray midpoint for "too close to call"
EDGE_BINS <- c("1-2%", "2-3%", "3-5%", "5%+")
RAMP_2 <- setNames(c("#ff8527", "#d96a04", "#af5401", "#873f00"), EDGE_BINS)
RAMP_3 <- setNames(c("#61b2f3", "#4294d3", "#1f77b4", "#045b90"), EDGE_BINS)
NO_CALL <- "#ecece8"
#white text on the darker steps, dark ink on the rest (whichever reads better)
on_fill <- function(hex) {
  lum <- apply(col2rgb(hex) / 255, 2, \(c) sum(c(0.2126, 0.7152, 0.0722) * ifelse(c <= 0.03928, c / 12.92, ((c + 0.055) / 1.055)^2.4)))
  if_else(1.05 / (lum + 0.05) >= 4.5, "white", INK)
}

rec_cells <- ewp_grid |>
  filter(end_game_seconds_remaining <= PLOT_SECS, home_margin %in% PLOT_MARGINS) |>
  mutate(
    bin = as.character(cut(100 * abs(ewp3_net), c(1, 2, 3, 5, Inf), labels = EDGE_BINS, right = FALSE)),
    key = if_else(rec == "neutral", "none", paste(rec, bin)),
    fill = case_when(rec == "2" ~ RAMP_2[bin], rec == "3" ~ RAMP_3[bin], TRUE ~ NO_CALL)
  )

#legend order, left to right: biggest edge for a 2 ... too close to call ... biggest edge for a 3
legend_keys <- c(paste("2", rev(EDGE_BINS)), "none", paste("3", EDGE_BINS))
legend_vals <- setNames(c(rev(RAMP_2), NO_CALL, RAMP_3), legend_keys)
legend_labs <- c(rev(EDGE_BINS), "Too close", EDGE_BINS)

#direct labels inside each region, on a patch of the cell's own color so the grid doesn't cut them
region_labs <- tribble(
  ~x,  ~y, ~label,
  75,   3, "Shoot a 2",
  75,  -5, "Shoot a 3",
  150, -3, "Too close to call"
) |>
  left_join(select(rec_cells, x = end_game_seconds_remaining, y = home_margin, fill), by = c("x", "y")) |>
  mutate(col = if_else(fill == NO_CALL, MUTED, on_fill(fill)))

p_rec <- ggplot(rec_cells, aes(end_game_seconds_remaining, home_margin)) +
  geom_raster(aes(fill = key)) +
  #time grid: a hairline every 15 seconds, heavier every 30; rows separated the same way
  geom_vline(xintercept = seq(15, PLOT_SECS - 15, 30), color = "white", linewidth = 0.25) +
  geom_vline(xintercept = seq(30, PLOT_SECS - 30, 30), color = "white", linewidth = 0.7) +
  geom_hline(yintercept = head(PLOT_MARGINS, -1) + 0.5, color = "white", linewidth = 0.7) +
  geom_label(data = region_labs, aes(x, y, label = label, color = col, fill = I(fill)), size = 4.4,
    fontface = "bold", linewidth = 0, label.padding = unit(0.25, "lines"), show.legend = FALSE) +
  scale_fill_manual(values = legend_vals, breaks = legend_keys, labels = legend_labs,
    name = "Win probability the better shot adds:   orange = a 2,  blue = a 3") +
  scale_color_identity() +
  scale_x_reverse(expand = c(0, 0), breaks = seq(0, PLOT_SECS, 30), labels = clock_lab) +
  scale_y_continuous(expand = c(0, 0), breaks = PLOT_MARGINS, labels = margin_lab(PLOT_MARGINS)) +
  guides(fill = guide_legend(nrow = 1, title.position = "top", label.position = "bottom",
    keywidth = unit(46, "pt"), keyheight = unit(12, "pt"))) +
  labs(
    x = "Time remaining",
    y = NULL,
    title = "Optimal Shot Selection by Game Situation",
    subtitle = "The better shot for the team with the ball, last 3 minutes of the 4th quarter. Darker = bigger edge",
    caption = paste0("A shot is marked when it adds more than 1% to win probability and 18 of 20 bootstrap models agree. ",
      "Gray: too close to call.\nRest of the possession simulated with nbasim; no home court.")
  ) +
  theme_article() +
  theme(
    plot.title = element_text(face = "bold", size = 17, color = INK),
    axis.text.y = element_text(color = INK, size = 10.5, face = "bold"),
    axis.text.x = element_text(color = MUTED, size = 9.5),
    axis.title.x = element_text(color = MUTED, size = 10, margin = margin(t = 8)),
    legend.position = "bottom",
    legend.justification = "left",
    legend.title = element_text(size = 10, color = INK, face = "bold"),
    legend.text = element_text(size = 9, color = MUTED),
    legend.key.spacing.x = unit(2, "pt")
  )
ggsave("figures/fig5_shot_recommendation.png", p_rec, width = 12, height = 7, dpi = 300)


#### figure 6: largest edge at each margin ####

buzzer_lab <- function(s) if_else(s == 0, "buzzer", clock_lab(s))

rec_margins <- ewp_grid$home_margin[ewp_grid$rec != "neutral"]
margins <- min(rec_margins):max(rec_margins)

peaks <- ewp_grid |>
  filter(rec != "neutral", home_margin %in% margins) |>
  slice_max(abs(ewp3_net), n = 1, with_ties = FALSE, by = home_margin) |>
  mutate(
    shot = if_else(rec == "3", "3", "2"),
    label = sprintf("+%.1f%%  at %s", 100 * abs(ewp3_net), buzzer_lab(end_game_seconds_remaining))
  )
rows <- tibble(home_margin = margins) |>
  left_join(peaks, by = "home_margin") |>
  mutate(margin = factor(margin_lab(home_margin), levels = margin_lab(margins)))
has_edge <- filter(rows, !is.na(ewp3_net))
#room past the longest whisker for its "+x.x%  at m:ss" label
lim <- max(abs(c(peaks$ewp3_lo, peaks$ewp3_hi))) + 0.09

p_peak <- ggplot(rows, aes(y = margin)) +
  geom_vline(xintercept = 0, color = "gray60", linewidth = 0.5) +
  geom_col(data = has_edge, aes(x = ewp3_net, fill = shot), width = 0.5) +
  geom_errorbar(data = has_edge, aes(xmin = ewp3_lo, xmax = ewp3_hi),
    orientation = "y", width = 0.22, linewidth = 0.45, color = "gray25") +
  geom_text(data = has_edge,
    aes(x = if_else(ewp3_net > 0, ewp3_hi + 0.004, ewp3_lo - 0.004), label = label,
      hjust = if_else(ewp3_net > 0, 0, 1)),
    size = 3.4, color = INK) +
  geom_text(data = filter(rows, is.na(ewp3_net)), aes(x = 0, label = "no reliable edge"),
    size = 3.2, color = MUTED, fontface = "italic") +
  #direction labels in ink, each with a swatch of its shot's color
  annotate("point", x = -lim + 0.006, y = length(margins) + 0.85, shape = 22, size = 3.8, stroke = 0, fill = COL_2) +
  annotate("text", x = -lim + 0.014, y = length(margins) + 0.85, label = "← 2 is better",
    hjust = 0, size = 4, fontface = "bold", color = INK) +
  annotate("point", x = lim - 0.006, y = length(margins) + 0.85, shape = 22, size = 3.8, stroke = 0, fill = COL_3) +
  annotate("text", x = lim - 0.014, y = length(margins) + 0.85, label = "3 is better →",
    hjust = 1, size = 4, fontface = "bold", color = INK) +
  scale_fill_manual(values = c("2" = COL_2, "3" = COL_3), guide = "none") +
  scale_x_continuous(limits = c(-lim, lim), breaks = seq(-0.20, 0.20, 0.05),
    labels = function(v) paste0(round(abs(100 * v)), "%")) +
  scale_y_discrete(drop = FALSE, expand = expansion(add = c(0.6, 1.3))) +
  coord_cartesian(clip = "off") +
  labs(
    title = "Where Shot Type Matters Most",
    subtitle = "Largest win probability gained by choosing the better shot, at each score margin (shooting team's view)",
    x = "Win probability added per shot vs. the other shot type",
    y = NULL,
    caption = paste0("Label: peak edge and the time remaining when it occurs. Whiskers: 90% interval across 20 bootstrap models.\n",
      "Only situations where the better shot adds more than 1% and 18 of 20 models agree. Rest of the possession simulated with nbasim; no home court.")
  ) +
  theme_article() +
  theme(
    plot.title = element_text(face = "bold", size = 17, color = INK),
    axis.text.y = element_text(color = INK, size = 11, face = "bold"),
    axis.text.x = element_text(color = MUTED, size = 9.5),
    axis.title.x = element_text(color = MUTED, size = 10, margin = margin(t = 8)),
    panel.grid.major.x = element_line(color = "gray92", linewidth = 0.4)
  )
ggsave("figures/fig6_peak_by_margin.png", p_peak, width = 10, height = 7, dpi = 300)


#### figure 7: what teams actually shoot inside the recommendation windows ####

zone_shot_chart(file = "figures/fig7_zone_shot_mix.png", grid = ewp_grid)
