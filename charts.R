library(tidyverse)
library(arrow)
library(scico)
source("model_code/ensemble_utils.R")
source("model_code/ewp_utils.R")

#every figure in the article. run after eWP.R and shot_outcomes.R

ens <- load_wp_ensemble()
rates <- load_shot_rates()
ewp_grid <- read_parquet("datasets/eWP3_results.parquet")
pbp <- open_dataset("datasets/clean_pbp.parquet")
split_games <- read_parquet("models/split_games.parquet")

COL_2 <- "#ff7f0e"
COL_3 <- "#1f77b4"
INK <- "gray15"
MUTED <- "gray45"

pct <- function(x, acc = 0.1) scales::percent(x, accuracy = acc)
clock_lab <- function(s) paste0(s %/% 60, ":", sprintf("%02d", s %% 60))

theme_article <- function(base = theme_minimal) {
  base(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 16, color = INK),
      plot.subtitle = element_text(size = 10.5, color = MUTED, margin = margin(t = 2, b = 12)),
      plot.caption = element_text(size = 8.8, color = MUTED, hjust = 0, lineheight = 1.25,
        margin = margin(t = 12)),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      panel.grid = element_blank(),
      plot.background = element_rect(fill = "white", color = NA),
      plot.margin = margin(16, 20, 12, 16)
    )
}

theme_bw_article <- function() {
  theme_bw(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(size = 10, color = "gray30"),
      panel.grid.minor = element_blank()
    )
}


#### single game win probability (espn style) ####

#a random held-out test game that ended in regulation
random_test_game <- function(yr = NULL, close = FALSE) {
  test_ids <- split_games$game_id[split_games$split == "test"]
  games <- filter(pbp, game_id %in% test_ids)
  if (!is.null(yr)) games <- filter(games, season == yr)
  games |>
    group_by(game_id) |>
    summarise(max_period = max(period_number), margin = max(home_score) - max(away_score)) |>
    collect() |>
    filter(max_period == 4, !close | abs(margin) <= 3) |>
    pull(game_id) |>
    sample(1)
}

team_colors <- read_csv("datasets/team_colors.csv", show_col_types = FALSE)

oklab <- function(hex) {
  rgb <- t(col2rgb(hex)) / 255
  lin <- ifelse(rgb <= 0.04045, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
  lms <- (lin %*% t(matrix(c(
    0.4122214708, 0.5363325363, 0.0514459929,
    0.2119034982, 0.6806995451, 0.1073969566,
    0.0883024619, 0.2817188376, 0.6299787005), 3, byrow = TRUE)))^(1 / 3)
  lms %*% t(matrix(c(
    0.2104542553, 0.7936177850, -0.0040720468,
    1.9779984951, -2.4285922050, 0.4505937099,
    0.0259040371, 0.7827717662, -0.8086757660), 3, byrow = TRUE))
}
color_dist <- function(a, b) 100 * sqrt(sum((oklab(a) - oklab(b))^2))
contrast_white <- function(hex) {
  rgb <- col2rgb(hex) / 255
  lin <- ifelse(rgb <= 0.03928, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
  1.05 / (sum(c(0.2126, 0.7152, 0.0722) * lin) + 0.05)
}

#primary color unless it is too light on white or too close to the other team
pick_colors <- function(home_id, away_id) {
  opts <- function(id) {
    row <- filter(team_colors, team_id == id)
    o <- c(row$color, row$alternate_color)
    o <- o[sapply(o, contrast_white) >= 2.5]
    if (length(o) == 0) "gray35" else o
  }
  h <- opts(home_id); a <- opts(away_id)
  away <- a[which(sapply(a, color_dist, b = h[1]) >= 20)[1]]
  if (!is.na(away)) return(c(home = h[1], away = away))
  home <- h[which(sapply(h, color_dist, b = a[1]) >= 20)[1]]
  if (!is.na(home)) c(home = home, away = a[1]) else c(home = h[1], away = "gray55")
}

tint <- function(hex, amt = 0.82) {
  rgb_ <- col2rgb(hex) / 255
  rgb(t(rgb_ + (1 - rgb_) * amt))
}

#flip = TRUE puts the away team on top
game_wp_chart <- function(game, flip = FALSE) {
  g <- pbp |>
    filter(game_id == game) |>
    select(game_id, game_play_number, game_date, period_number, home_team_id, home_team_abbrev,
      away_team_id, away_team_abbrev, home_score, away_score, home_margin, home_team_spread,
      end_game_seconds_remaining, home_team_pos, home_win) |>
    collect() |>
    arrange(game_play_number) |>
    filter(!is.na(home_team_pos), period_number <= 4)
  g$wp <- predict_wp(ens, g)

  home <- g$home_team_abbrev[1]; away <- g$away_team_abbrev[1]
  cols <- pick_colors(g$home_team_id[1], g$away_team_id[1])
  top <- if (flip) "away" else "home"
  bottom <- if (flip) "home" else "away"
  to_top <- function(home_wp) if (flip) 1 - home_wp else home_wp

  #straight lines play to play, split at 50% so each stretch takes one team's color
  pts <- tibble(
    x = c(2880, g$end_game_seconds_remaining, 0),
    y = to_top(c(g$wp[1], g$wp, g$home_win[1]))
  ) |>
    mutate(key = row_number())
  n <- nrow(pts)
  i <- which((pts$y[-n] - 0.5) * (pts$y[-1] - 0.5) < 0)
  crossings <- tibble(
    x = pts$x[i] + (0.5 - pts$y[i]) / (pts$y[i + 1] - pts$y[i]) * (pts$x[i + 1] - pts$x[i]),
    y = 0.5,
    key = i + 0.5
  )
  #each crossing point ends one stretch and starts the next
  line_pts <- bind_rows(
    mutate(pts, starts_run = FALSE),
    mutate(crossings, starts_run = FALSE),
    mutate(crossings, key = key + 0.01, starts_run = TRUE)
  ) |>
    arrange(key) |>
    mutate(
      side = case_when(y > 0.5 ~ top, y < 0.5 ~ bottom),
      run = cumsum(starts_run)
    ) |>
    group_by(run) |>
    mutate(team = coalesce(first(na.omit(side)), top)) |>
    ungroup()
  shade <- line_pts |>
    group_by(run, team) |>
    reframe(px = c(x, last(x), first(x)), py = c(y, 0.5, 0.5))

  date <- g$game_date[1]
  game_day <- paste0(format(date, "%B "), as.integer(format(date, "%d")), format(date, ", %Y"))
  pre <- c(home = g$wp[1], away = 1 - g$wp[1])
  abbrev <- c(home = home, away = away)
  pre_txt <- sprintf("Pregame win probability:  %s %.1f%%   %s %.1f%%",
    abbrev[top], 100 * pre[top], abbrev[bottom], 100 * pre[bottom])
  tags <- tibble(y = c(0.93, 0.07), team = abbrev[c(top, bottom)], col = cols[c(top, bottom)])

  p <- ggplot() +
    geom_vline(xintercept = c(2160, 1440, 720), color = "gray90", linewidth = 0.5) +
    geom_hline(yintercept = c(0, 1), color = "gray90", linewidth = 0.4) +
    geom_polygon(data = shade, aes(px, py, group = run, fill = team), color = NA) +
    geom_hline(yintercept = 0.5, color = "gray70", linewidth = 0.5) +
    geom_path(data = line_pts, aes(x, y, group = run, color = team),
      linewidth = 0.8, lineend = "round", linejoin = "round") +
    geom_point(data = tags, aes(x = 2845, y = y), shape = 21, size = 5.5,
      fill = tags$col, color = "white", stroke = 1.2) +
    geom_text(data = tags, aes(x = 2805, y = y, label = team), hjust = 0,
      size = 4, fontface = "bold", color = INK) +
    scale_fill_manual(values = c(home = tint(cols[["home"]]), away = tint(cols[["away"]])), guide = "none") +
    scale_color_manual(values = cols, guide = "none") +
    scale_x_reverse(limits = c(2880, 0), breaks = c(2520, 1800, 1080, 360),
      labels = c("1st", "2nd", "3rd", "4th"), expand = c(0, 0)) +
    scale_y_continuous(limits = c(0, 1), breaks = c(0, 0.5, 1), labels = c("100", "50", "100"),
      expand = expansion(add = 0.02)) +
    coord_cartesian(clip = "off") +
    labs(
      title = sprintf("%s %d   @   %s %d", away, max(g$away_score), home, max(g$home_score)),
      subtitle = paste0("Final  ·  ", game_day),
      x = NULL, y = NULL,
      caption = paste0(pre_txt, "\nWin probability: 20-model bagged neural net ensemble  |  Data: hoopR play-by-play")
    ) +
    theme_article() +
    theme(
      plot.title = element_text(face = "bold", size = 18, color = INK),
      plot.subtitle = element_text(size = 10.5, color = MUTED, margin = margin(t = 2, b = 14)),
      axis.text.y = element_text(color = MUTED, size = 9.5),
      axis.text.x = element_text(color = MUTED, size = 10.5, face = "bold", margin = margin(t = 6)),
      plot.margin = margin(18, 22, 12, 16)
    )
  ggsave(sprintf("plots/game_wp_%s.png", game), p, width = 11, height = 5.5, dpi = 300)
}

#knicks at spurs, 2026 finals
game_wp_chart(401859966, flip = TRUE)


#### model: average wp by time and score, brier by quarter ####

df <- pbp |>
  select(game_id, period_number, end_game_seconds_remaining, home_margin,
    home_team_spread, home_team_pos, home_win) |>
  collect() |>
  filter(!is.na(home_team_pos))
df$wp <- predict_wp(ens, df)

p_heat <- df |>
  mutate(seconds_round = as.integer(round(end_game_seconds_remaining))) |>
  summarise(mean_wp = mean(wp), .by = c(seconds_round, home_margin, home_team_pos)) |>
  ggplot(aes(seconds_round, home_margin, fill = mean_wp)) +
  geom_raster(interpolate = TRUE) +
  scale_fill_scico(palette = "vik", midpoint = 0.5, labels = scales::percent_format(),
    name = "Win\nProbability") +
  scale_x_reverse(expand = c(0, 0), breaks = seq(0, 2880, 480),
    labels = function(x) paste0(x %/% 60, " min")) +
  scale_y_continuous(expand = c(0, 0), breaks = seq(-60, 60, 10)) +
  geom_hline(yintercept = 0, color = "gray20", linewidth = 0.5, alpha = 0.5) +
  labs(
    x = "Time Remaining in Game",
    y = "Home Team Margin",
    title = "Win Probability Throughout Regulation",
    subtitle = "Average home team win probability by score differential and time remaining"
  ) +
  theme_bw_article() +
  theme(panel.grid = element_blank())
ggsave("plots/wp_heatmap_full.png", p_heat, width = 12, height = 7, dpi = 300)

p_brier <- df |>
  semi_join(filter(split_games, split == "test"), by = "game_id") |>
  filter(period_number <= 4) |>
  summarise(brier = mean((wp - home_win)^2), .by = period_number) |>
  ggplot(aes(factor(period_number), brier)) +
  geom_col(fill = "#2c7fb8", width = 0.7) +
  geom_text(aes(label = sprintf("%.4f", brier)), vjust = -0.5, size = 4, fontface = "bold") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1)), limits = c(0, NA)) +
  labs(
    x = "Quarter",
    y = "Brier Score",
    title = "Model Calibration by Quarter",
    subtitle = "Held-out test games | Lower scores indicate better calibration"
  ) +
  theme_bw_article() +
  theme(panel.grid.major.x = element_blank())
ggsave("plots/brier_by_quarter.png", p_brier, width = 8, height = 6, dpi = 300)
rm(df); invisible(gc())


#### how each shot type ends ####

outcome_labels <- c("Made" = "Made basket", "And-1" = "And-1", "Fouled (missed)" = "Fouled on a miss",
  "Missed: offensive rebound" = "Missed, offensive rebound",
  "Missed: defensive rebound" = "Missed, defensive rebound")
shot_cols <- c("2PT" = COL_2, "3PT" = COL_3)
shot_panel <- function(shot, two, three) {
  factor(if_else(shot == "2PT", two, three), levels = c(two, three))
}

tab <- read_csv("results/shot_outcomes.csv", show_col_types = FALSE) |>
  filter(outcome %in% names(outcome_labels)) |>
  mutate(
    label = factor(outcome_labels[outcome], levels = rev(outcome_labels)),
    col = shot_panel(shot, "Two-pointer", "Three-pointer")
  )

BAR_MAX <- 0.5
p_outcomes <- ggplot(tab, aes(y = label)) +
  geom_tile(aes(x = BAR_MAX / 2, width = BAR_MAX), height = 0.42, fill = "gray94") +
  geom_tile(aes(x = pct / 2, width = pct, fill = shot), height = 0.42) +
  geom_text(aes(x = BAR_MAX + 0.03, label = pct(pct)),
    hjust = 0, size = 4.6, fontface = "bold", color = INK) +
  geom_text(data = distinct(tab, col, total), aes(x = 0, y = 5.75,
    label = paste0(scales::comma(total), " attempts")), hjust = 0, size = 3.3, color = MUTED) +
  facet_wrap(~col) +
  scale_fill_manual(values = shot_cols, guide = "none") +
  scale_x_continuous(limits = c(0, BAR_MAX + 0.16), expand = c(0, 0)) +
  scale_y_discrete(expand = expansion(add = c(0.5, 0.9))) +
  coord_cartesian(clip = "off") +
  labs(
    title = "How Each Shot Type Ends",
    subtitle = "Share of field goal attempts by outcome, NBA 2016-2026 (regular season and playoffs)",
    x = NULL, y = NULL,
    caption = paste0("Attempts include missed shots that drew a shooting foul (not counted as FGA in the box score). ",
      "And-1 = made shot plus a foul.\nUnder 0.5% of attempts end in a miss with no rebound (e.g., end of period) and are not shown. ",
      "Checked against pbpstats.com. Data: hoopR play-by-play.")
  ) +
  theme_article() +
  theme(
    plot.title = element_text(face = "bold", size = 17, color = INK),
    strip.text = element_text(size = 13, face = "bold", color = INK, hjust = 0, margin = margin(b = 4)),
    axis.text.y = element_text(size = 11.5, color = INK, hjust = 0, margin = margin(r = 12)),
    axis.text.x = element_blank(),
    panel.spacing.x = unit(28, "pt")
  )
ggsave("plots/shot_outcome_table.png", p_outcomes, width = 10, height = 4.8, dpi = 300)


#### eWP decision tree: tied, 1:45 left, home ball ####

ex <- tibble(home_margin = 0L, end_game_seconds_remaining = 105L)
ex_owp <- outcome_wp(ens, ex, rates)
ex_before <- predict_wp(ens, mutate(ex, home_team_pos = 1L, home_team_spread = 0))
ex_cell <- semi_join(ewp_grid, ex, by = c("home_margin", "end_game_seconds_remaining"))

tree <- map_dfr(c("2PT", "3PT"), \(s) tibble(
  shot = s,
  outcome = OUTCOMES,
  wp = map_dbl(OUTCOMES, \(o) mean(ex_owp[[s]][[o]]))
)) |>
  left_join(select(rates$shot, shot, outcome, p), by = c("shot", "outcome")) |>
  mutate(
    contrib = p * wp,
    col = shot_panel(shot, "Shoot a two", "Shoot a three"),
    y = 6 - match(outcome, OUTCOMES),
    label = outcome_labels[outcome]
  )
totals <- tree |>
  summarise(p = sum(p), ewp = sum(contrib), .by = c(shot, col)) |>
  mutate(lab = "Expected win probability")
edge <- ex_cell$ewp3_net
agree <- if (edge < 0) 1 - ex_cell$share_models_3 else ex_cell$share_models_3

X_P <- 0.56; X_WP <- 0.76; X_C <- 0.98
header <- crossing(
  tibble(x = c(X_P, X_WP, X_C), lab = c("Chance", "Win prob.\nif it happens", "Chance ×\nwin prob.")),
  col = unique(tree$col)
)

p_tree <- ggplot() +
  geom_text(data = header, aes(x, 5.85, label = lab),
    hjust = 1, vjust = 0, size = 3.1, color = MUTED, lineheight = 0.95) +
  geom_rect(data = filter(tree, y %% 2 == 1), aes(xmin = -0.02, xmax = 1, ymin = y - 0.5, ymax = y + 0.5),
    fill = "gray96") +
  geom_text(data = tree, aes(0, y, label = label), hjust = 0, size = 3.9, color = INK) +
  geom_text(data = tree, aes(X_P, y, label = pct(p)), hjust = 1, size = 3.9, color = INK) +
  geom_text(data = tree, aes(X_WP, y, label = pct(wp)), hjust = 1, size = 3.9, color = INK) +
  geom_text(data = tree, aes(X_C, y, label = pct(contrib, 0.01)), hjust = 1, size = 3.9, color = INK) +
  geom_segment(data = totals, aes(x = -0.02, xend = 1, y = 0.45, yend = 0.45, color = shot),
    linewidth = 0.9) +
  geom_text(data = totals, aes(0, -0.05, label = lab), hjust = 0, size = 4.2, fontface = "bold", color = INK) +
  geom_text(data = totals, aes(X_P, -0.05, label = pct(p, 1)), hjust = 1, size = 3.9, color = MUTED) +
  geom_text(data = totals, aes(X_C, -0.05, label = pct(ewp), color = shot), hjust = 1,
    size = 5.2, fontface = "bold") +
  facet_wrap(~col) +
  scale_color_manual(values = shot_cols, guide = "none") +
  scale_x_continuous(limits = c(-0.02, 1), expand = c(0, 0)) +
  scale_y_continuous(limits = c(-0.5, 6.6), expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  labs(
    title = "Expected Win Probability: Tied, 1:45 Left, Home Team's Ball",
    subtitle = sprintf(
      "Before the shot: %s  |  A %s comes out %.1f points ahead, but only %.0f%% of the 20 models agree, so there is no clear edge",
      pct(ex_before), if (edge < 0) "two" else "three", 100 * abs(edge), 100 * agree),
    caption = paste0(
      "And-1 and fouled-miss rows include the free throws (", pct(rates$ft_pct), " FT%) and, after a missed last free throw, the rebound. ",
      "Pregame spread = 0.\nChances are rescaled to sum to 100% after dropping misses with no rebound (<0.5%). ",
      "Win probability: 20-model bagged neural net ensemble. Shot outcome rates: hoopR play-by-play 2016-2026, checked against pbpstats.com."),
    x = NULL, y = NULL
  ) +
  theme_article(theme_void) +
  theme(
    plot.title = element_text(face = "bold", size = 16, color = INK, margin = margin(b = 4)),
    plot.subtitle = element_text(size = 10, color = MUTED, margin = margin(b = 16)),
    plot.caption = element_text(size = 8.4, color = MUTED, hjust = 0, lineheight = 1.25, margin = margin(t = 14)),
    strip.text = element_text(size = 13.5, face = "bold", color = INK, hjust = 0, margin = margin(b = 8)),
    panel.spacing.x = unit(34, "pt"),
    plot.margin = margin(18, 24, 12, 18)
  )
ggsave("plots/ewp_example_table.png", p_tree, width = 12, height = 4.8, dpi = 300)


#### optimal shot by game situation ####

PLOT_SECS <- 180L
PLOT_MARGIN <- 10L

p_rec <- ewp_grid |>
  filter(end_game_seconds_remaining <= PLOT_SECS, abs(home_margin) <= PLOT_MARGIN, rec != "neutral") |>
  mutate(optimal_shot = if_else(rec == "3", "3-Point Shot", "2-Point Shot")) |>
  ggplot(aes(end_game_seconds_remaining, home_margin, fill = optimal_shot)) +
  geom_tile(color = "white", linewidth = 0.25) +
  scale_fill_manual(values = c("3-Point Shot" = COL_3, "2-Point Shot" = COL_2), name = "Optimal Shot") +
  scale_x_reverse(expand = c(0, 0), breaks = seq(0, PLOT_SECS, 15), limits = c(PLOT_SECS + 5, -5),
    labels = function(x) ifelse(x %% 30 == 0, clock_lab(x), "")) +
  scale_y_continuous(expand = c(0, 0), breaks = seq(-PLOT_MARGIN, PLOT_MARGIN, 1),
    limits = c(-PLOT_MARGIN - 0.5, PLOT_MARGIN + 0.5)) +
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.8, linetype = "dashed") +
  annotate("text", x = 105, y = -9.4, label = "Zone 1", size = 3.5, fontface = "bold", color = COL_3) +
  annotate("segment", x = 105, xend = 105, y = -9, yend = -7.6,
    arrow = arrow(length = unit(0.2, "cm"), type = "closed"), color = COL_3, linewidth = 0.8) +
  annotate("text", x = 40, y = 6.5, label = "Zone 2", size = 3.5, fontface = "bold", color = COL_2) +
  annotate("segment", x = 40, xend = 40, y = 6, yend = 3.6,
    arrow = arrow(length = unit(0.2, "cm"), type = "closed"), color = COL_2, linewidth = 0.8) +
  coord_cartesian(clip = "off") +
  labs(
    x = "Time Remaining (MM:SS)",
    y = "Home Team Margin",
    title = "Optimal Shot Selection by Game Situation",
    subtitle = "Ensemble eWPA > 1% and >= 90% of bootstrap models agree | Last 3 minutes, home margin within 10"
  ) +
  theme_bw_article() +
  theme(
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    panel.grid.major = element_line(color = "gray80", linewidth = 0.3),
    plot.margin = margin(5.5, 60, 5.5, 60, "pt")
  )
ggsave("plots/shot_type_recommendation.png", p_rec, width = 12, height = 7, dpi = 300)


#### largest edge at each margin ####

buzzer_lab <- function(s) if_else(s == 0, "buzzer", clock_lab(s))
margin_lab <- function(m) case_when(m < 0 ~ paste("Down", -m), m == 0 ~ "Tied", TRUE ~ paste("Up", m))

rec_margins <- ewp_grid$home_margin[ewp_grid$rec != "neutral" & abs(ewp_grid$home_margin) <= 10]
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
lim <- max(abs(c(peaks$ewp3_lo, peaks$ewp3_hi))) + 0.035

p_peak <- ggplot(rows, aes(y = margin)) +
  geom_vline(xintercept = 0, color = "gray60", linewidth = 0.5) +
  geom_col(data = has_edge, aes(x = ewp3_net, fill = shot), width = 0.62) +
  geom_errorbar(data = has_edge, aes(xmin = ewp3_lo, xmax = ewp3_hi),
    orientation = "y", width = 0.22, linewidth = 0.45, color = "gray25") +
  geom_text(data = has_edge,
    aes(x = if_else(ewp3_net > 0, ewp3_hi + 0.004, ewp3_lo - 0.004), label = label,
      hjust = if_else(ewp3_net > 0, 0, 1)),
    size = 3.4, color = INK) +
  geom_text(data = filter(rows, is.na(ewp3_net)), aes(x = 0, label = "no reliable edge"),
    size = 3.2, color = MUTED, fontface = "italic") +
  annotate("text", x = -lim + 0.002, y = length(margins) + 0.85, label = "← 2 is better",
    hjust = 0, size = 4, fontface = "bold", color = COL_2) +
  annotate("text", x = lim - 0.002, y = length(margins) + 0.85, label = "3 is better →",
    hjust = 1, size = 4, fontface = "bold", color = COL_3) +
  scale_fill_manual(values = c("2" = COL_2, "3" = COL_3), guide = "none") +
  scale_x_continuous(limits = c(-lim, lim), breaks = seq(-0.10, 0.10, 0.02),
    labels = function(v) paste0(abs(100 * v), "%")) +
  scale_y_discrete(drop = FALSE, expand = expansion(add = c(0.6, 1.3))) +
  coord_cartesian(clip = "off") +
  labs(
    title = "Where Shot Type Matters Most",
    subtitle = "Largest win probability gained by choosing the better shot, at each score margin (shooting team's view)",
    x = "Win probability added per shot vs. the other shot type",
    y = NULL,
    caption = paste0("Label: peak edge and the time remaining when it occurs. Whiskers: 90% interval across 20 bootstrap models.\n",
      "Only situations where the edge is > 1% and at least 90% of models agree. Neutral team strength (spread = 0).")
  ) +
  theme_article() +
  theme(
    plot.title = element_text(face = "bold", size = 17, color = INK),
    axis.text.y = element_text(color = INK, size = 11, face = "bold"),
    axis.text.x = element_text(color = MUTED, size = 9.5),
    axis.title.x = element_text(color = MUTED, size = 10, margin = margin(t = 8)),
    panel.grid.major.x = element_line(color = "gray92", linewidth = 0.4)
  )
ggsave("plots/ewp_peak_by_margin.png", p_peak, width = 10, height = 7, dpi = 300)


#### what teams actually shoot ####

#each fga from the shooting team's view, using the margin before the shot
shots <- pbp |>
  filter(period_number == 4, end_game_seconds_remaining <= 360,
    shooting_play, fta == 0, !is.na(team_id)) |>
  select(team_id, home_team_id, home_margin, scoring_play, score_value, fg3a,
    end_game_seconds_remaining) |>
  collect() |>
  mutate(
    home_shot = team_id == home_team_id,
    pts = if_else(scoring_play, score_value, 0L),
    pre_margin = home_margin - if_else(home_shot, pts, -pts),
    off_margin = as.integer(if_else(home_shot, pre_margin, -pre_margin)),
    secs = as.integer(round(end_game_seconds_remaining))
  ) |>
  inner_join(ewp_grid, by = c("off_margin" = "home_margin", "secs" = "end_game_seconds_remaining"))

by_edge <- shots |>
  mutate(edge_bin = cut(ewp3_net,
    breaks = c(-Inf, -0.03, -0.02, -0.01, 0.01, 0.02, 0.03, Inf),
    labels = c("2 by >3%", "2 by 2-3%", "2 by 1-2%", "within 1%",
      "3 by 1-2%", "3 by 2-3%", "3 by >3%"))) |>
  summarise(n_shots = n(), share_3 = mean(fg3a == 1), .by = edge_bin) |>
  arrange(edge_bin)
print(by_edge)

#usual rate = share of 3s when neither shot is clearly better
base_3 <- by_edge$share_3[by_edge$edge_bin == "within 1%"]
edge_plot <- by_edge |>
  filter(edge_bin != "within 1%") |>
  mutate(
    ideal = str_sub(as.character(edge_bin), 1, 1),
    share_ideal = if_else(ideal == "3", share_3, 1 - share_3),
    baseline = if_else(ideal == "3", base_3, 1 - base_3),
    xpos = c(1, 2, 3, 4.6, 5.6, 6.6),
    axis_lab = paste0(str_remove(as.character(edge_bin), "^[23] by "), "\n", scales::comma(n_shots), " shots")
  )
groups <- edge_plot |>
  summarise(x = mean(xpos), x_end = max(xpos), baseline = first(baseline), .by = ideal) |>
  mutate(header = paste("Model favors a", ideal), col = if_else(ideal == "2", COL_2, COL_3))

p_share <- ggplot(edge_plot) +
  geom_hline(yintercept = c(0.25, 0.5, 0.75), color = "gray92", linewidth = 0.4) +
  geom_col(aes(xpos, share_ideal, fill = ideal), width = 0.72) +
  geom_segment(aes(x = xpos - 0.36, xend = xpos + 0.36, y = baseline, yend = baseline),
    color = INK, linewidth = 0.55, linetype = "22") +
  geom_text(aes(xpos, share_ideal, label = pct(share_ideal, 1)),
    vjust = -0.6, size = 4.2, fontface = "bold", color = INK) +
  geom_text(data = groups, aes(x_end + 0.42, baseline, label = paste0("usual\n", pct(baseline, 1))),
    hjust = 0, size = 3.1, color = MUTED, lineheight = 0.9) +
  geom_text(data = groups, aes(x, 0.86, label = header, color = col), size = 4.3, fontface = "bold") +
  scale_color_identity() +
  scale_fill_manual(values = c("2" = COL_2, "3" = COL_3), guide = "none") +
  scale_x_continuous(breaks = edge_plot$xpos, labels = edge_plot$axis_lab,
    expand = expansion(add = c(0.5, 0.85))) +
  scale_y_continuous(labels = scales::percent_format(), limits = c(0, 0.9),
    breaks = c(0, 0.25, 0.5, 0.75), expand = c(0, 0)) +
  coord_cartesian(clip = "off") +
  labs(
    x = "Size of the model's edge (eWPA)",
    y = NULL,
    title = "How Often Teams Take the Shot the Model Prefers",
    subtitle = "Share of field goal attempts that were the preferred shot type  |  Q4, last 6 minutes",
    caption = "Dashed tick = how often teams take that shot type when neither is clearly better (edge within 1%)."
  ) +
  theme_article() +
  theme(
    plot.caption = element_text(size = 9, color = MUTED, hjust = 0, margin = margin(t = 10)),
    axis.text.x = element_text(size = 10, color = INK, lineheight = 1.1, margin = margin(t = 4)),
    axis.text.y = element_text(size = 9.5, color = MUTED),
    axis.title.x = element_text(size = 10, color = MUTED, margin = margin(t = 8)),
    axis.line.x = element_line(color = "gray60", linewidth = 0.4)
  )
ggsave("plots/share3_by_model_edge.png", p_share, width = 10, height = 6, dpi = 300)
