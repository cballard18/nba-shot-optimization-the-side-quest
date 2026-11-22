#every function the pipeline and article_analysis.R use, in one place
library(tidyverse)
library(arrow)
#data.table's first/last/between/transpose would mask dplyr and purrr
library(data.table, exclude = c("first", "last", "between", "transpose"))
library(nbasim)
library(keras3)
library(recipes)

#### chart style ####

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

outcome_labels <- c("Made" = "Made basket", "And-1" = "And-1", "Fouled (missed)" = "Fouled on a miss",
  "Missed: offensive rebound" = "Missed, offensive rebound",
  "Missed: defensive rebound" = "Missed, defensive rebound")
shot_cols <- c("2PT" = COL_2, "3PT" = COL_3)
shot_panel <- function(shot, two, three) {
  factor(if_else(shot == "2PT", two, three), levels = c(two, three))
}


#### win probability ensemble (keras) ####

load_wp_ensemble <- function(dir = "models/ensemble") {
  paths <- sort(list.files(dir, pattern = "^wp_b\\d+\\.keras$", full.names = TRUE))
  if (length(paths) == 0) stop("no models in ", dir, ", run 02_wp_model.R")
  list(recipe = readRDS("models/wp_recipe.rds"), models = lapply(paths, load_model))
}

#n x 20 matrix of win probabilities, one column per model
predict_wp_matrix <- function(ens, newdata, batch_size = 32768) {
  outcomes <- ens$recipe$var_info$variable[ens$recipe$var_info$role == "outcome"]
  x <- bake(ens$recipe, new_data = newdata) |>
    select(-any_of(outcomes)) |>
    as.matrix()
  vapply(ens$models, \(m) as.numeric(predict(m, x, batch_size = batch_size, verbose = 0)),
    numeric(nrow(x))) |>
    matrix(nrow = nrow(x))
}

#ensemble win probability
predict_wp <- function(ens, newdata, batch_size = 32768) {
  rowMeans(predict_wp_matrix(ens, newdata, batch_size))
}


#### eWP simulation (nbasim) ####


#expected win probability of a 2 vs a 3, simulated with nbasim (github: cballard18/nba-pbp-sim-general,
#`package` branch). used by 03_ewp.R and article_analysis.R.
#
#for each game state, nbasim forces the shot and plays out the rest of the possession: the shot's
#outcome (league odds: make, miss, and-1, shooting foul), free throws (league FT%), the rebound
#(league OREB rate), and anything after an offensive rebound (putback, kick-out, foul, turnover,
#timeout) from its xgboost models, with the clock run off by its duration model. once the ball
#changes hands, the end state is scored with each of the 20 nets in the WP ensemble.
#
#like nbasim's compare_actions(), the shot itself is not sampled: every branch (outcome x free
#throws x rebound) gets its own batch of sims, weighted by its exact probability. only the clock and
#what follows an offensive rebound stay random.

OUTCOMES <- c("Made", "And-1", "Fouled (missed)",
  "Missed: offensive rebound", "Missed: defensive rebound")
N_SIMS <- 5000L       #sims per cell and shot type, split across branches by probability
CHUNK_CELLS <- 400L   #cells simulated per call, to bound memory

#recommend a shot when its edge is > 1% and at least 90% of the models agree
EWP_THRESHOLD <- 0.01
AGREE_SHARE <- 0.90

nbasim_ns <- asNamespace("nbasim")

#a grid of (home_margin, end_game_seconds_remaining) cells as nbasim states. home_margin is the
#shooting team's (team 1's) margin and end_game_seconds_remaining the seconds left in the period.
#optional columns: period (default Q4) and start_type (default after a defensive rebound).
#nobody in the bonus, full timeouts
sim_states <- function(grid) {
  period <- grid$period %||% rep(4L, nrow(grid))
  start_type <- grid$start_type %||% rep("after_dreb", nrow(grid))
  rbindlist(pmap(list(grid$home_margin, grid$end_game_seconds_remaining, period, start_type),
    \(mg, t, per, st) game_state(period = per, secs_left = t, off_score = mg, def_score = 0,
      start_type = st)))
}

#every way a forced shot's segment can end, with its probability and its eWP chart category.
#with league odds these don't depend on the clock or score, so one table serves every cell
shot_branches <- function(shot) {
  b <- nbasim_ns$shot_branches(game_state(4, 100), shot, nbasim_models(), "league")
  b[, category := fcase(
    outcome %like% "_make$", "Made",
    outcome %like% "_and1$", "And-1",
    outcome %like% "^foul_shoot", "Fouled (missed)",
    oreb %in% TRUE, "Missed: offensive rebound",
    default = "Missed: defensive rebound")][]
}

#team 1's win probability from each of the 20 nets (n x 20). like nbasim's own nn_wp(): spread 0,
#averaged over team 1 at home and team 2 at home, since the sim has no home court
nn_wp_nets <- function(margin, game_secs, team1_ball, nn = nbasim_models()$wp) {
  n <- length(margin)
  X <- rbind(cbind(margin, 0, game_secs, as.numeric(team1_ball)),
    cbind(-margin, 0, game_secs, 1 - as.numeric(team1_ball)))
  #scale to [0, 1] with plain arithmetic: column-wise sweep() is the slow part at this size
  X <- (X - rep(nn$min, each = 2 * n)) / rep(nn$max - nn$min, each = 2 * n)
  X[] <- pmin(pmax(X, 0), 1)
  #matrix() keeps it n x 20 when n = 1 (vapply would return a vector)
  matrix(vapply(nn$nets, \(layers) {
    h <- X
    for (k in seq_along(layers)) {
      h <- h %*% layers[[k]]$W
      h <- h + rep(layers[[k]]$b, each = 2 * n)
      h <- if (k < length(layers)) pmax(h, 0) else 1 / (1 + exp(-h))
    }
    p <- as.numeric(h)
    (p[seq_len(n)] + 1 - p[n + seq_len(n)]) / 2
  }, numeric(n)), nrow = n)
}

#win probability after the possession, for each finished sim (n x 20): the result if the game is
#over, otherwise the nets on the end state
end_state_wp <- function(g) {
  margin <- g$score[, 1] - g$score[, 2]
  wp <- nn_wp_nets(margin, nbasim_ns$game_secs_left(g$period, g$secs_left), g$off == 1)
  over <- g$over %in% TRUE
  wp[over, ] <- as.numeric(margin[over] > 0)
  wp
}

#plain description of one branch, e.g. "foul_shoot2, FTs 1/2, last missed, offensive rebound"
branch_label <- function(branch) {
  n_ft <- c(fg2_and1 = 1, fg3_and1 = 1, foul_shoot2 = 2, foul_shoot3 = 3)[branch$outcome]
  reb <- if (isTRUE(branch$oreb)) "offensive rebound" else "defensive rebound"
  if (is.na(n_ft)) {
    if (branch$outcome %like% "_miss$") paste0(branch$outcome, ", ", reb) else branch$outcome
  } else {
    made <- branch$ftm_lead + branch$last_made
    paste0(branch$outcome, ", FTs ", made, "/", n_ft,
      if (branch$last_made) "" else paste0(", last missed, ", reb))
  }
}

#mean end-of-possession wp (cells x 20) for one branch, n_b sims per cell
sim_branch <- function(states, branch, n_b) {
  fix <- as.list(branch[, .(ftm_lead, last_made, oreb)])
  cells <- split(seq_len(nrow(states)), ceiling(seq_len(nrow(states)) / CHUNK_CELLS))
  do.call(rbind, lapply(cells, \(i) {
    g <- simulate_games(games_from_states(states[i], n_b), until = "possession",
      action = branch$outcome, odds = "league", fix = fix)
    rowsum(end_state_wp(g), rep(seq_along(i), each = n_b)) / n_b
  }))
}

#simulate a 2 and a 3 from every cell of grid. returns, for each shot, the branch table and a
#list of cells x 20 matrices of end-of-possession wp, one per branch
simulate_shots <- function(grid, n = N_SIMS) {
  states <- sim_states(grid)
  map(c("2PT" = "fg2a", "3PT" = "fg3a"), \(shot) {
    b <- shot_branches(shot)
    wp <- map(seq_len(nrow(b)), \(k) {
      n_b <- max(1L, round(n * b$p[k]))
      message(sprintf("%s branch %d/%d: %s (%.2f%%, %s %s per cell)", shot, k, nrow(b),
        branch_label(b[k]), 100 * b$p[k], format(n_b, big.mark = ","), if (n_b == 1) "sim" else "sims"))
      sim_branch(states, b[k], n_b)
    })
    list(branches = b, wp = wp)
  })
}

#summary of a cells x 20 edge matrix (3PT minus 2PT): mean, 90% interval across nets, share of
#nets favoring the 3, and the recommendation
classify_edge <- function(edge) {
  tibble(
    ewp3_net = rowMeans(edge),
    ewp3_lo = apply(edge, 1, quantile, probs = 0.05),
    ewp3_hi = apply(edge, 1, quantile, probs = 0.95),
    share_models_3 = rowMeans(edge > 0)
  ) |>
    mutate(rec = case_when(
      ewp3_net > EWP_THRESHOLD & share_models_3 >= AGREE_SHARE ~ "3",
      ewp3_net < -EWP_THRESHOLD & share_models_3 <= 1 - AGREE_SHARE ~ "2",
      TRUE ~ "neutral"
    ))
}

#expected win probability of a shot (cells x 20): branch probability x branch wp, summed
ewp <- function(sims, shot_type) {
  s <- sims[[shot_type]]
  reduce(map2(s$branches$p, s$wp, `*`), `+`)
}

#chance and wp (cells x 20) of each eWP chart outcome, for the decision tree
outcome_wp <- function(sims, shot_type) {
  s <- sims[[shot_type]]
  map(set_names(OUTCOMES), \(o) {
    k <- which(s$branches$category == o)
    p <- sum(s$branches$p[k])
    list(p = p, wp = reduce(map(k, \(i) s$branches$p[i] * s$wp[[i]]), `+`) / p)
  })
}


#### eWP decision tree chart ####

#eWP decision tree for one game situation: the chance of each outcome of a 2 and a 3, the win
#probability once the rest of the possession plays out (simulated with nbasim), and the total.
#
#  secs_left    seconds left in the period
#  margin       the shooting team's margin (team with the ball): -4 = down 4, 0 = tied
#  period       1-4, or 5+ for overtime
#  start_type   how the possession began (nbasim START_TYPES): "after_dreb", "after_make",
#               "after_turnover", "after_oreb", "sideout", "period_start". changes how much clock
#               the shot takes, not its odds
#  n            sims per shot type
#  file         if given, the chart is saved there
#
#returns a list: plot, the outcome table, and the summary (edge, agreement, rec). printing it
#(e.g. calling ewp_table() at the console) draws the chart; use $table / $summary for the numbers.
#example: ewp_table(secs_left = 24, margin = -3)
ewp_table <- function(secs_left, margin, period = 4, start_type = "after_dreb", n = N_SIMS,
                      file = NULL) {
  max_secs <- nbasim_ns$period_length(period)
  if (secs_left < 0 || secs_left > max_secs)
    stop(sprintf("secs_left must be between 0 and %d in period %d", max_secs, period), call. = FALSE)
  if (!start_type %in% nbasim_ns$START_TYPES)
    stop("start_type must be one of: ", paste(nbasim_ns$START_TYPES, collapse = ", "), call. = FALSE)

  #the shooting team is team 1 in nbasim; only the margin matters to the models
  state <- tibble(home_margin = margin, end_game_seconds_remaining = secs_left,
    period = period, start_type = start_type)
  sims <- simulate_shots(state, n = n)
  before <- win_prob(sim_states(state))
  edge <- ewp(sims, "3PT") - ewp(sims, "2PT")  #1 x 20, one per WP net
  summary <- classify_edge(edge)

  #chance of each outcome, and the average win probability once the possession ends
  tree <- map_dfr(c("2PT", "3PT"), \(s) {
    o <- outcome_wp(sims, s)
    tibble(shot = s, outcome = OUTCOMES, p = map_dbl(o, "p"), wp = map_dbl(o, \(x) mean(x$wp)))
  }) |>
    mutate(
      contrib = p * wp,
      col = shot_panel(shot, "Shoot a two", "Shoot a three"),
      y = 6 - match(outcome, OUTCOMES),
      label = outcome_labels[outcome]
    )
  totals <- tree |>
    summarise(p = sum(p), ewp = sum(contrib), .by = c(shot, col)) |>
    mutate(lab = "Expected win probability")

  e <- summary$ewp3_net
  agree <- if (e < 0) 1 - summary$share_models_3 else summary$share_models_3
  lead <- if (abs(e) < 0.0005) "A two and a three come out even" else
    sprintf("A %s comes out %.1f points ahead", if (e < 0) "two" else "three", 100 * abs(e))
  verdict <- case_when(
    summary$rec != "neutral" ~ sprintf("and %.0f%% of the 20 models agree", 100 * agree),
    abs(e) <= EWP_THRESHOLD ~ "under the 1-point bar, so there is no clear edge",
    TRUE ~ sprintf("but only %.0f%% of the 20 models agree, so there is no clear edge", 100 * agree)
  )

  situation <- case_when(margin == 0 ~ "Tied", margin > 0 ~ paste("Up", margin),
    TRUE ~ paste("Down", -margin))
  when <- paste0(clock_lab(secs_left), " Left",
    case_when(period == 4 ~ "", period <= 3 ~ paste0(" in Q", period),
      period == 5 ~ " in OT", TRUE ~ paste0(" in ", period - 4, "OT")))

  X_P <- 0.56; X_WP <- 0.76; X_C <- 0.98
  header <- crossing(
    tibble(x = c(X_P, X_WP, X_C), lab = c("Chance", "Win prob.\nif it happens", "Chance ×\nwin prob.")),
    col = unique(tree$col)
  )

  p <- ggplot() +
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
    geom_text(data = totals, aes(X_C, -0.05, label = pct(ewp)), color = INK, hjust = 1,
      size = 5.2, fontface = "bold") +
    facet_wrap(~col) +
    scale_color_manual(values = shot_cols, guide = "none") +
    scale_x_continuous(limits = c(-0.02, 1), expand = c(0, 0)) +
    scale_y_continuous(limits = c(-0.5, 6.6), expand = c(0, 0)) +
    coord_cartesian(clip = "off") +
    labs(
      title = sprintf("Expected Win Probability: %s, %s, Shooting Team's Ball", situation, when),
      subtitle = sprintf("Margin from the shooting team's view  |  Before the shot: %s  |  %s, %s",
        pct(before), lead, verdict),
      caption = paste0(
        "Win prob. if it happens: average after the rest of the possession, simulated with nbasim (free throws at ",
        pct(nbasim_models()$ft_pct), " FT%, rebounds, and what follows an offensive rebound).\n",
        "League-average shot outcome odds. Win probability: 20-model bagged neural net ensemble, no home court. ",
        "Data: hoopR / nbadatar play-by-play 2016-2026."),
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
  if (!is.null(file)) ggsave(file, p, width = 12, height = 4.8, dpi = 300)
  structure(list(plot = p, table = select(tree, shot, outcome, p, wp, contrib), summary = summary),
    class = "ewp_table")
}

#draw the chart when the result is printed
print.ewp_table <- function(x, ...) {
  print(x$plot)
  invisible(x)
}


#### outcome path chart ####

#what happens after a forced shot, as a tree: how the shot ends (same five outcomes as ewp_table),
#then the next event (the free throws, or the second chance after an offensive rebound). each node
#shows its chance and the shooting team's average win probability once the possession ends.
#paths come from nbasim's sim_paths().
#
#  secs_left  seconds left in the period
#  margin     the shooting team's margin: -4 = down 4
#  shot       "fg2a" or "fg3a"
#  period     1-4, or 5+ for overtime
#  n          sims (the shot's own outcome is weighted exactly; what follows is sampled)
#  seed       for reproducible numbers
#  file       if given, the chart is saved there
#
#returns a list: plot and the node table. printing it draws the chart.
#example: outcome_path_chart(secs_left = 40, margin = -4)
outcome_path_chart <- function(secs_left, margin, shot = "fg2a", period = 4, n = 50000, seed = 2026,
                               file = NULL) {
  state <- tibble(home_margin = margin, end_game_seconds_remaining = secs_left, period = period,
    start_type = "after_dreb")
  set.seed(seed)
  paths <- as_tibble(sim_paths(sim_states(state), action = shot, n = n))
  before <- win_prob(sim_states(state))

  second_chance <- function(seg) {
    ev <- str_match(seg, "^T1 (\\S+)")[, 2]
    case_when(
      ev %in% c("fg2_make", "fg2_and1") ~ "Made two",
      ev %in% c("fg3_make", "fg3_and1") ~ "Made three",
      str_detect(ev, "_miss$") ~ "Missed shot",
      str_detect(ev, "^foul_shoot") ~ "Fouled on a shot",
      ev == "foul_nonshoot" ~ "Fouled, no shot",
      ev == "turnover" ~ "Turnover",
      TRUE ~ "Clock runs out"
    )
  }
  #first segment (the forced shot, its free throws and rebound) and the one after it
  paths <- paths |>
    mutate(
      seg1 = str_split_i(path, " > ", 1),
      seg2 = str_split_i(path, " > ", 2),
      outcome = case_when(
        str_detect(seg1, "_make$") ~ "Made",
        str_detect(seg1, "_and1") ~ "And-1",
        str_detect(seg1, "foul_shoot") ~ "Fouled (missed)",
        str_detect(seg1, "OREB$") ~ "Missed: offensive rebound",
        TRUE ~ "Missed: defensive rebound"
      ),
      ft = str_match(seg1, "(\\d)/(\\d) FT"),
      next_event = case_when(
        outcome == "And-1" ~ if_else(ft[, 2] == "1", "Free throw made", "Free throw missed"),
        outcome == "Fouled (missed)" ~ sprintf("Made %s of %s free throws", ft[, 2], ft[, 3]),
        outcome == "Missed: offensive rebound" ~ second_chance(seg2)
      )
    )

  lvl1 <- paths |>
    summarise(p = sum(share), wp = weighted.mean(ewp1, share), .by = outcome) |>
    mutate(outcome = factor(outcome, levels = OUTCOMES)) |>
    arrange(outcome)
  lvl2 <- paths |>
    filter(!is.na(next_event)) |>
    summarise(p = sum(share), wp = weighted.mean(ewp1, share), .by = c(outcome, next_event)) |>
    #branches too rare to see (e.g. the clock running out after an offensive rebound)
    filter(p >= 0.001) |>
    mutate(outcome = factor(outcome, levels = OUTCOMES)) |>
    arrange(outcome, desc(p))

  #one row per leaf, top to bottom, with a gap between shot outcomes; a parent sits level with the
  #middle of its children
  GAP <- 0.6
  leaves <- bind_rows(lvl2, anti_join(lvl1, lvl2, by = "outcome")) |>
    arrange(outcome, desc(p)) |>
    mutate(y = -(row_number() + GAP * (as.integer(outcome) - 1)))
  lvl1 <- lvl1 |> left_join(summarise(leaves, y = mean(y), .by = outcome), by = "outcome")
  lvl2 <- lvl2 |> inner_join(select(leaves, outcome, next_event, y), by = c("outcome", "next_event"))
  y0 <- mean(range(lvl1$y))

  X0 <- 0; X1 <- 1; X1_END <- 1.86; X2 <- 2.06
  ELBOW1 <- 0.8; ELBOW2 <- 1.96
  col <- if (shot == "fg3a") COL_3 else COL_2
  node_lab <- function(name, p, wp) sprintf("%s\n%s of attempts  ·  win prob. after %s", name, pct(p), pct(wp))

  #elbow connectors, width by chance
  links1 <- bind_rows(
    transmute(lvl1, id = outcome, x = X0 + 0.62, y = y0, p),
    transmute(lvl1, id = outcome, x = ELBOW1, y = y0, p),
    transmute(lvl1, id = outcome, x = ELBOW1, y, p),
    transmute(lvl1, id = outcome, x = X1 - 0.03, y, p)
  )
  lvl2 <- lvl2 |> left_join(select(lvl1, outcome, y_parent = y), by = "outcome")
  links2 <- bind_rows(
    transmute(lvl2, id = paste(outcome, next_event), x = X1_END, y = y_parent, p),
    transmute(lvl2, id = paste(outcome, next_event), x = ELBOW2, y = y_parent, p),
    transmute(lvl2, id = paste(outcome, next_event), x = ELBOW2, y, p),
    transmute(lvl2, id = paste(outcome, next_event), x = X2 - 0.03, y, p)
  )
  #headers for the second column
  heads <- lvl2 |>
    summarise(y = max(y) + 0.62, .by = outcome) |>
    mutate(lab = case_when(outcome == "And-1" ~ "The free throw", outcome == "Fouled (missed)" ~ "The free throws",
      TRUE ~ "The second chance"))

  situation <- case_when(margin == 0 ~ "Tied", margin > 0 ~ paste("Up", margin), TRUE ~ paste("Down", -margin))
  shot_name <- if (shot == "fg3a") "a Three" else "a Two"
  ewp_after <- sum(paths$share * paths$ewp1)

  p <- ggplot() +
    #opaque tint, so overlapping trunks don't darken
    geom_path(data = links1, aes(x, y, group = id, linewidth = p), color = tint(col, 0.5), lineend = "round",
      linejoin = "round") +
    geom_path(data = links2, aes(x, y, group = id, linewidth = p), color = tint(col, 0.5), lineend = "round",
      linejoin = "round") +
    annotate("text", x = X0, y = y0, label = paste0("Shoot ", tolower(shot_name), "\nwin prob. now ", pct(before)),
      hjust = 0, size = 4.4, fontface = "bold", color = INK, lineheight = 1.1) +
    geom_text(data = lvl1, aes(X1, y, label = node_lab(outcome_labels[as.character(outcome)], p, wp)),
      hjust = 0, size = 3.7, color = INK, lineheight = 1.15) +
    geom_text(data = lvl2, aes(X2, y, label = node_lab(next_event, p, wp)),
      hjust = 0, size = 3.3, color = INK, lineheight = 1.1) +
    geom_text(data = heads, aes(X2, y, label = lab), hjust = 0, size = 3.1, fontface = "bold", color = MUTED) +
    scale_linewidth(range = c(0.4, 9), guide = "none") +
    scale_x_continuous(limits = c(0, 3.1), expand = c(0, 0)) +
    scale_y_continuous(expand = expansion(add = c(0.5, 0.8))) +
    coord_cartesian(clip = "off") +
    labs(
      title = sprintf("What Happens After %s: %s, %s Left", shot_name, situation, clock_lab(secs_left)),
      subtitle = sprintf("Margin from the shooting team's view  |  Win probability before the shot: %s  |  Expected win probability after the possession: %s",
        pct(before), pct(ewp_after)),
      caption = paste0(
        "Simulated with nbasim (", scales::comma(n), " sims): league-average shot odds, then free throws, rebounds and ",
        "what follows an offensive rebound from nbasim's models.\n",
        "Win prob. after: average once the other team gets the ball (or the result, if the game ends). ",
        "Line width = chance. Shares are of all attempts; branches under 0.1% not shown."),
      x = NULL, y = NULL
    ) +
    theme_article(theme_void) +
    theme(
      plot.title = element_text(face = "bold", size = 16, color = INK, margin = margin(b = 4)),
      plot.subtitle = element_text(size = 10, color = MUTED, margin = margin(b = 14)),
      plot.margin = margin(18, 24, 12, 18)
    )
  if (!is.null(file)) ggsave(file, p, width = 12, height = 8, dpi = 300)
  structure(list(plot = p, nodes = bind_rows(lvl1, select(lvl2, -y_parent))), class = "outcome_path")
}

print.outcome_path <- function(x, ...) {
  print(x$plot)
  invisible(x)
}


#### real shot mix lookup ####

#how often teams actually shoot a 3 vs a 2 at a given time and score, from the hoopR play-by-play.
#every field goal attempt (free throws excluded), with the shooting team's margin before the shot.
#
#  secs_left     seconds left in the period at the shot (vectors are fine: one row per lookup)
#  margin        shooting team's margin before the shot: -4 = down 4, 0 = tied
#  period        1-4, or 5+ for overtime
#  window        pool shots within +/- this many seconds of secs_left (one exact second is too
#                few shots)
#  margin_window pool margins within +/- this many points (default: exact margin)
#  seasons       optional vector of seasons to keep, e.g. 2022:2026
#
#returns one row per lookup: the window used, number of shots, share of 3s and 2s, and a 95%
#interval for the share of 3s.
#example: shot_mix(secs_left = 20, margin = -4)
#         shot_mix(secs_left = c(10, 30, 60), margin = -3, window = 10)
shot_mix <- function(secs_left, margin, period = 4, window = 5, margin_window = 0, seasons = NULL) {
  shots <- load_shots()
  if (!is.null(seasons)) shots <- filter(shots, season %in% seasons)
  pmap_dfr(list(secs_left, margin, period), \(t, m, per) {
    s <- filter(shots, period_number == per, abs(secs - t) <= window, abs(off_margin - m) <= margin_window)
    n <- nrow(s)
    n3 <- sum(s$fg3a)
    ci <- wilson(n3, n)
    tibble(
      period = per, secs_left = t, margin = m,
      secs_range = sprintf("%s-%s", clock_mmss(max(t - window, 0)), clock_mmss(t + window)),
      margin_range = if (margin_window == 0) as.character(m) else sprintf("%+d to %+d", m - margin_window, m + margin_window),
      n_shots = n, share_3 = n3 / n, share_2 = 1 - n3 / n, share_3_lo = ci[1], share_3_hi = ci[2]
    )
  }) |>
    mutate(across(c(share_3, share_2), \(x) if_else(n_shots == 0, NA_real_, x)))
}

clock_mmss <- function(s) sprintf("%d:%02d", s %/% 60, s %% 60)

#95% Wilson interval for a proportion
wilson <- function(k, n, z = 1.96) {
  if (n == 0) return(c(NA_real_, NA_real_))
  p <- k / n
  mid <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  half <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)
  c(mid - half, mid + half)
}

#every field goal attempt with the shooting team's pre-shot margin. read once per session (~2.5M
#shots), then cached
load_shots <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) {
      cache <<- open_dataset("data/clean_pbp.parquet") |>
        filter(shooting_play, fta == 0, !is.na(team_id)) |>
        select(season, period_number, end_quarter_seconds_remaining, team_id, home_team_id,
          home_margin, scoring_play, score_value, fg3a) |>
        collect() |>
        mutate(
          home_shot = team_id == home_team_id,
          pts = if_else(scoring_play, score_value, 0L),
          pre_margin = home_margin - if_else(home_shot, pts, -pts),
          off_margin = as.integer(if_else(home_shot, pre_margin, -pre_margin)),
          secs = as.integer(round(end_quarter_seconds_remaining))
        ) |>
        select(season, period_number, secs, off_margin, fg3a)
    }
    cache
  }
})


#### shot mix in the recommendation windows chart ####

#what teams actually shoot inside the windows from shot_type_recommendation.png: for each margin
#where the model makes a call, every real field goal attempt taken in those seconds, split into
#2s and 3s. the wrong-shot share is labeled; a dashed tick shows the same margin in the last
#3 minutes outside the window, to show whether teams adjust at all.
#example: zone_shot_chart(file = "figures/fig7_zone_shot_mix.png")

zone_shot_data <- function(grid = read_parquet("data/eWP3_results.parquet")) {
  grid <- filter(grid, end_game_seconds_remaining <= 180, abs(home_margin) <= 10)
  shots <- load_shots() |>
    filter(period_number == 4, secs <= 180, abs(off_margin) <= 10) |>
    inner_join(grid, by = c("off_margin" = "home_margin", "secs" = "end_game_seconds_remaining"))

  #each margin's zone and its main run of seconds (a few isolated seconds at the edges aside)
  zones <- grid |>
    filter(rec != "neutral") |>
    arrange(home_margin, desc(end_game_seconds_remaining)) |>
    mutate(run = cumsum(c(1, diff(-end_game_seconds_remaining) != 1)), .by = home_margin) |>
    summarise(from = max(end_game_seconds_remaining), to = min(end_game_seconds_remaining),
      n = n(), .by = c(home_margin, rec, run)) |>
    slice_max(n, n = 1, with_ties = FALSE, by = home_margin) |>
    select(off_margin = home_margin, zone = rec, from, to)

  inside <- shots |>
    filter(rec != "neutral") |>
    summarise(n_shots = n(), share_3 = mean(fg3a), .by = off_margin)
  outside <- shots |>
    filter(rec == "neutral") |>
    summarise(share_3_outside = mean(fg3a), .by = off_margin)

  zones |>
    inner_join(inside, by = "off_margin") |>
    left_join(outside, by = "off_margin") |>
    mutate(wrong = if_else(zone == "2", share_3, 1 - share_3))
}

zone_shot_chart <- function(file = NULL, grid = read_parquet("data/eWP3_results.parquet")) {
  d <- zone_shot_data(grid)
  margin_lab <- function(m) case_when(m < 0 ~ paste("Down", -m), m == 0 ~ "Tied", TRUE ~ paste("Up", m))
  window_lab <- function(from, to) if_else(to == 0, paste("last", clock_lab(from)),
    paste0(clock_lab(from), "-", clock_lab(to)))
  overall <- d |> summarise(wrong = weighted.mean(wrong, n_shots), n = sum(n_shots), .by = zone)
  wrong_2 <- overall$wrong[overall$zone == "2"]
  wrong_3 <- overall$wrong[overall$zone == "3"]

  d <- d |>
    arrange(desc(off_margin)) |>
    mutate(
      row = factor(margin_lab(off_margin), levels = rev(margin_lab(off_margin))),
      panel = factor(if_else(zone == "2", "Where the model says shoot a 2", "Where the model says shoot a 3"),
        levels = c("Where the model says shoot a 2", "Where the model says shoot a 3")),
      side = paste0(window_lab(from, to), "  ·  ", scales::comma(n_shots), " shots")
    )
  #3s from the left, 2s to the right, with a 2px-style white gap between them
  bars <- bind_rows(
    transmute(d, row, panel, shot = "3", xmin = 0, xmax = share_3, share = share_3, wrong = zone == "2"),
    transmute(d, row, panel, shot = "2", xmin = share_3, xmax = 1, share = 1 - share_3, wrong = zone == "3")
  ) |>
    mutate(
      label = paste0(pct(share, 1), if_else(shot == "3", " 3s", " 2s")),
      base = if_else(shot == "3", COL_3, COL_2),
      fill = if_else(wrong, base, map_chr(base, tint, amt = 0.62)),
      #white reads on the full blue; the orange (2.5:1) and both tints take dark ink
      ink = if_else(wrong & shot == "3", "white", INK)
    )

  p <- ggplot(bars) +
    geom_rect(aes(xmin = xmin, xmax = xmax, ymin = as.numeric(row) - 0.32, ymax = as.numeric(row) + 0.32,
      fill = fill), color = "white", linewidth = 0.8) +
    geom_text(aes(x = (xmin + xmax) / 2, y = as.numeric(row), label = label,
      fontface = if_else(wrong, "bold", "plain"), color = ink), size = 3.6) +
    geom_segment(data = d, aes(x = share_3_outside, xend = share_3_outside,
      y = as.numeric(row) - 0.42, yend = as.numeric(row) + 0.42),
      color = INK, linewidth = 0.6, linetype = "22") +
    geom_text(data = d, aes(x = 1.02, y = as.numeric(row), label = side),
      hjust = 0, size = 3.3, color = MUTED) +
    facet_grid(panel ~ ., scales = "free_y", space = "free_y") +
    scale_fill_identity() +
    scale_x_continuous(limits = c(0, 1.32), breaks = c(0, 0.25, 0.5, 0.75, 1),
      labels = scales::percent_format(), expand = c(0, 0)) +
    scale_y_continuous(breaks = seq_along(levels(d$row)), labels = levels(d$row),
      expand = expansion(add = 0.3)) +
    coord_cartesian(clip = "off") +
    labs(
      title = "What Teams Actually Shoot Where the Model Has a Preference",
      subtitle = sprintf(paste0("Where a 2 is better, %s of shots are 3s; where a 3 is better, %s are 2s",
        "  |  Darker segment = the shot the model advises against"), pct(wrong_2, 1), pct(wrong_3, 1)),
      x = "Share of field goal attempts", y = NULL,
      caption = paste0("Real Q4 field goal attempts (2016-2026) in the seconds and margins where the model recommends a shot ",
        "(adds more than 1% to win probability, 18 of 20 models agree).\nWindow: the main run of seconds for each margin. ",
        "Dashed tick = share of 3s at the same margin in the last 3 minutes outside the window. Data: hoopR play-by-play.")
    ) +
    theme_article() +
    theme(
      plot.title = element_text(face = "bold", size = 17, color = INK),
      strip.text.y = element_blank(),
      strip.placement = "outside",
      axis.text.y = element_text(color = INK, size = 11, face = "bold"),
      axis.text.x = element_text(color = MUTED, size = 9.5),
      axis.title.x = element_text(color = MUTED, size = 10, margin = margin(t = 8), hjust = 0.38),
      panel.spacing.y = unit(26, "pt"),
      plot.margin = margin(16, 20, 12, 16)
    )
  #panel headers above each group: ink text, with a swatch of the recommended shot
  heads <- d |>
    summarise(y = max(as.numeric(row)) + 0.62, .by = c(panel, zone)) |>
    mutate(col = if_else(zone == "2", COL_2, COL_3))
  p <- p + geom_point(data = heads, aes(x = 0.006, y = y, fill = col), shape = 22, size = 3.6, stroke = 0) +
    geom_text(data = heads, aes(x = 0.022, y = y, label = panel), hjust = 0, size = 4.2, fontface = "bold", color = INK) +
    scale_color_identity()
  if (!is.null(file)) ggsave(file, p, width = 11, height = 7.2, dpi = 300)
  p
}


#### single-game win probability chart ####

#single-game win probability chart (espn style)
#example: game_wp_chart(401859966, flip = TRUE)   #knicks at spurs, 2026 finals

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
    row <- filter(read_csv("data/team_colors.csv", show_col_types = FALSE), team_id == id)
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

#flip = TRUE puts the away team on top. saves to `file` and returns the plot (printing it draws
#the chart)
game_wp_chart <- function(game, flip = FALSE, file = sprintf("figures/game_wp_%s.png", game)) {
  g <- open_dataset("data/clean_pbp.parquet") |>
    filter(game_id == game) |>
    select(game_id, game_play_number, game_date, period_number, home_team_id, home_team_abbrev,
      away_team_id, away_team_abbrev, home_score, away_score, home_margin, home_team_spread,
      end_game_seconds_remaining, home_team_pos, home_win) |>
    collect() |>
    arrange(game_play_number) |>
    filter(!is.na(home_team_pos), period_number <= 4)
  g$wp <- predict_wp(load_wp_ensemble(), g)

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
  ggsave(file, p, width = 11, height = 5.5, dpi = 300)
  p
}
