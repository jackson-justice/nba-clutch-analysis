library(tidyverse)
library(dplyr)
library(purrr)
 
 
# Credible Intervals
ci <- function(x, level = 0.95) {
  a <- (1 - level) / 2
  unname(quantile(x, c(a, 1 - a)))
}
 
hdi <- function(x, level = 0.95) {
  x <- sort(x); n <- length(x); k <- floor(level * n)
  w <- x[(k + 1):n] - x[1:(n - k)]
  i <- which.min(w)
  c(x[i], x[i + k])
}
 
# Uniform prior for every parameter (used if a player has no prior row)
uniform <- c(q3_a = 1, q3_b = 1, p2_a = 1, p2_b = 1, p3_a = 1, p3_b = 1)
prior_cols <- names(uniform)
 
zero <- c(fga2 = 0, fgm2 = 0, fga3 = 0, fgm3 = 0)
cols <- names(zero)
 
# Beta posterior parameters for one player-state
#   pri : named vector with q3_a, q3_b, p2_a, p2_b, p3_a, p3_b  (this state)
#   y   : named vector of current-season counts (fga2, fgm2, fga3, fgm3)
beta_params <- function(pri, y) {
  list(
    three_point_rate = c(pri[["q3_a"]] + y[["fga3"]],
                         pri[["q3_b"]] + y[["fga2"]]),
    percentage_2     = c(pri[["p2_a"]] + y[["fgm2"]],
                         pri[["p2_b"]] + (y[["fga2"]] - y[["fgm2"]])),
    percentage_3     = c(pri[["p3_a"]] + y[["fgm3"]],
                         pri[["p3_b"]] + (y[["fga3"]] - y[["fgm3"]]))
  )
}
 
# Posterior draws of eFG% and component draws
posterior_efg <- function(bp, n_draws) {
  three_point_rate <- rbeta(n_draws, bp$three_point_rate[1], bp$three_point_rate[2])
  percentage_2     <- rbeta(n_draws, bp$percentage_2[1],     bp$percentage_2[2])
  percentage_3     <- rbeta(n_draws, bp$percentage_3[1],     bp$percentage_3[2])
  list(efg = (1 - three_point_rate) * percentage_2 +
             three_point_rate * 1.5 * percentage_3,
       three_point_rate = three_point_rate,
       percentage_2 = percentage_2,
       percentage_3 = percentage_3)
}
 
# Model
 
#   prior_df : player, clutch (TRUE/FALSE), q3_a, q3_b, p2_a, p2_b, p3_a, p3_b
#   data_df  : player, clutch (TRUE/FALSE), fga2, fgm2, fga3, fgm3
fit_clutch_model <- function(prior_df, data_df,
                             n_draws = 10000, level = 0.95, rope = 0.02,
                             min_clutch_fga = 1, seed = 2027) {
  set.seed(seed)
 
  player_res <- map_dfr(unique(data_df$player), function(pl) {
 
    get_prior <- function(state) {
      d <- prior_df %>% filter(player == pl, clutch == state)
      if (nrow(d) && !anyNA(d[1, prior_cols])) unlist(d[1, prior_cols]) else uniform
    }
    get_y <- function(state) {
      d <- data_df %>% filter(player == pl, clutch == state)
      if (nrow(d)) unlist(d[1, cols]) else zero
    }
    y_c <- get_y(TRUE); y_nc <- get_y(FALSE)
 
    s_c  <- posterior_efg(beta_params(get_prior(TRUE),  y_c),  n_draws)
    s_nc <- posterior_efg(beta_params(get_prior(FALSE), y_nc), n_draws)
    dl   <- s_c$efg - s_nc$efg
 
    tibble(
      player = pl,
      clutch_fga = y_c[["fga2"]] + y_c[["fga3"]],
      nonclutch_fga = y_nc[["fga2"]] + y_nc[["fga3"]],
      efg_clutch = mean(s_c$efg), 
      efg_nonclutch = mean(s_nc$efg),
      delta_mean = mean(dl), 
      delta_median = median(dl),
      ci_lower = ci(dl, level)[1], 
      ci_upper = ci(dl, level)[2],
      hdi_lo = hdi(dl, level)[1], 
      hdi_hi = hdi(dl, level)[2],
      p_delta_neg = mean(dl < 0),
      p_in_rope   = mean(abs(dl) < rope),
      # component differences (clutch - non-clutch): where does any effect come from?
      d_3pa_rate_mean = mean(s_c$three_point_rate - s_nc$three_point_rate),
      d_2p_pct_mean   = mean(s_c$percentage_2 - s_nc$percentage_2),
      d_3p_pct_mean   = mean(s_c$percentage_3 - s_nc$percentage_3),
      draws = list(dl)
    )
  }) %>% filter(clutch_fga >= min_clutch_fga)
 
  # League-wide effect: clutch-attempt-weighted average of player deltas,
  # computed draw-by-draw so uncertainty carries through.
  w <- player_res$clutch_fga / sum(player_res$clutch_fga)
  league_draws <- Reduce(`+`, Map(`*`, player_res$draws, w))
 
  league <- tibble(
    delta_mean = mean(league_draws),
    ci_lower = ci(league_draws, level)[1], 
    ci_upper = ci(league_draws, level)[2],
    hdi_lo = hdi(league_draws, level)[1], 
    hdi_hi = hdi(league_draws, level)[2],
    p_delta_neg = mean(league_draws < 0),
    p_in_rope   = mean(abs(league_draws) < rope)
  )
 
  list(players = player_res %>% select(-draws),
       league = league,
       league_draws = league_draws,
       player_draws = setNames(player_res$draws, player_res$player))
}
 
# Adapter
col_map <- list(
  clutch    = c(fga3 = "clutch_3pt_n",       fgm3 = "clutch_3pt_makes",
                fga2 = "clutch_2pt_n",       fgm2 = "clutch_2pt_makes"),
  nonclutch = c(fga3 = "non_clutch_3pt_n",   fgm3 = "non_clutch_3pt_makes",
                fga2 = "non_clutch_2pt_n",   fgm2 = "non_clutch_2pt_makes")
)
 
# Pull one state's four count columns into a standard table
state_counts <- function(df, m, player_col) {
  needed  <- c(player_col, m)
  missing <- setdiff(needed, names(df))
  if (length(missing)) stop("Columns not found in data: ", paste(missing, collapse = ", "))
  tibble(player = df[[player_col]],
         fga2 = df[[m["fga2"]]], fgm2 = df[[m["fgm2"]]],
         fga3 = df[[m["fga3"]]], fgm3 = df[[m["fgm3"]]])
}
 
# Turn the wide player_priors table (one row per player) into one row per
# player per state with the six Beta parameters the model uses.
prior_params <- function(priors, player_col) {
  one_state <- function(state, is_clutch) {
    need <- paste0(state, c("_2pt_a", "_2pt_b", "_3pt_a", "_3pt_b", "_2pt_n", "_3pt_n"))
    missing <- setdiff(c(player_col, need), names(priors))
    if (length(missing)) stop("Columns not found in priors: ", paste(missing, collapse = ", "))
    tibble(player = priors[[player_col]],
           clutch = is_clutch,
           p2_a = priors[[paste0(state, "_2pt_a")]],
           p2_b = priors[[paste0(state, "_2pt_b")]],
           p3_a = priors[[paste0(state, "_3pt_a")]],
           p3_b = priors[[paste0(state, "_3pt_b")]],
           # three-point rate: last season's 3PA vs 2PA in this state, on a uniform base
           q3_a = 1 + priors[[paste0(state, "_3pt_n")]],
           q3_b = 1 + priors[[paste0(state, "_2pt_n")]])
  }
  bind_rows(one_state("clutch", TRUE), one_state("non_clutch", FALSE))
}
 
# cur    : current season, one row per player
# priors : player_priors (from player_priors.rds), one row per player
prep_inputs <- function(cur, priors, player_col = "athlete_id_1", map = col_map) {
  data_df <- bind_rows(
    state_counts(cur, map$clutch,    player_col) %>% mutate(clutch = TRUE),
    state_counts(cur, map$nonclutch, player_col) %>% mutate(clutch = FALSE)
  ) %>% select(player, clutch, fga2, fgm2, fga3, fgm3)
 
  list(prior_df = prior_params(priors, player_col), data_df = data_df)
}

cur_shots <- readRDS("data/processed/nba_shots_2026_classified.rds") |>
  filter(season == 2026L, !is.na(clutch), !is.na(made),
         points_attempted %in% c(2L, 3L)) |>
  group_by(athlete_id_1, clutch, points_attempted) |>
  summarize(makes = sum(made), n = n(), .groups = "drop")

cur_df <- cur_shots |>
  mutate(state = if_else(clutch, "clutch", "non_clutch"),
         shot_type = paste0(points_attempted, "pt")) |>
  pivot_wider(id_cols = athlete_id_1,
              names_from = c(state, shot_type),
              values_from = c(n, makes),
              values_fill = 0,
              names_glue = "{state}_{shot_type}_{.value}")

player_priors <- readRDS("data/processed/player_priors.rds")

inp <- prep_inputs(cur = cur_df, priors = player_priors)
fit <- fit_clutch_model(inp$prior_df, inp$data_df)
results <- fit$players |>
  left_join(player_priors |> select(athlete_id_1, player_name),
            by = c("player" = "athlete_id_1"))

fit$players   # one row per player
fit$league    # league-wide clutch effect
results |>
  select(player_name, player, clutch_fga, efg_clutch, efg_nonclutch,
         delta_mean, ci_lower, ci_upper, p_delta_neg) |>
  mutate(across(c(efg_clutch, efg_nonclutch, delta_mean, ci_lower, ci_upper, p_delta_neg),
                ~ round(.x, 3))) |>
  arrange(desc(clutch_fga)) |>
  print(n = 20)
print(results)

worst <- results |> 
  filter(clutch_fga >= 30) |> 
  arrange(delta_mean) |> 
  select(player_name, clutch_fga, delta_mean, ci_lower, ci_upper) |> 
  head(10)

best <- results |> 
  filter(clutch_fga >= 30) |> 
  arrange(desc(delta_mean)) |> 
  select(player_name, clutch_fga, delta_mean, ci_lower, ci_upper) |> 
  head(10)

print(worst)
print(best)
