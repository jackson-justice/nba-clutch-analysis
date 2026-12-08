# Compare prior and posterior clutch effects for three returning players.
library(tidyverse)

# Show a positive estimate, an estimate near zero, and a negative estimate.
case_players <- c("Derrick White", "Shai Gilgeous-Alexander", "Desmond Bane")

selected_players <- results |>
  filter(player_name %in% case_players) |>
  arrange(match(player_name, case_players)) |>
  mutate(
    player_label = paste0(player_name, " (", clutch_fga, " clutch attempts)"),
    player_label = factor(player_label, levels = player_label)
  )

stopifnot(identical(selected_players$player_name, case_players))

# Use the same prior and fallback rule as fit_clutch_model().
draw_prior_efg <- function(player_id, is_clutch, n_draws) {
  prior_row <- inp$prior_df |>
    filter(player == player_id, clutch == is_clutch) |>
    select(all_of(prior_cols)) |>
    slice_head(n = 1)

  prior <- uniform
  if (nrow(prior_row) == 1 && !anyNA(prior_row)) {
    prior <- unlist(prior_row)
  }

  posterior_efg(beta_params(prior, zero), n_draws)$efg
}

set.seed(251)

plot_draws <- map2_dfr(
  selected_players$player,
  selected_players$player_label,
  function(player_id, player_label) {
    posterior_delta <- fit$player_draws[[as.character(player_id)]]
    n_draws <- length(posterior_delta)

    clutch_prior <- draw_prior_efg(player_id, TRUE, n_draws)
    nonclutch_prior <- draw_prior_efg(player_id, FALSE, n_draws)

    tibble(
      player_label = player_label,
      Prior = clutch_prior - nonclutch_prior,
      Posterior = posterior_delta
    ) |>
      pivot_longer(
        c(Prior, Posterior),
        names_to = "distribution",
        values_to = "delta"
      ) |>
      mutate(delta_pp = 100 * delta)
  }
)

prior_posterior_plot <- ggplot(
  plot_draws,
  aes(x = delta_pp, color = distribution, linetype = distribution)
) +
  geom_vline(xintercept = 0, color = "grey55", linewidth = 0.5) +
  geom_density(linewidth = 0.8) +
  geom_segment(
    data = selected_players,
    aes(x = 100 * ci_lower, xend = 100 * ci_upper, y = 0, yend = 0),
    inherit.aes = FALSE,
    color = "#315A7D",
    linewidth = 1.3
  ) +
  facet_wrap(vars(player_label), ncol = 1) +
  scale_color_manual(values = c(Prior = "#777777", Posterior = "#315A7D")) +
  scale_linetype_manual(values = c(Prior = "dashed", Posterior = "solid")) +
  labs(
    x = "Clutch eFG% minus non-clutch eFG% (percentage points)",
    y = "Density",
    color = NULL,
    linetype = NULL,
    caption = "Blue bars show 95% equal-tailed posterior credible intervals."
  ) +
  theme_minimal(base_size = 10) +
  theme(
    legend.position = "top",
    panel.grid.minor = element_blank()
  )

ggsave(
  file.path("figures", "prior_posterior_comparison.png"),
  prior_posterior_plot,
  width = 7, height = 6, dpi = 300, bg = "white"
)
