
library(tidyverse)
library(dplyr)


## get df with start and end year to calculate experience
all_players <- hoopR::nba_player_dict(season = "2025-26")


## clutch players from analysis
clutch_players <- read.csv("data/processed/player_shooting_summary.csv")


## dataframe to connect espn and nba player ids since they are different
player_crosswalk <- hoopR::load_nba_player_crosswalk(
  seasons = 2026
)


## Add nba_player_ids
clutch_players <- clutch_players |>
  left_join(
    player_crosswalk |>
      transmute(
        espn_athlete_id = as.integer(espn_athlete_id),
        nba_player_id = as.integer(nba_player_id)
      ),
    by = c("athlete_id_1" = "espn_athlete_id")
  )


## Add first and last seasons to calculate experience
clutch_players <- clutch_players |>
  left_join(
    all_players |> 
      transmute(
        nba_player_id = as.integer(player_id),
        from_year = as.integer(from_year),
        to_year = as.integer(to_year)
      ),
    by = "nba_player_id"
  ) |> distinct()


## calculate experience
clutch_players <- clutch_players |>
  mutate(experience = as.integer(2026 - from_year))


## create new df for priors
player_priors <- clutch_players |>
  select(athlete_id_1, nba_player_id, player_name, experience)


## get historical shooting data from the previous season
historical_season <- 2025L


## verify player ids and experience
stopifnot(
  !anyDuplicated(player_priors$athlete_id_1),
  !anyNA(player_priors$athlete_id_1),
  !anyNA(player_priors$experience),
  all(player_priors$experience >= 1L)
)


## accumulate historical shooting statistics
historical_shooting <- readRDS(file.path(
  "data", "processed",
  paste0("nba_shots_", historical_season, "_classified.rds")
)) |>
  filter(
    season == historical_season,
    !is.na(clutch),
    !is.na(made),
    points_attempted %in% c(2L, 3L)
  ) |>
  inner_join(
    player_priors |>
      filter(experience > 1L) |>
      select(athlete_id_1, player_name),
    by = "athlete_id_1"
  ) |>
  group_by(player_name, athlete_id_1, clutch, points_attempted) |>
  summarize(
    makes = sum(made),
    n = n(),
    .groups = "drop"
  )


## ensure all four shooting categories are included for each player
player_history <- expand_grid(
  player_priors |>
    select(player_name, athlete_id_1),
  clutch = c(TRUE, FALSE),
  points_attempted = c(2L, 3L)
) |>
  left_join(
    historical_shooting |>
      select(-player_name),
    by = c("athlete_id_1", "clutch", "points_attempted")
  ) |>
  mutate(
    makes = coalesce(makes, 0L),
    n = coalesce(n, 0L),
    mean = if_else(n > 0, makes / n, NA_real_),
    variance = if_else(
      n > 1,
      mean * (1 - mean) / n,
      NA_real_
    )
  )


## add historical shooting statistics to player priors
player_priors <- player_priors |>
  left_join(
    player_history |>
      select(-player_name),
    by = "athlete_id_1"
  )


## function to calculate alpha and beta using method of moments
get.beta.ab <- function(mu, sigma) {

  ## assign uniform prior for missing or extreme means
  if (is.na(mu) || mu == 0 || mu == 1) {
    return(c(a = 1, b = 1))
  }

  s2 <- sigma^2

  a <- mu * (mu * (1 - mu) / s2 - 1)
  b <- (1 - mu) * (mu * (1 - mu) / s2 - 1)

  if (!is.finite(a) || a <= 0 || !is.finite(b) || b <= 0) {
    stop("New choice for mu and sigma required")
  }

  return(c(a = a, b = b))
}


## calculate alpha and beta priors for each shooting category
player_priors <- player_priors |>
  rowwise() |>
  mutate(
    parameters = list(get.beta.ab(mean, sqrt(variance)))
  ) |>
  ungroup() |>
  unnest_wider(parameters)


## pivot player priors to one row per player
player_priors <- player_priors |>
  mutate(
    situation = if_else(clutch, "clutch", "non_clutch"),
    shot_type = paste0(points_attempted, "pt")
  ) |>
  pivot_wider(
    id_cols = c(athlete_id_1, nba_player_id, player_name, experience),
    names_from = c(situation, shot_type),
    values_from = c(makes, n, mean, variance, a, b),
    names_glue = "{situation}_{shot_type}_{.value}"
  )


## save player priors to processed data
output <- file.path("data", "processed", "player_priors.rds")

dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)

saveRDS(player_priors, output, compress = "gzip")

message("Saved ", nrow(player_priors), " player priors to ", output, ".")
