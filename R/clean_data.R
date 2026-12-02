# Keep regular-season field goals and identify clutch attempts.

library(tidyverse)

# CHANGED: Include all four seasons.
seasons <- 2025L:2026L

raw_dir <- file.path("data", "raw")
processed_dir <- file.path("data", "processed")

dir.create(processed_dir, recursive = TRUE, showWarnings = FALSE)

clock_to_seconds <- function(x) {
  parts <- stringr::str_split_fixed(x, ":", 2)
  as.numeric(parts[, 1]) * 60 + as.numeric(parts[, 2])
}

# ADDED: Clean each season individually.
for (target_season in seasons) {

  # CHANGED: Dynamically generate file paths.
  pbp_path <- file.path(
    raw_dir, paste0("nba_pbp_", target_season, ".rds")
  )

  schedule_path <- file.path(
    raw_dir, paste0("nba_schedule_", target_season, ".rds")
  )

  if (!all(file.exists(c(pbp_path, schedule_path)))) {
    stop("Run R/acquire_data.R first.", call. = FALSE)
  }

  regular_games <- readRDS(schedule_path) |>
    filter(
      season == target_season,
      season_type == 2,
      type_abbreviation == "STD",
      status_type_completed %in% TRUE
    ) |>
    transmute(game_id = as.numeric(game_id)) |>
    distinct()

  shots <- readRDS(pbp_path) |>
    semi_join(regular_games, by = "game_id") |>
    filter(
      season == target_season,
      season_type == 2,
      shooting_play %in% TRUE,
      points_attempted %in% c(2, 3)
    ) |>
    arrange(game_id, game_play_number) |>
    mutate(
      made = scoring_play %in% TRUE,
      clock_seconds = clock_to_seconds(clock_display_value),
      pre_home_score = home_score - if_else(
        made & team_id == home_team_id, score_value, 0
      ),
      pre_away_score = away_score - if_else(
        made & team_id == away_team_id, score_value, 0
      ),
      pre_shot_margin = abs(pre_home_score - pre_away_score),
      clutch = period_number >= 4 &
        clock_seconds <= 300 &
        pre_shot_margin <= 5
    )

  # CHANGED: Dynamically generate output filename.
  output <- file.path(
    processed_dir,
    paste0("nba_shots_", target_season, "_classified.rds")
  )

  saveRDS(shots, output, compress = "xz")

  message("Saved ", nrow(shots),
          " field-goal attempts to ", output, ".")

  # ADDED: Free memory before processing the next season.
  rm(shots, regular_games)
  gc()
}