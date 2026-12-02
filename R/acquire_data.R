# Download and cache NBA data from 2022-23 through 2025-26

if (!requireNamespace("hoopR", quietly = TRUE)) {
  stop("Install hoopR before running this script.", call. = FALSE)
}

seasons <- 2025L:2026L
raw_dir <- file.path("data", "raw")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

load_cached <- function(filename, download) {
  path <- file.path(raw_dir, filename)

  if (file.exists(path)) {
    message("Using cached file: ", path)
    return(readRDS(path))
  }

  data <- download()
  saveRDS(data, path, compress = "gzip")
  message("Saved: ", path)
  data
}

## Download and cache each season individually
for (season in seasons) {

  nba_pbp <- load_cached(
    paste0("nba_pbp_", season, ".rds"),
    function() hoopR::load_nba_pbp(seasons = season)
  )

  nba_schedule <- load_cached(
    paste0("nba_schedule_", season, ".rds"),
    function() hoopR::load_nba_schedule(seasons = season)
  )

  ## Free memory before bownloading the next season
  rm(nba_pbp, nba_schedule)
  gc()
}

message("Raw data are ready in ", raw_dir, ".")
