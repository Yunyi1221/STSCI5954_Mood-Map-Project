# functions.R -- shared setup and helpers for every Mood Map document.
# Each .qmd in R/ runs `source("functions.R")` in its setup chunk.

# ---- paths ---------------------------------------------------------------
# Project layout (Moodmap Project/):
#   data/raw/spotify_songs.csv   input (never modified)
#   data/processed/              cleaned, de-duplicated data
#   R/functions.R                this file (shared helpers)
#   R/clean_spotify.R            cleaning function (sourced below)
#   R/01_cleaning.qmd, R/02_eda.qmd, R/mood_map_analysis.qmd
#   output/figures/  output/tables/  output/ (map object, coordinates)



find_project_root <- function(start = getwd(),
                              marker = file.path("data", "raw", "spotify_songs.csv")) {
  dir <- normalizePath(start, winslash = "/")
  repeat {
    if (file.exists(file.path(dir, marker))) return(dir)
    parent <- dirname(dir)
    if (parent == dir) stop("Cannot find ", marker, " above ", start)
    dir <- parent
  }
}
proj_root     <- find_project_root()
data_path     <- file.path(proj_root, "data", "raw", "spotify_songs.csv")
processed_dir <- file.path(proj_root, "data", "processed")
out_dir       <- file.path(proj_root, "output")
fig_dir       <- file.path(out_dir, "figures")
tab_dir       <- file.path(out_dir, "tables")
for (d in c(processed_dir, out_dir, fig_dir, tab_dir)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# Helpers: save the current/given plot and a table to the output folders
save_fig <- function(name, plot = last_plot(), width = 8, height = 6) {
  ggsave(file.path(fig_dir, paste0(name, ".png")), plot,
         width = width, height = height, dpi = 300, bg = "white")
  plot
}
save_tab <- function(df, name) {
  write_csv(as.data.frame(df), file.path(tab_dir, paste0(name, ".csv")))
  df
}

audio_features <- c("danceability", "energy", "loudness", "speechiness",
                    "acousticness", "instrumentalness", "liveness",
                    "valence", "tempo", "duration_ms")

#optional: log1p() for heavily skewed features (speechiness,
#instrumentalness, liveness) before z-scoring.
prep_features <- function(df, features = audio_features) {
  as.matrix(df[, features])
}
fit_scaler <- function(X) {
  list(center = colMeans(X), scale = apply(X, 2, sd))
}
apply_scaler <- function(X, scaler) {
  sweep(sweep(X, 2, scaler$center, "-"), 2, scaler$scale, "/")
}

#cleaning function
source(file.path(proj_root, "R", "clean_spotify.R"))

#read the cleaned data written by 01_cleaning.qmd
load_clean_songs <- function() {
  path <- file.path(processed_dir, "songs_unique.csv")
  if (!file.exists(path)) stop("Run 01_cleaning.qmd first: ", path, " not found")
  readr::read_csv(path, show_col_types = FALSE) |>
    dplyr::mutate(playlist_genre = factor(playlist_genre))
}
