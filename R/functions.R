# functions.R -- shared setup and helpers for every Mood Map document.
# Each .qmd in R/ runs `source("functions.R")` in its setup chunk.

# paths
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

# Figure style: dark theme matching the presentation slides --------------
# Near-black background, Spotify-green titles/accents, white text,
# Montserrat (titles) + Lato (body) when installed, otherwise the default sans.
mm_col <- c(bg = "#121212", panel = "#181818", grid = "#2A2A2A",
            text = "#FFFFFF", subtext = "#B3B3B3", green = "#1DB954",
            neg = "#FF6B8B", muted = "#8C8C8C")
# Genre colours chosen to stay distinguishable on the dark background
mm_genre_pal <- c(edm = "#4CC9F0", latin = "#F9C74F", pop = "#1DB954",
                  `r&b` = "#F72585", rap = "#B388FF", rock = "#FF8C42")
# Sequential ramp for continuous values (low end still visible on dark bg)
mm_seq_pal <- c("#26456E", "#1F8A70", "#1DB954", "#C6F68D", "#FFF6A3")

# Custom fonts need the ragg device (install.packages("ragg")); without it
# everything falls back to the default sans font so the scripts still run.
has_ragg <- requireNamespace("ragg", quietly = TRUE)
if (has_ragg && isTRUE(getOption("knitr.in.progress"))) knitr::opts_chunk$set(dev = "ragg_png")
font_or_sans <- function(family) {
  ok <- has_ragg && requireNamespace("systemfonts", quietly = TRUE) &&
    family %in% systemfonts::system_fonts()$family
  if (ok) family else "sans"
}
mm_font_title <- font_or_sans("Montserrat")
mm_font_body  <- font_or_sans("Lato")

theme_moodmap_dark <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size, base_family = mm_font_body) +
    ggplot2::theme(
      plot.background   = ggplot2::element_rect(fill = mm_col[["bg"]], colour = NA),
      panel.background  = ggplot2::element_rect(fill = mm_col[["bg"]], colour = NA),
      panel.grid.major  = ggplot2::element_line(colour = mm_col[["grid"]], linewidth = 0.3),
      panel.grid.minor  = ggplot2::element_blank(),
      text              = ggplot2::element_text(colour = mm_col[["text"]]),
      axis.text         = ggplot2::element_text(colour = mm_col[["subtext"]]),
      axis.title        = ggplot2::element_text(colour = mm_col[["text"]]),
      plot.title        = ggplot2::element_text(family = mm_font_title, face = "bold",
                                                colour = mm_col[["green"]],
                                                size = ggplot2::rel(1.4),
                                                margin = ggplot2::margin(b = 8)),
      plot.subtitle     = ggplot2::element_text(colour = mm_col[["subtext"]]),
      plot.title.position = "plot",
      strip.text        = ggplot2::element_text(colour = mm_col[["text"]], face = "bold"),
      strip.background  = ggplot2::element_rect(fill = mm_col[["panel"]], colour = NA),
      legend.background = ggplot2::element_rect(fill = mm_col[["bg"]], colour = NA),
      legend.key        = ggplot2::element_rect(fill = mm_col[["bg"]], colour = NA),
      legend.text       = ggplot2::element_text(colour = mm_col[["text"]]),
      legend.title      = ggplot2::element_text(colour = mm_col[["text"]]),
      plot.margin       = ggplot2::margin(12, 14, 10, 12)
    )
}
ggplot2::theme_set(theme_moodmap_dark())
# default geom colours that stay visible on the dark background
ggplot2::update_geom_defaults("point", list(colour = mm_col[["green"]]))
ggplot2::update_geom_defaults("line",  list(colour = mm_col[["green"]]))
ggplot2::update_geom_defaults("col",   list(fill = mm_col[["green"]]))
ggplot2::update_geom_defaults("bar",   list(fill = mm_col[["green"]]))
ggplot2::update_geom_defaults("text",  list(colour = mm_col[["text"]]))
scale_colour_genre <- function(...) ggplot2::scale_colour_manual(values = mm_genre_pal, ...)
scale_colour_mm_seq <- function(...) ggplot2::scale_colour_gradientn(colours = mm_seq_pal, ...)
scale_fill_mm_seq   <- function(...) ggplot2::scale_fill_gradientn(colours = mm_seq_pal, ...)

# Helpers: save the current/given plot and a table to the output folders
save_fig <- function(name, plot = last_plot(), width = 8, height = 6) {
  dev <- if (has_ragg) ragg::agg_png else "png"
  ggsave(file.path(fig_dir, paste0(name, ".png")), plot,
         width = width, height = height, dpi = 300, bg = mm_col[["bg"]],
         device = dev)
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
