# STSCI5954_Mood-Map-Project

Mapping Music to Mood: two interpretable axes for a 2D song mood map
(STSCI 5954 client project, The Group of Four).

## Layout

```
data/raw/spotify_songs.csv   client data (32,833 rows, 28,356 unique tracks)
data/processed/              cleaned data + frozen scaler (generated, not tracked)
R/functions.R                paths, feature list, shared helpers
R/clean_spotify.R            cleaning function (one argument per judgment call)
R/01_cleaning.qmd            data cleaning documentation
R/02_eda.qmd                 exploratory data analysis
R/mood_map_analysis.qmd      axes (PCA vs valence x energy), evaluation, place_song()
R/templates/                 original course documentation templates
output/figures, output/tables  generated figures and tables (not tracked)
```

## How to run

Open `Moodmap Project.Rproj` in RStudio, then render (or run) in order:

1. `R/01_cleaning.qmd` writes `data/processed/songs_unique.csv` and `scaler.rds`
2. `R/02_eda.qmd`
3. `R/mood_map_analysis.qmd` reads the processed data

Packages: tidyverse, patchwork, scales (uwot optional, for the UMAP reference plot).
