
clean_spotify <- function(data_orig,
                          audio_features   = c("danceability", "energy", "loudness",
                                               "speechiness", "acousticness",
                                               "instrumentalness", "liveness",
                                               "valence", "tempo", "duration_ms"),
                          min_duration_ms  = 30000,
                          max_duration_ms  = 600000,
                          winsorize_probs  = NULL,   # e.g. c(0.005, 0.995)
                          drop_missing_features = TRUE) {
  # 1. Genre information across all playlists a track appears in
  genre_info <- data_orig |>
    dplyr::group_by(track_id) |>
    dplyr::summarise(
      n_playlists = dplyr::n(),
      n_genres    = dplyr::n_distinct(playlist_genre),
      genres      = paste(sort(unique(playlist_genre)), collapse = "/"),
      modal_genre = names(which.max(table(playlist_genre))),
      .groups = "drop"
    )

  # 2. One row per track_id (audio features are identical across duplicates)
  data_clean <- data_orig |>
    dplyr::distinct(track_id, .keep_all = TRUE) |>
    dplyr::left_join(genre_info, by = "track_id")

  # Multi-genre tracks get the genre they appear under most often
  # `genres` keeps the full list.
  data_clean <- data_clean |> dplyr::mutate(playlist_genre = modal_genre)

  # 3. Types: release year from the (mixed-precision) release date; factors
  data_clean <- data_clean |>
    dplyr::mutate(
      release_year   = as.integer(substr(track_album_release_date, 1, 4)),
      playlist_genre = factor(playlist_genre),
      mode           = factor(mode, levels = c(0, 1), labels = c("minor", "major")),
      key            = factor(key)
    ) |>
    dplyr::select(-modal_genre)

  # 4. Missing audio features
  if (drop_missing_features) {
    data_clean <- data_clean |>
      dplyr::filter(dplyr::if_all(dplyr::all_of(audio_features), ~ !is.na(.x)))
  }

  # 5. Suspicious values: flagged (kept), excluded later from fitting the map
  data_clean <- data_clean |>
    dplyr::mutate(flag_outlier = tempo == 0 |
                    duration_ms < min_duration_ms |
                    duration_ms > max_duration_ms |
                    is.na(release_year))

  # 6. Optional winsorizing of the audio features
  if (!is.null(winsorize_probs)) {
    data_clean <- data_clean |>
      dplyr::mutate(dplyr::across(dplyr::all_of(audio_features), function(v) {
        q <- stats::quantile(v, winsorize_probs, na.rm = TRUE)
        pmin(pmax(v, q[1]), q[2])
      }))
  }

  data_clean
}
