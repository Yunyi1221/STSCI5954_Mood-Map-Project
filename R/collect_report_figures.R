# collect_report_figures.R -- copy the figures/tables chosen for the report
# into reports/figures and reports/tables with report-order file names.
# See notes/figures_tables_index.md for what each file shows and why it is used.
# Run after rendering 02_eda.qmd and 03_analysis.qmd:
#   source("R/collect_report_figures.R")   (from the project root or R/)
# Only copies files; output/ is left unchanged.

source(if (file.exists("functions.R")) "functions.R" else file.path("R", "functions.R"))

report_figures <- c(
  # main text
  "fig01_feature_correlation"   = "eda_correlation",
  "fig02_scree_parallel"        = "pca_scree_parallel",
  "fig03_axis_loadings"         = "axes_loadings",
  "fig04_mapA_vs_mapB"          = "map_A_vs_B",
  "fig05_mapA_by_feature"       = "map_A_by_feature",
  "fig06_coverage_rescaling"    = "eval_coverage_density",
  # appendix
  "figA1_feature_distributions" = "eda_distributions",
  "figA2_genre_balance"         = "eda_genre_balance",
  "figA3_features_by_genre"     = "eda_features_by_genre",
  "figA4_key_mode_effect_size"  = "eda_key_mode_effect_size",
  "figA5_mapA_by_genre"         = "map_A_by_genre",
  "figA6_mapA_overall"          = "map_A_overall",
  "figA7_umap_reference"        = "umap_reference"
)

report_tables <- c(
  # main text (tab01-04 are built from these sources; see the index)
  "tab01_axis_loadings"         = "loadings_pca_varimax",
  "tab01_variance"              = "pca_variance",
  "tab02_variance_explained"    = "eval_variance_explained",
  "tab03_stability_bootstrap"   = "eval_bootstrap_A",
  "tab03_stability_holdout"     = "eval_holdout",
  "tab03_stability_logo"        = "eval_leave_one_genre_out",
  "tab04_face_validity"         = "eval_face_validity_corners",
  # appendix
  "tabB1_feature_summary"       = "eda_summary",
  "tabB2_genre_raw_vs_clean"    = "eda_genre_raw_vs_clean",
  "tabB3_genre_means"           = "eda_genre_means",
  "tabB4_key_mode_r2"           = "eda_key_mode_r2",
  "tabB5_parallel_analysis"     = "pca_parallel_analysis",
  "tabB6_loadings_pca_vs_fa"    = "loadings_pca_vs_fa",
  "tabB8_coverage"              = "eval_coverage",
  "tabB11_scaler"               = "scaler"
)
# Tables B7, B9 and B10 are the full versions of tab01/tab03/tab04 sources.

copy_set <- function(map, from_dir, to_dir, ext) {
  dir.create(to_dir, recursive = TRUE, showWarnings = FALSE)
  src <- file.path(from_dir, paste0(map, ext))
  dst <- file.path(to_dir, paste0(names(map), ext))
  missing <- !file.exists(src)
  if (any(missing)) warning("not found (render the qmd first): ",
                            paste(basename(src[missing]), collapse = ", "))
  ok <- file.copy(src[!missing], dst[!missing], overwrite = TRUE)
  data.frame(report_name = basename(dst[!missing]), source = basename(src[!missing]),
             copied = ok)
}

report_dir <- file.path(proj_root, "reports")
copied <- rbind(
  copy_set(report_figures, fig_dir, file.path(report_dir, "figures"), ".png"),
  copy_set(report_tables,  tab_dir, file.path(report_dir, "tables"),  ".csv")
)
print(copied, row.names = FALSE)
