# Summarize differences between narrative orientations with and without year adjustment.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library("tidyverse", GROUNDHOG_DATE)
groundhog::show_startup()

GENRE_TABLE_DIR <- file.path(
  "analysis", "results", "01_measure_validation", "04_genre_validation"
)
YEAR_ADJUSTED_PATH <- file.path(
  "analysis", "results", "06_figures_and_tables", "supplement_figure",
  "05_genre_year_adjustment", "source_data",
  "supp_figure_s05_model_coefficients.csv"
)
OUTPUT_DIR <- file.path(
  "analysis", "results", "06_figures_and_tables", "supplement_table",
  "06_genre_validation"
)
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

genre_validation_coefficients <- read_csv(
  file.path(GENRE_TABLE_DIR, "genre_validation_coefficients.csv"),
  show_col_types = FALSE
)
year_adjusted_coefficients <- read_csv(
  YEAR_ADJUSTED_PATH,
  show_col_types = FALSE
)

write_csv(
  genre_validation_coefficients,
  file.path(OUTPUT_DIR, "genre_validation_coefficients.csv")
)
write_csv(
  year_adjusted_coefficients,
  file.path(OUTPUT_DIR, "supp_figure_s05_model_coefficients.csv")
)

message("Supplementary Table S6 genre-validation results complete.")
