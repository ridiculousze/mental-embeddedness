# Export the fixed effects from the fully adjusted historical models.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library("tidyverse", GROUNDHOG_DATE)
groundhog::show_startup()

INPUT_PATH <- file.path(
  "analysis", "results", "02_historical_change", "02_controlled_models",
  "controlled_fixed_effects.csv"
)
OUTPUT_DIR <- file.path(
  "analysis", "results", "06_figures_and_tables", "supplement_table",
  "08_adjusted_historical_models"
)
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

fixed_effects <- read_csv(INPUT_PATH, show_col_types = FALSE)

write_csv(
  fixed_effects,
  file.path(OUTPUT_DIR, "supp_table_s07_fixed_effects.csv")
)

message("Supplementary Table S7 adjusted-model results complete.")
