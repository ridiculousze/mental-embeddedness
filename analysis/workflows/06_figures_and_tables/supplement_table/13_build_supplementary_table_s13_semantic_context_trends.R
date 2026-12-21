# Export language-by-depth semantic-context trend estimates.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library("tidyverse", GROUNDHOG_DATE)
groundhog::show_startup()

INPUT_PATH <- file.path(
  "analysis", "results", "04_semantic_context", "01_cooperation_deception",
  "weighted_annual_semantic_context_trends.csv"
)
OUTPUT_DIR <- file.path(
  "analysis", "results", "06_figures_and_tables", "supplement_table",
  "11_semantic_context_trends"
)
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

semantic_context_trends <- read_csv(INPUT_PATH, show_col_types = FALSE)

write_csv(
  semantic_context_trends,
  file.path(OUTPUT_DIR, "supp_table_s13_semantic_context_trends.csv")
)

message("Supplementary Table S13 semantic-context trends complete.")
