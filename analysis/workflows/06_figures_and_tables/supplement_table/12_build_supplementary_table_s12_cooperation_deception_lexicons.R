# Export the seed and reviewed cooperation-deception dictionaries.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library("tidyverse", GROUNDHOG_DATE)
groundhog::show_startup()

OUTPUT_DIR <- file.path(
  "analysis", "results", "06_figures_and_tables", "supplement_table",
  "10_cooperation_deception_lexicons"
)
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

seed_terms <- read_csv(
  file.path("data", "lexicons", "cooperation_deception_seed_terms.csv"),
  show_col_types = FALSE
)
final_terms <- read_csv(
  file.path("data", "lexicons", "cooperation_deception_final_terms.csv"),
  show_col_types = FALSE
)

write_csv(seed_terms, file.path(OUTPUT_DIR, "cooperation_deception_seed_terms.csv"))
write_csv(final_terms, file.path(OUTPUT_DIR, "cooperation_deception_final_terms.csv"))

message("Supplementary Table S12 lexical resources complete.")
