# Assemble within-orientation historical year effects.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library("tidyverse", GROUNDHOG_DATE)
groundhog::show_startup()

INPUT_DIR <- file.path(
  "analysis", "results", "01_measure_validation", "04_genre_validation"
)
OUTPUT_DIR <- file.path(
  "analysis", "results", "06_figures_and_tables", "supplement_table",
  "07_within_orientation_trends"
)
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

table_s08 <- read_csv(
  file.path(INPUT_DIR, "genre_stratified_year_models.csv"),
  show_col_types = FALSE
) %>%
  filter(
    model == "year_length_adjusted",
    term == "year_z"
  ) %>%
  transmute(
    language,
    analysis_sample = genre,
    genre_adjustment = "Not applicable",
    n_works,
    n_chapters,
    estimate,
    std_error,
    ci_lower = estimate - 1.96 * std_error,
    ci_upper = estimate + 1.96 * std_error,
    statistic = t_value,
    p_value = coalesce(p_value_fdr, p_value)
  ) %>%
  mutate(
    language = factor(language, levels = c("English", "French", "Chinese")),
    analysis_sample = factor(
      analysis_sample,
      levels = c("Action/event-driven", "Social/psychological")
    )
  ) %>%
  arrange(language, analysis_sample) %>%
  mutate(
    language = as.character(language),
    analysis_sample = as.character(analysis_sample)
  )

write_csv(
  table_s08,
  file.path(OUTPUT_DIR, "supp_table_s08_within_orientation_year_effects.csv")
)

message("Supplementary Table S8 within-orientation trends complete.")
