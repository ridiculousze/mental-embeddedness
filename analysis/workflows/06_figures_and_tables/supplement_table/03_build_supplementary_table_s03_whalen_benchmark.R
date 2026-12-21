# Assemble benchmark-recovery statistics for model and language comparisons.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library("tidyverse", GROUNDHOG_DATE)
groundhog::show_startup()

INPUT_PATH <- file.path(
  "analysis", "results", "01_measure_validation", "01_whalen_benchmark",
  "whalen_validation_summary.csv"
)
OUTPUT_DIR <- file.path(
  "analysis", "results", "06_figures_and_tables", "supplement_table",
  "03_whalen_benchmark"
)
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

validation_summary <- read_csv(INPUT_PATH, show_col_types = FALSE)

model_rows <- validation_summary %>%
  filter(validation_type == "model_family") %>%
  transmute(
    evidence_block = "Model-family benchmark recovery",
    comparison = condition,
    n_items,
    n_runs,
    exact_agreement_percent = 100 * exact_agreement,
    within_one_level_percent = 100 * within_one_level,
    spearman_rho = spearman,
    benchmark_icc_a1_95_ci = sprintf(
      "%.2f [%.2f, %.2f]",
      benchmark_icc_a1,
      benchmark_icc_lower,
      benchmark_icc_upper
    ),
    repeated_run_icc_a1_95_ci = sprintf(
      "%.2f [%.2f, %.2f]",
      repeated_run_icc_a1,
      repeated_run_icc_lower,
      repeated_run_icc_upper
    ),
    cross_model_icc_a1_95_ci = NA_character_
  )

cross_model_row <- validation_summary %>%
  filter(validation_type == "cross_model_agreement") %>%
  transmute(
    evidence_block = "Cross-model agreement",
    comparison = condition,
    n_items,
    n_runs = NA_integer_,
    exact_agreement_percent = NA_real_,
    within_one_level_percent = NA_real_,
    spearman_rho = NA_real_,
    benchmark_icc_a1_95_ci = NA_character_,
    repeated_run_icc_a1_95_ci = NA_character_,
    cross_model_icc_a1_95_ci = sprintf(
      "%.2f [%.2f, %.2f]",
      cross_model_icc_a1,
      cross_model_icc_lower,
      cross_model_icc_upper
    )
  )

language_rows <- validation_summary %>%
  filter(validation_type == "translated_version") %>%
  transmute(
    evidence_block = "Translated-version benchmark recovery",
    comparison = condition,
    n_items,
    n_runs,
    exact_agreement_percent = 100 * exact_agreement,
    within_one_level_percent = 100 * within_one_level,
    spearman_rho = spearman,
    benchmark_icc_a1_95_ci = sprintf(
      "%.2f [%.2f, %.2f]",
      benchmark_icc_a1,
      benchmark_icc_lower,
      benchmark_icc_upper
    ),
    repeated_run_icc_a1_95_ci = sprintf(
      "%.2f [%.2f, %.2f]",
      repeated_run_icc_a1,
      repeated_run_icc_lower,
      repeated_run_icc_upper
    ),
    cross_model_icc_a1_95_ci = NA_character_
  )

supplementary_table_s03 <- bind_rows(
  model_rows,
  cross_model_row,
  language_rows
) %>%
  mutate(
    exact_agreement_percent = round(exact_agreement_percent, 1),
    within_one_level_percent = round(within_one_level_percent, 1),
    spearman_rho = round(spearman_rho, 2)
  )

write_csv(
  supplementary_table_s03,
  file.path(OUTPUT_DIR, "supp_table_s03_whalen_benchmark_metrics.csv")
)

message("Supplementary Table S3 benchmark statistics complete.")
