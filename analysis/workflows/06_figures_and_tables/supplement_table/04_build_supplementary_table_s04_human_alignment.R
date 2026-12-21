# Assemble human-rater and human-LLM agreement statistics.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library("tidyverse", GROUNDHOG_DATE)
groundhog::show_startup()

INPUT_PATH <- file.path(
  "analysis", "results", "01_measure_validation",
  "02_historical_human_alignment",
  "human_agreement_summary.csv"
)
OUTPUT_DIR <- file.path(
  "analysis", "results", "06_figures_and_tables", "supplement_table",
  "04_human_alignment"
)
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

agreement_summary <- read_csv(INPUT_PATH, show_col_types = FALSE) %>%
  transmute(
    language,
    sample = "Original level-stratified sample",
    comparison,
    n_items,
    exact_agreement_percent = round(100 * exact_agreement, 1),
    within_one_level_percent = round(100 * within_one_level, 1),
    spearman_rho = round(spearman, 2),
    icc_a1_95_ci = sprintf("%.2f [%.2f, %.2f]", icc_a1, icc_lower, icc_upper)
  )

period_agreement <- read_csv(
  "analysis/results/01_measure_validation/06_chinese_period_validation/agreement.csv",
  show_col_types = FALSE
) %>%
  transmute(language = "Chinese", sample = "Additional period-stratified sample",
    comparison = recode(comparison,
      rater1_vs_model = "LLM vs rater 1", rater2_vs_model = "LLM vs rater 2",
      mean_human_vs_model = "LLM vs mean human rating",
      rater1_vs_rater2 = "Rater 1 vs rater 2"),
    n_items = n_passages,
    exact_agreement_percent = round(100 * exact_rounded_n / n_passages, 1),
    within_one_level_percent = round(100 * within_one_n / n_passages, 1),
    spearman_rho = round(spearman, 2),
    icc_a1_95_ci = sprintf("%.2f [%.2f, %.2f]", icc_a1, ci_low, ci_high))
agreement_summary <- bind_rows(agreement_summary, period_agreement)

write_csv(
  agreement_summary,
  file.path(OUTPUT_DIR, "supp_table_s04_human_agreement.csv")
)

message("Supplementary Table S4 agreement statistics complete.")
