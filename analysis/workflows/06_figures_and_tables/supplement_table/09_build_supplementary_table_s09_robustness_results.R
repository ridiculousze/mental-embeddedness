# Combine alternative outcomes, aggregation levels, chunk sizes, and prompts.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library("tidyverse", GROUNDHOG_DATE)
groundhog::show_startup()

OUTCOME_DIR <- file.path(
  "analysis", "results", "03_robustness", "01_outcome_aggregation"
)
CHUNK_DIR <- file.path(
  "analysis", "results", "03_robustness", "02_chunk_prompt_sensitivity"
)
OUTPUT_DIR <- file.path(
  "analysis", "results", "06_figures_and_tables", "supplement_table",
  "09_robustness_results"
)
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

outcome_effects <- read_csv(
  file.path(OUTCOME_DIR, "preregistered_validation_year_effects.csv"),
  show_col_types = FALSE
)
chapter_coverage <- read_csv(
  file.path(OUTCOME_DIR, "chapter_coverage_by_language.csv"),
  show_col_types = FALSE
)
book_coverage <- read_csv(
  file.path(OUTCOME_DIR, "book_coverage_by_language.csv"),
  show_col_types = FALSE
)

outcome_rows <- outcome_effects %>%
  filter(term == "year") %>%
  mutate(
    specification = if_else(
      str_detect(model, "chapter_instance_mean"),
      "Chapter mean across mental-state instances",
      "Work mean of chapter maxima"
    )
  ) %>%
  left_join(
    chapter_coverage %>%
      select(
        language,
        chapter_n = n_complete_chapter_instance_mean_model,
        chapter_works = n_works_complete_chapter_instance_mean_model
      ),
    by = "language"
  ) %>%
  left_join(
    book_coverage %>%
      select(language, book_n = n_chapters, book_works = n_works),
    by = "language"
  ) %>%
  transmute(
    panel = "Alternative outcome and aggregation",
    language,
    specification,
    n_chapters = if_else(
      str_detect(model, "chapter_instance_mean"),
      chapter_n,
      book_n
    ),
    n_works = if_else(
      str_detect(model, "chapter_instance_mean"),
      chapter_works,
      book_works
    ),
    estimate,
    std_error,
    ci_lower = estimate - 1.96 * std_error,
    ci_upper = estimate + 1.96 * std_error,
    statistic,
    p_value
  )

chunk_effects <- read_csv(
  file.path(CHUNK_DIR, "year_effects_by_condition.csv"),
  show_col_types = FALSE
)
chunk_coverage <- read_csv(
  file.path(CHUNK_DIR, "coverage_by_condition.csv"),
  show_col_types = FALSE
)

chunk_rows <- chunk_effects %>%
  filter(term == "year") %>%
  left_join(
    chunk_coverage %>% select(language, condition, n_chapters, n_works),
    by = c("language", "condition")
  ) %>%
  transmute(
    panel = "Chunk-size and prompt sensitivity",
    language,
    specification = case_when(
      condition == "baseline_chunk500_prompt1" ~
        "Baseline: 500-unit chunks, all-instances prompt",
      condition == "chunk250_prompt1" ~
        "250-unit chunks, all-instances prompt",
      condition == "chunk1000_prompt1" ~
        "1,000-unit chunks, all-instances prompt",
      condition == "chunk500_prompt2_deepest" ~
        "500-unit chunks, deepest-only prompt"
    ),
    n_chapters,
    n_works,
    estimate,
    std_error,
    ci_lower = estimate - 1.96 * std_error,
    ci_upper = estimate + 1.96 * std_error,
    statistic,
    p_value
  )

supplementary_table_s09 <- bind_rows(outcome_rows, chunk_rows) %>%
  mutate(
    panel = factor(
      panel,
      levels = c(
        "Alternative outcome and aggregation",
        "Chunk-size and prompt sensitivity"
      )
    ),
    language = factor(language, levels = c("english", "french", "chinese")),
    specification_order = case_when(
      specification == "Chapter mean across mental-state instances" ~ 1,
      specification == "Work mean of chapter maxima" ~ 2,
      str_starts(specification, "Baseline:") ~ 1,
      str_starts(specification, "250-unit") ~ 2,
      str_starts(specification, "1,000-unit") ~ 3,
      str_starts(specification, "500-unit chunks, deepest") ~ 4
    )
  ) %>%
  arrange(panel, language, specification_order) %>%
  select(-specification_order) %>%
  mutate(
    panel = as.character(panel),
    language = as.character(language)
  )

write_csv(
  supplementary_table_s09,
  file.path(OUTPUT_DIR, "supp_table_s09_results.csv")
)

message("Supplementary Table S9 robustness results complete.")
