#!/usr/bin/env Rscript

# Convergence of annotated depth with mental-state language.
#
# 1. Correlate chapter depth with dictionary frequencies and ratios.
# 2. Repeat the comparisons using embedding-based similarity measures.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"
groundhog.library(c("tidyverse", "broom"), GROUNDHOG_DATE)
groundhog::show_startup()

DICTIONARY_RESULT_DIR <- file.path(
  "analysis", "results", "01_measure_validation",
  "03_lexical_semantic_validation", "02_dictionary_frequency"
)
BGE_RESULT_DIR <- file.path(
  "analysis", "results", "01_measure_validation",
  "03_lexical_semantic_validation", "01_bge"
)
dir.create(DICTIONARY_RESULT_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(BGE_RESULT_DIR, recursive = TRUE, showWarnings = FALSE)

# 1. Dictionary-frequency convergence ----------------------------------------

lexical_chapter_data <- read_csv(
  file.path(
    "data", "validation", "lexical_semantic",
    "batch001_mental_physical_frequency_chapters.csv"
  ),
  show_col_types = FALSE
) %>%
  mutate(
    language = factor(
      language,
      levels = c("chinese", "english", "french"),
      labels = c("Chinese", "English", "French")
    ),
    tom_level_chapter_max = as.numeric(tom_level_chapter_max),
    mental_hits = as.numeric(mental_hits),
    physical_action_hits = as.numeric(physical_action_hits),
    physical_description_hits = as.numeric(physical_description_hits),
    mental_hits_per_1000 = as.numeric(mental_hits_per_1000),
    physical_action_hits_per_1000 = as.numeric(physical_action_hits_per_1000),
    physical_description_hits_per_1000 =
      as.numeric(physical_description_hits_per_1000),
    mental_action_ratio_smooth =
      (mental_hits + 0.5) / (physical_action_hits + 0.5),
    mental_description_ratio_smooth =
      (mental_hits + 0.5) / (physical_description_hits + 0.5)
  )

lexical_metrics <- c(
  "mental_hits_per_1000",
  "physical_action_hits_per_1000",
  "physical_description_hits_per_1000",
  "mental_action_ratio_smooth",
  "mental_description_ratio_smooth"
)

primary_lexical_results <- lexical_chapter_data %>%
  group_split(language) %>%
  map_dfr(function(language_data) {
    language <- as.character(unique(language_data$language))

    map_dfr(lexical_metrics, function(metric) {
      test <- broom::tidy(cor.test(
        language_data$tom_level_chapter_max,
        language_data[[metric]],
        method = "spearman",
        exact = FALSE
      ))

      tibble(
        language,
        metric,
        method = "spearman",
        n = nrow(language_data),
        estimate = unname(test$estimate),
        p_value = test$p.value,
        statistic = unname(test$statistic)
      )
    })
  }) %>%
  mutate(
    p_value_fdr = p.adjust(p_value, method = "BH"),
    significant_fdr_lt_05 = p_value_fdr < 0.05
  ) %>%
  arrange(language, metric)

write_csv(
  primary_lexical_results,
  file.path(DICTIONARY_RESULT_DIR, "primary_spearman_results.csv")
)

# 2. BGE-M3 semantic-similarity convergence ----------------------------------

semantic_metrics <- c(
  "chapter_mental_similarity",
  "chapter_physical_verb_similarity",
  "chapter_physical_descriptor_similarity",
  "chapter_mental_action_ratio",
  "chapter_mental_description_ratio"
)

semantic_analysis_data <- read_csv(
  file.path("data", "validation", "lexical_semantic", "tom_psychophysical_analysis_data.csv"),
  show_col_types = FALSE
) %>%
  mutate(
    tom_level_chapter_max = as.numeric(tom_level_chapter_max),
    across(all_of(semantic_metrics), as.numeric)
  )

semantic_coverage <- semantic_analysis_data %>%
  group_by(language) %>%
  summarise(
    n_tom_chapters = n(),
    n_tom_with_finite_level = sum(is.finite(tom_level_chapter_max)),
    n_psychophysical_matched = sum(!is.na(parse_status)),
    n_psychophysical_ok = sum(parse_status == "ok", na.rm = TRUE),
    n_complete_for_figure = sum(
      parse_status == "ok" & complete.cases(
        pick(tom_level_chapter_max, all_of(semantic_metrics))
      )
    ),
    .groups = "drop"
  )

primary_semantic_results <- semantic_analysis_data %>%
  filter(parse_status == "ok") %>%
  group_split(language) %>%
  map_dfr(function(language_data) {
    language <- unique(language_data$language)

    map_dfr(semantic_metrics, function(metric) {
      test <- broom::tidy(cor.test(
        language_data$tom_level_chapter_max,
        language_data[[metric]],
        method = "spearman",
        exact = FALSE
      ))

      tibble(
        language,
        metric,
        method = "spearman",
        n = nrow(language_data),
        estimate = unname(test$estimate),
        p_value = test$p.value,
        statistic = unname(test$statistic)
      )
    })
  }) %>%
  mutate(
    p_value_fdr = p.adjust(p_value, method = "BH"),
    significant_fdr_lt_05 = p_value_fdr < 0.05
  ) %>%
  arrange(language, metric)

write_csv(
  semantic_coverage,
  file.path(BGE_RESULT_DIR, "coverage_by_language.csv")
)
write_csv(
  primary_semantic_results,
  file.path(BGE_RESULT_DIR, "primary_spearman_results.csv")
)

print(primary_lexical_results, n = Inf)
print(primary_semantic_results, n = Inf)
message("Lexical-semantic validation analysis complete.")
