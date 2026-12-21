# Historical sensitivity to chunk size and annotation prompt.
#
# 1. Link condition-specific chapter outcomes to the primary chapter metadata.
# 2. Fit length-adjusted year models using the original depth values.
# 3. Compare agreement with the baseline using levels 0–4 and 5+.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"
groundhog.library(c("tidyverse", "lmerTest"), GROUNDHOG_DATE)
groundhog::show_startup()

CHAPTER_DATA_PATH <- file.path("data", "chapters.csv")
CONDITION_DATA_PATH <- file.path("data", "robustness", "chapter_max_analysis_data.csv")
RESULT_DIR <- file.path(
  "analysis", "results", "03_robustness", "02_chunk_prompt_sensitivity"
)
dir.create(RESULT_DIR, recursive = TRUE, showWarnings = FALSE)

# 1. Link condition outcomes to primary chapter metadata --------------------

condition_observations <- read_csv(
  CONDITION_DATA_PATH,
  show_col_types = FALSE
)
chapter_covariates <- read_csv(
  CHAPTER_DATA_PATH,
  col_select = c(language, batch_id, sample_id, run_num, work_id, year, text_length),
  show_col_types = FALSE
)
# Join each condition to the same primary chapter covariates.

analysis_data <- condition_observations %>%
  left_join(
    chapter_covariates,
    by = c("language", "batch_id", "sample_id", "run_num"),
    relationship = "many-to-one"
  )
stopifnot(
  nrow(analysis_data) == nrow(condition_observations),
  !anyNA(analysis_data$work_id),
  all(is.finite(analysis_data$year)),
  all(is.finite(analysis_data$text_length))
)
validation_inputs <- analysis_data %>%
  distinct(
    language,
    condition,
    validation_type,
    chunk_size,
    chunk_unit,
    prompt_structure
  )
coverage_by_condition <- analysis_data %>%
  group_by(
    language, condition, validation_type, chunk_size, chunk_unit, prompt_structure
  ) %>%
  summarise(
    n_chapters = n(),
    n_works = n_distinct(work_id),
    min_year = min(year),
    max_year = max(year),
    mean_chapter_max = mean(tom_level_chapter_max),
    sd_chapter_max = sd(tom_level_chapter_max),
    .groups = "drop"
  )
write_csv(coverage_by_condition, file.path(RESULT_DIR, "coverage_by_condition.csv"))

# 2. Fit length-adjusted year models within each condition ------------------

condition_data <- analysis_data %>%
  group_split(language, condition)
names(condition_data) <- map_chr(
  condition_data,
  function(data) {
    paste(unique(data$language), unique(data$condition), sep = "__")
  }
)

condition_models <- map(condition_data, function(data) {
  language <- unique(data$language)
  condition <- unique(data$condition)

  model <- lmer(
    scale(tom_level_chapter_max) ~
      scale(year) +
      scale(text_length) +
      (1 | work_id),
    data = data,
    REML = FALSE
  )

  writeLines(
    capture.output(summary(model)),
    file.path(
      RESULT_DIR,
      paste0(
        "lmer_", language, "_", condition,
        "_chapter_max_year_text_length.txt"
      )
    )
  )
  model
})

year_effects <- map2_dfr(
  condition_models,
  condition_data,
  function(model, data) {
    language <- unique(data$language)
    condition <- unique(data$condition)
    coefficient <- as.data.frame(coef(summary(model))) %>%
      rownames_to_column("term") %>%
      filter(term == "scale(year)")

    tibble(
      language,
      condition,
      term = "year",
      estimate = coefficient$Estimate,
      std_error = coefficient$`Std. Error`,
      df = coefficient$df,
      statistic = coefficient$`t value`,
      p_value = coefficient$`Pr(>|t|)`,
      significant_p_lt_05 = p_value < 0.05
    )
  }
) %>%
  left_join(
    validation_inputs %>%
      select(
        language,
        condition,
        validation_type,
        chunk_size,
        chunk_unit,
        prompt_structure
      ),
    by = c("language", "condition")
  ) %>%
  arrange(language, validation_type, chunk_size, prompt_structure)

# 3. Compare matched chapters using levels 0–4 and 5+. -----------------------
# Year models above use every observed depth without grouping.

baseline <- analysis_data %>%
  filter(condition == "baseline_chunk500_prompt1") %>%
  select(
    language,
    sample_id,
    baseline_chapter_max = tom_level_chapter_max
  )

condition_agreement <- analysis_data %>%
  filter(condition != "baseline_chunk500_prompt1") %>%
  select(
    language,
    condition,
    validation_type,
    chunk_size,
    chunk_unit,
    prompt_structure,
    sample_id,
    tom_level_chapter_max
  ) %>%
  inner_join(
    baseline,
    by = c("language", "sample_id")
  ) %>%
  mutate(
    baseline_level = pmin(baseline_chapter_max, 5),
    perturbed_level = pmin(tom_level_chapter_max, 5),
    level_change = perturbed_level - baseline_level
  ) %>%
  group_by(
    language,
    condition,
    validation_type,
    chunk_size,
    chunk_unit,
    prompt_structure
  ) %>%
  summarise(
    n_matched_chapters = n(),
    spearman_rho = cor(
      perturbed_level,
      baseline_level,
      method = "spearman",
      use = "complete.obs"
    ),
    exact_agreement = mean(level_change == 0),
    within_one_level_agreement = mean(abs(level_change) <= 1),
    mean_level_change = mean(level_change),
    .groups = "drop"
  )

write_csv(
  year_effects,
  file.path(RESULT_DIR, "year_effects_by_condition.csv")
)
write_csv(
  condition_agreement,
  file.path(RESULT_DIR, "agreement_with_baseline.csv")
)
saveRDS(
  condition_models,
  file.path(RESULT_DIR, "batch001_chunk_prompt_validation_models.rds")
)

print(coverage_by_condition, n = Inf)
print(year_effects, n = Inf)
print(condition_agreement, n = Inf)
message("Chunk-size and prompt-structure robustness analysis complete.")
message("Results: ", RESULT_DIR)
