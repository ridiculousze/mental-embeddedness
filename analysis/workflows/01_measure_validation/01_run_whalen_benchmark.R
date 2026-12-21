# Recovery of predefined recursive structure in the Whalen benchmark.
#
# 1. Compare three models with the intended English benchmark levels.
# 2. Estimate repeated-run and cross-model agreement.
# 3. Compare English, French, and Chinese benchmark versions.
# 4. Save item-level summaries and agreement estimates.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"
groundhog.library(c("tidyverse", "irr"), GROUNDHOG_DATE)
groundhog::show_startup()

RESULT_DIR <- file.path(
  "analysis", "results", "01_measure_validation", "01_whalen_benchmark"
)
dir.create(RESULT_DIR, recursive = TRUE, showWarnings = FALSE)

released_runs <- read_csv(
  file.path("data", "validation", "whalen_item_runs.csv"),
  show_col_types = FALSE
) %>%
  rename(tom_level = predicted_tom_level, n_level = ground_truth_level)

english_deepseek <- released_runs %>%
  filter(language == "English", model_label == "DeepSeek-V4-Pro") %>%
  select(item_no, run_num, tom_level, n_level)
english_gpt <- released_runs %>%
  filter(language == "English", model_label == "GPT-4.1") %>%
  select(item_no, run_num, tom_level, n_level)
english_claude <- released_runs %>%
  filter(language == "English", model_label == "Claude Sonnet") %>%
  select(item_no, run_num, tom_level, n_level)
french_deepseek <- released_runs %>%
  filter(language == "French", model_label == "DeepSeek-V4-Pro") %>%
  select(item_no, run_num, tom_level, n_level)
chinese_deepseek <- released_runs %>%
  filter(language == "Chinese", model_label == "DeepSeek-V4-Pro") %>%
  select(item_no, run_num, tom_level, n_level)

# 1. Recovery of the English benchmark across model families -----------------

model_rows <- bind_rows(
  `DeepSeek-V4-Pro` = english_deepseek,
  `GPT-4.1` = english_gpt,
  `Claude Sonnet` = english_claude,
  .id = "model_label"
) %>%
  mutate(
    model_label = factor(
      model_label,
      levels = c("DeepSeek-V4-Pro", "GPT-4.1", "Claude Sonnet")
    ),
    tom_level = as.numeric(tom_level),
    ground_truth_level = as.numeric(n_level),
    run_num = as.integer(run_num)
  )

# A response can contain several structured attributions. For each item-run,
# the predicted level is the deepest attribution.
model_item_runs <- model_rows %>%
  group_by(model_label, item_no, run_num) %>%
  summarise(
    predicted_tom_level = max(tom_level),
    ground_truth_level = first(ground_truth_level),
    .groups = "drop"
  ) %>%
  arrange(model_label, parse_number(item_no), run_num)

# Average the three runs within each item. These item means are used for the
# benchmark ICC, cross-model ICC, and benchmark-level summaries.
model_item_summary <- model_item_runs %>%
  group_by(model_label, item_no) %>%
  summarise(
    mean_predicted_level = mean(predicted_tom_level),
    ground_truth_level = first(ground_truth_level),
    n_runs = n(),
    .groups = "drop"
  ) %>%
  arrange(model_label, parse_number(item_no))

model_level_summary <- model_item_summary %>%
  group_by(model_label, ground_truth_level) %>%
  summarise(
    mean_predicted = mean(mean_predicted_level),
    sd_predicted = sd(mean_predicted_level),
    n_items = n(),
    .groups = "drop"
  ) %>%
  arrange(model_label, ground_truth_level)

# Calculate exact agreement, within-one-level agreement, and Spearman
# correlation across all 252 item-run observations for each model.
model_agreement <- model_item_runs %>%
  mutate(
    exact_agreement = predicted_tom_level == ground_truth_level,
    within_one_level = abs(predicted_tom_level - ground_truth_level) <= 1
  ) %>%
  group_by(model_label) %>%
  summarise(
    n_observations = n(),
    n_runs = n_distinct(run_num),
    exact_agreement = mean(exact_agreement),
    within_one_level = mean(within_one_level),
    spearman = cor(
      predicted_tom_level,
      ground_truth_level,
      method = "spearman"
    ),
    .groups = "drop"
  )

# Benchmark ICC compares the intended level with the mean prediction for each
# of the 84 items across the three runs.
model_benchmark_icc <- model_item_summary %>%
  group_by(model_label) %>%
  group_modify(~ {
    icc_result <- irr::icc(
      .x %>% select(mean_predicted_level, ground_truth_level),
      model = "twoway",
      type = "agreement",
      unit = "single"
    )
    tibble(
      benchmark_icc_a1 = icc_result$value,
      benchmark_icc_lower = icc_result$lbound,
      benchmark_icc_upper = icc_result$ubound,
      n_items = nrow(.x)
    )
  }) %>%
  ungroup()

model_validation_summary <- model_agreement %>%
  left_join(model_benchmark_icc, by = "model_label") %>%
  arrange(model_label)

# 2. Stability across repeated runs and model families -----------------------

# Within-model reliability treats runs 1, 2, and 3 as raters of the same items.
model_repeated_run_icc <- model_item_runs %>%
  group_by(model_label) %>%
  group_modify(~ {
    run_wide <- .x %>%
      select(item_no, run_num, predicted_tom_level) %>%
      pivot_wider(
        names_from = run_num,
        values_from = predicted_tom_level,
        names_prefix = "run_"
      )
    icc_result <- irr::icc(
      run_wide %>% select(run_1, run_2, run_3),
      model = "twoway",
      type = "agreement",
      unit = "single"
    )
    tibble(
      repeated_run_icc_a1 = icc_result$value,
      repeated_run_icc_lower = icc_result$lbound,
      repeated_run_icc_upper = icc_result$ubound
    )
  }) %>%
  ungroup()

model_validation_summary <- model_validation_summary %>%
  left_join(model_repeated_run_icc, by = "model_label")

print(model_validation_summary, n = Inf)

# For cross-model agreement, each column is one model's three-run item mean.
model_wide <- model_item_summary %>%
  select(item_no, model_label, mean_predicted_level) %>%
  pivot_wider(names_from = model_label, values_from = mean_predicted_level) %>%
  arrange(parse_number(item_no))

cross_model_icc <- irr::icc(
  model_wide %>%
    select(`DeepSeek-V4-Pro`, `GPT-4.1`, `Claude Sonnet`),
  model = "twoway",
  type = "agreement",
  unit = "single"
)

cross_model_agreement <- tibble(
  comparison = "Cross-model agreement",
  n_models = 3L,
  icc_a1 = cross_model_icc$value,
  icc_lower = cross_model_icc$lbound,
  icc_upper = cross_model_icc$ubound,
  n_items = nrow(model_wide)
)

print(cross_model_agreement)

# 3. Recovery across English, French, and Chinese versions -------------------

language_rows <- bind_rows(
  English = english_deepseek,
  French = french_deepseek,
  Chinese = chinese_deepseek,
  .id = "language"
) %>%
  mutate(
    language = factor(language, levels = c("English", "French", "Chinese")),
    tom_level = as.numeric(tom_level),
    ground_truth_level = as.numeric(n_level),
    run_num = as.integer(run_num)
  )

language_item_runs <- language_rows %>%
  group_by(language, item_no, run_num) %>%
  summarise(
    predicted_tom_level = max(tom_level),
    ground_truth_level = first(ground_truth_level),
    .groups = "drop"
  ) %>%
  arrange(language, parse_number(item_no), run_num)

language_item_summary <- language_item_runs %>%
  group_by(language, item_no) %>%
  summarise(
    mean_predicted_level = mean(predicted_tom_level),
    ground_truth_level = first(ground_truth_level),
    n_runs = n(),
    .groups = "drop"
  ) %>%
  arrange(language, parse_number(item_no))

language_level_summary <- language_item_summary %>%
  group_by(language, ground_truth_level) %>%
  summarise(
    mean_predicted = mean(mean_predicted_level),
    sd_predicted = sd(mean_predicted_level),
    n_items = n(),
    .groups = "drop"
  ) %>%
  arrange(language, ground_truth_level)

language_agreement <- language_item_runs %>%
  mutate(
    exact_agreement = predicted_tom_level == ground_truth_level,
    within_one_level = abs(predicted_tom_level - ground_truth_level) <= 1
  ) %>%
  group_by(language) %>%
  summarise(
    n_observations = n(),
    n_runs = n_distinct(run_num),
    exact_agreement = mean(exact_agreement),
    within_one_level = mean(within_one_level),
    spearman = cor(
      predicted_tom_level,
      ground_truth_level,
      method = "spearman"
    ),
    .groups = "drop"
  )

language_benchmark_icc <- language_item_summary %>%
  group_by(language) %>%
  group_modify(~ {
    icc_result <- irr::icc(
      .x %>% select(mean_predicted_level, ground_truth_level),
      model = "twoway",
      type = "agreement",
      unit = "single"
    )
    tibble(
      benchmark_icc_a1 = icc_result$value,
      benchmark_icc_lower = icc_result$lbound,
      benchmark_icc_upper = icc_result$ubound,
      n_items = nrow(.x)
    )
  }) %>%
  ungroup()

language_repeated_run_icc <- language_item_runs %>%
  group_by(language) %>%
  group_modify(~ {
    run_wide <- .x %>%
      select(item_no, run_num, predicted_tom_level) %>%
      pivot_wider(
        names_from = run_num,
        values_from = predicted_tom_level,
        names_prefix = "run_"
      )
    icc_result <- irr::icc(
      run_wide %>% select(run_1, run_2, run_3),
      model = "twoway",
      type = "agreement",
      unit = "single"
    )
    tibble(
      repeated_run_icc_a1 = icc_result$value,
      repeated_run_icc_lower = icc_result$lbound,
      repeated_run_icc_upper = icc_result$ubound
    )
  }) %>%
  ungroup()

language_validation_summary <- language_agreement %>%
  left_join(language_benchmark_icc, by = "language") %>%
  left_join(language_repeated_run_icc, by = "language") %>%
  arrange(language)

print(language_validation_summary, n = Inf)

# Assemble model-level and item-level summaries.

item_summary <- bind_rows(
  language_item_summary %>%
    transmute(
      validation_type = "translated_version",
      condition = as.character(language),
      item_no,
      mean_predicted_level,
      ground_truth_level,
      n_runs
    ),
  model_item_summary %>%
    transmute(
      validation_type = "model_family",
      condition = as.character(model_label),
      item_no,
      mean_predicted_level,
      ground_truth_level,
      n_runs
    )
)

level_summary <- bind_rows(
  language_level_summary %>%
    transmute(
      validation_type = "translated_version",
      condition = as.character(language),
      ground_truth_level,
      mean_predicted,
      sd_predicted,
      n_items
    ),
  model_level_summary %>%
    transmute(
      validation_type = "model_family",
      condition = as.character(model_label),
      ground_truth_level,
      mean_predicted,
      sd_predicted,
      n_items
    )
)

validation_summary <- bind_rows(
  language_validation_summary %>%
    transmute(
      validation_type = "translated_version",
      condition = as.character(language),
      n_items,
      n_observations,
      n_runs,
      exact_agreement,
      within_one_level,
      spearman,
      benchmark_icc_a1,
      benchmark_icc_lower,
      benchmark_icc_upper,
      repeated_run_icc_a1,
      repeated_run_icc_lower,
      repeated_run_icc_upper,
      n_models = NA_integer_,
      cross_model_icc_a1 = NA_real_,
      cross_model_icc_lower = NA_real_,
      cross_model_icc_upper = NA_real_
    ),
  model_validation_summary %>%
    transmute(
      validation_type = "model_family",
      condition = as.character(model_label),
      n_items,
      n_observations,
      n_runs,
      exact_agreement,
      within_one_level,
      spearman,
      benchmark_icc_a1,
      benchmark_icc_lower,
      benchmark_icc_upper,
      repeated_run_icc_a1,
      repeated_run_icc_lower,
      repeated_run_icc_upper,
      n_models = NA_integer_,
      cross_model_icc_a1 = NA_real_,
      cross_model_icc_lower = NA_real_,
      cross_model_icc_upper = NA_real_
    ),
  cross_model_agreement %>%
    transmute(
      validation_type = "cross_model_agreement",
      condition = comparison,
      n_items,
      n_observations = NA_integer_,
      n_runs = NA_integer_,
      exact_agreement = NA_real_,
      within_one_level = NA_real_,
      spearman = NA_real_,
      benchmark_icc_a1 = NA_real_,
      benchmark_icc_lower = NA_real_,
      benchmark_icc_upper = NA_real_,
      repeated_run_icc_a1 = NA_real_,
      repeated_run_icc_lower = NA_real_,
      repeated_run_icc_upper = NA_real_,
      n_models,
      cross_model_icc_a1 = icc_a1,
      cross_model_icc_lower = icc_lower,
      cross_model_icc_upper = icc_upper
    )
)

# 4. Save item-level and model-level summaries -------------------------------

write_csv(
  item_summary,
  file.path(RESULT_DIR, "whalen_item_summary.csv")
)
write_csv(
  level_summary,
  file.path(RESULT_DIR, "whalen_level_summary.csv")
)
write_csv(
  validation_summary,
  file.path(RESULT_DIR, "whalen_validation_summary.csv")
)
