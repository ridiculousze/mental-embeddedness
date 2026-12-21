# Agreement with human judgments in historical passages.
#
# 1. Compare the model with each individual coder.
# 2. Estimate agreement between the two coders in each language.
# 3. Compare the model with the mean human rating.
# 4. Estimate temporal variation in human-minus-model differences.
# 5. Save agreement estimates and temporal predictions.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"
groundhog.library(
  c("tidyverse", "irr", "lmerTest", "emmeans"),
  GROUNDHOG_DATE
)
groundhog::show_startup()

INPUT_PATH <- file.path("data", "validation", "human_validation_items.csv")
RESULT_DIR <- file.path(
  "analysis", "results", "01_measure_validation",
  "02_historical_human_alignment"
)
dir.create(RESULT_DIR, recursive = TRUE, showWarnings = FALSE)


# Read both individual ratings for each sampled passage --------------------

ratings_with_key <- read_csv(INPUT_PATH, show_col_types = FALSE) %>%
  select(
    language, rater_item, work_id, publication_year, llm_tom_level,
    rater_1, rater_2
  ) %>%
  pivot_longer(
    c(rater_1, rater_2),
    names_to = "rater",
    values_to = "rater_tom_level"
  ) %>%
  mutate(
    exact_agreement = rater_tom_level == llm_tom_level,
    within_one_level = abs(rater_tom_level - llm_tom_level) <= 1
  )


# 1. Agreement between each individual rater and the LLM ---------------------

rater_vs_llm <- ratings_with_key %>%
  group_by(language, rater) %>%
  group_modify(~ {
    icc_result <- irr::icc(
      .x %>% select(rater_tom_level, llm_tom_level),
      model = "twoway",
      type = "agreement",
      unit = "single"
    )

    tibble(
      n_items = nrow(.x),
      exact_agreement = mean(.x$exact_agreement),
      within_one_level = mean(.x$within_one_level),
      spearman = cor(
        .x$rater_tom_level,
        .x$llm_tom_level,
        method = "spearman"
      ),
      icc_a1 = icc_result$value,
      icc_lower = icc_result$lbound,
      icc_upper = icc_result$ubound
    )
  }) %>%
  ungroup() %>%
  arrange(language, rater)

print(rater_vs_llm, n = Inf)


# 2. Agreement between the two human raters in each language -----------------

human_pairs <- ratings_with_key %>%
  select(language, rater_item, rater, rater_tom_level) %>%
  pivot_wider(names_from = rater, values_from = rater_tom_level) %>%
  arrange(language, rater_item)

human_human <- human_pairs %>%
  group_by(language) %>%
  group_modify(~ {
    icc_single <- irr::icc(
      .x %>% select(rater_1, rater_2),
      model = "twoway",
      type = "agreement",
      unit = "single"
    )
    icc_average <- irr::icc(
      .x %>% select(rater_1, rater_2),
      model = "twoway",
      type = "agreement",
      unit = "average"
    )

    tibble(
      n_items = nrow(.x),
      exact_agreement = mean(.x$rater_1 == .x$rater_2),
      within_one_level = mean(abs(.x$rater_1 - .x$rater_2) <= 1),
      spearman = cor(.x$rater_1, .x$rater_2, method = "spearman"),
      icc_a1 = icc_single$value,
      icc_lower = icc_single$lbound,
      icc_upper = icc_single$ubound,
      icc_a2 = icc_average$value,
      icc_a2_lower = icc_average$lbound,
      icc_a2_upper = icc_average$ubound
    )
  }) %>%
  ungroup() %>%
  arrange(language)

print(human_human, n = Inf)


# 3. Agreement between the mean human rating and the LLM ---------------------

mean_human <- ratings_with_key %>%
  group_by(
    language,
    rater_item,
    work_id,
    publication_year,
    llm_tom_level
  ) %>%
  summarise(
    mean_human_tom_level = mean(rater_tom_level),
    rounded_mean_human_tom_level = round(mean_human_tom_level),
    n_raters = n(),
    .groups = "drop"
  ) %>%
  mutate(
    human_llm_difference = mean_human_tom_level - llm_tom_level
  )

llm_vs_mean_human <- mean_human %>%
  group_by(language) %>%
  group_modify(~ {
    icc_result <- irr::icc(
      .x %>% select(mean_human_tom_level, llm_tom_level),
      model = "twoway",
      type = "agreement",
      unit = "single"
    )

    tibble(
      n_items = nrow(.x),
      exact_agreement_rounded = mean(
        .x$rounded_mean_human_tom_level == .x$llm_tom_level
      ),
      within_one_level_continuous = mean(
        abs(.x$mean_human_tom_level - .x$llm_tom_level) <= 1
      ),
      spearman = cor(
        .x$mean_human_tom_level,
        .x$llm_tom_level,
        method = "spearman"
      ),
      icc_a1 = icc_result$value,
      icc_lower = icc_result$lbound,
      icc_upper = icc_result$ubound
    )
  }) %>%
  ungroup() %>%
  arrange(language)

print(llm_vs_mean_human, n = Inf)


# Combine the three agreement questions into one display-ready result --------

human_agreement_summary <- bind_rows(
  rater_vs_llm %>%
    mutate(comparison = recode(rater,
      rater_1 = "LLM vs rater 1", rater_2 = "LLM vs rater 2")) %>%
    select(
      language,
      comparison,
      n_items,
      exact_agreement,
      within_one_level,
      spearman,
      icc_a1,
      icc_lower,
      icc_upper
    ),
  human_human %>%
    mutate(comparison = "Rater 1 vs rater 2") %>%
    select(
      language,
      comparison,
      n_items,
      exact_agreement,
      within_one_level,
      spearman,
      icc_a1,
      icc_lower,
      icc_upper,
      icc_a2,
      icc_a2_lower,
      icc_a2_upper
    ),
  llm_vs_mean_human %>%
    transmute(
      language,
      comparison = "LLM vs mean human rating",
      n_items,
      exact_agreement = exact_agreement_rounded,
      within_one_level = within_one_level_continuous,
      spearman,
      icc_a1,
      icc_lower,
      icc_upper
    )
) %>%
  mutate(
    language = factor(language, levels = c("English", "French", "Chinese")),
    comparison = factor(
      comparison,
      levels = c(
        "LLM vs rater 1",
        "LLM vs rater 2",
        "Rater 1 vs rater 2",
        "LLM vs mean human rating"
      )
    )
  ) %>%
  arrange(language, comparison) %>%
  mutate(
    language = as.character(language),
    comparison = as.character(comparison)
  )

print(human_agreement_summary, n = Inf)


# 4. Directional differences across publication years ------------------------

# A positive difference means that the human rating is higher than the LLM
# level, whereas a negative difference means that the LLM level is higher.
# The year coefficient tests whether this difference changes over time in
# either direction. LLM level is included as a categorical fixed effect because
# the possible size and direction of a discrepancy depend on the sampled level.
# Rater is also included as a fixed effect, and a passage-level random intercept
# accounts for the two ratings of each sampled passage.
year_rating_data <- ratings_with_key %>%
  transmute(
    language,
    rater_item,
    work_id,
    publication_year,
    llm_tom_level,
    rater,
    human_llm_difference = rater_tom_level - llm_tom_level
  )

chinese_year_data <- year_rating_data %>%
  filter(language == "Chinese") %>%
  mutate(
    llm_tom_level = factor(llm_tom_level, levels = 0:5),
    rater = factor(rater),
    publication_year_z = as.numeric(scale(publication_year)),
    human_llm_difference_z = as.numeric(scale(human_llm_difference))
  )

english_year_data <- year_rating_data %>%
  filter(language == "English") %>%
  mutate(
    llm_tom_level = factor(llm_tom_level, levels = 0:5),
    rater = factor(rater),
    publication_year_z = as.numeric(scale(publication_year)),
    human_llm_difference_z = as.numeric(scale(human_llm_difference))
  )

french_year_data <- year_rating_data %>%
  filter(language == "French") %>%
  mutate(
    llm_tom_level = factor(llm_tom_level, levels = 0:5),
    rater = factor(rater),
    publication_year_z = as.numeric(scale(publication_year)),
    human_llm_difference_z = as.numeric(scale(human_llm_difference))
  )

chinese_year_model <- lmerTest::lmer(
  human_llm_difference_z ~ publication_year_z + llm_tom_level + rater +
    (1 | rater_item),
  data = chinese_year_data
)
chinese_year_test <- coef(summary(chinese_year_model))

english_year_model <- lmerTest::lmer(
  human_llm_difference_z ~ publication_year_z + llm_tom_level + rater +
    (1 | rater_item),
  data = english_year_data
)
english_year_test <- coef(summary(english_year_model))

french_year_model <- lmerTest::lmer(
  human_llm_difference_z ~ publication_year_z + llm_tom_level + rater +
    (1 | rater_item),
  data = french_year_data
)
french_year_test <- coef(summary(french_year_model))

chinese_year_df <- chinese_year_test["publication_year_z", "df"]
english_year_df <- english_year_test["publication_year_z", "df"]
french_year_df <- french_year_test["publication_year_z", "df"]

human_llm_year_models <- bind_rows(
  tibble(
    language = "Chinese",
    n_ratings = nrow(chinese_year_data),
    n_items = n_distinct(chinese_year_data$rater_item),
    n_works = n_distinct(chinese_year_data$work_id),
    year_min = min(chinese_year_data$publication_year),
    year_max = max(chinese_year_data$publication_year),
    standardized_beta = chinese_year_test["publication_year_z", "Estimate"],
    std_error = chinese_year_test["publication_year_z", "Std. Error"],
    denominator_df = chinese_year_df,
    conf_low = standardized_beta - qt(0.975, denominator_df) * std_error,
    conf_high = standardized_beta + qt(0.975, denominator_df) * std_error,
    p_value = chinese_year_test["publication_year_z", "Pr(>|t|)"]
  ),
  tibble(
    language = "English",
    n_ratings = nrow(english_year_data),
    n_items = n_distinct(english_year_data$rater_item),
    n_works = n_distinct(english_year_data$work_id),
    year_min = min(english_year_data$publication_year),
    year_max = max(english_year_data$publication_year),
    standardized_beta = english_year_test["publication_year_z", "Estimate"],
    std_error = english_year_test["publication_year_z", "Std. Error"],
    denominator_df = english_year_df,
    conf_low = standardized_beta - qt(0.975, denominator_df) * std_error,
    conf_high = standardized_beta + qt(0.975, denominator_df) * std_error,
    p_value = english_year_test["publication_year_z", "Pr(>|t|)"]
  ),
  tibble(
    language = "French",
    n_ratings = nrow(french_year_data),
    n_items = n_distinct(french_year_data$rater_item),
    n_works = n_distinct(french_year_data$work_id),
    year_min = min(french_year_data$publication_year),
    year_max = max(french_year_data$publication_year),
    standardized_beta = french_year_test["publication_year_z", "Estimate"],
    std_error = french_year_test["publication_year_z", "Std. Error"],
    denominator_df = french_year_df,
    conf_low = standardized_beta - qt(0.975, denominator_df) * std_error,
    conf_high = standardized_beta + qt(0.975, denominator_df) * std_error,
    p_value = french_year_test["publication_year_z", "Pr(>|t|)"]
  )
) %>%
  mutate(
    p_value_fdr = p.adjust(p_value, method = "BH")
  )

print(human_llm_year_models, n = Inf)

# Population-level fitted lines average equally over the two raters and the six
# sampled LLM levels in each language.
chinese_year_predictions <- emmeans::emmeans(
    chinese_year_model,
    ~ publication_year_z,
    at = list(
      publication_year_z = seq(
        min(chinese_year_data$publication_year_z),
        max(chinese_year_data$publication_year_z),
        length.out = 100
      )
    ),
    weights = "equal",
    lmer.df = "asymptotic"
  ) %>%
  as.data.frame() %>%
  transmute(
    language = "Chinese",
    publication_year = publication_year_z *
      sd(chinese_year_data$publication_year) +
      mean(chinese_year_data$publication_year),
    fitted_difference = emmean *
      sd(chinese_year_data$human_llm_difference) +
      mean(chinese_year_data$human_llm_difference),
    conf_low = (emmean - 1.96 * SE) *
      sd(chinese_year_data$human_llm_difference) +
      mean(chinese_year_data$human_llm_difference),
    conf_high = (emmean + 1.96 * SE) *
      sd(chinese_year_data$human_llm_difference) +
      mean(chinese_year_data$human_llm_difference)
  )

english_year_predictions <- emmeans::emmeans(
    english_year_model,
    ~ publication_year_z,
    at = list(
      publication_year_z = seq(
        min(english_year_data$publication_year_z),
        max(english_year_data$publication_year_z),
        length.out = 100
      )
    ),
    weights = "equal",
    lmer.df = "asymptotic"
  ) %>%
  as.data.frame() %>%
  transmute(
    language = "English",
    publication_year = publication_year_z *
      sd(english_year_data$publication_year) +
      mean(english_year_data$publication_year),
    fitted_difference = emmean *
      sd(english_year_data$human_llm_difference) +
      mean(english_year_data$human_llm_difference),
    conf_low = (emmean - 1.96 * SE) *
      sd(english_year_data$human_llm_difference) +
      mean(english_year_data$human_llm_difference),
    conf_high = (emmean + 1.96 * SE) *
      sd(english_year_data$human_llm_difference) +
      mean(english_year_data$human_llm_difference)
  )

french_year_predictions <- emmeans::emmeans(
    french_year_model,
    ~ publication_year_z,
    at = list(
      publication_year_z = seq(
        min(french_year_data$publication_year_z),
        max(french_year_data$publication_year_z),
        length.out = 100
      )
    ),
    weights = "equal",
    lmer.df = "asymptotic"
  ) %>%
  as.data.frame() %>%
  transmute(
    language = "French",
    publication_year = publication_year_z *
      sd(french_year_data$publication_year) +
      mean(french_year_data$publication_year),
    fitted_difference = emmean *
      sd(french_year_data$human_llm_difference) +
      mean(french_year_data$human_llm_difference),
    conf_low = (emmean - 1.96 * SE) *
      sd(french_year_data$human_llm_difference) +
      mean(french_year_data$human_llm_difference),
    conf_high = (emmean + 1.96 * SE) *
      sd(french_year_data$human_llm_difference) +
      mean(french_year_data$human_llm_difference)
  )

human_llm_year_predictions <- bind_rows(
  chinese_year_predictions,
  english_year_predictions,
  french_year_predictions
)


# 5. Save agreement estimates and temporal predictions ---------------------

write_csv(
  human_agreement_summary,
  file.path(RESULT_DIR, "human_agreement_summary.csv")
)
write_csv(
  human_llm_year_models,
  file.path(RESULT_DIR, "human_year_models.csv")
)
write_csv(
  human_llm_year_predictions,
  file.path(RESULT_DIR, "human_year_predictions.csv")
)
