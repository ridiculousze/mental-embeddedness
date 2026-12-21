# Historical associations under alternative outcome and aggregation choices.
#
# 1. Read chapter-instance means and aggregate chapter maxima within works.
# 2. Fit length-adjusted historical models at both analysis levels.
# 3. Extract year estimates and convert them to levels per century.
# 4. Save model estimates and fitted objects.
# 5. Describe nonlinear trajectories for both alternative outcomes.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"
groundhog.library(
  c("tidyverse", "lmerTest", "mgcv"),
  GROUNDHOG_DATE
)
groundhog::show_startup()

LANGUAGES <- c("chinese", "english", "french")
YEAR_LIMITS <- c(200, 1950)
PRIMARY_SAMPLE_PATH <- file.path(
  "data", "chapters.csv"
)

RESULT_DIR <- file.path(
  "analysis", "results", "03_robustness", "01_outcome_aggregation"
)
dir.create(RESULT_DIR, recursive = TRUE, showWarnings = FALSE)


# 1. Construct the alternative-outcome and aggregation samples ---------------

chapter_analysis_data <- read_csv(
  PRIMARY_SAMPLE_PATH,
  show_col_types = FALSE
) %>%
  filter(
    !is.na(work_id),
    year >= YEAR_LIMITS[[1]],
    year <= YEAR_LIMITS[[2]],
    is.finite(text_length),
    is.finite(tom_level_chapter_instance_mean)
  )
work_metadata <- read_csv(
  "data/works.csv",
  col_select = c(language, work_id, title, author, source_collection),
  show_col_types = FALSE
)
chapter_analysis_data <- chapter_analysis_data %>%
  left_join(work_metadata, by = c("language", "work_id"), relationship = "many-to-one")

chapter_coverage <- chapter_analysis_data %>%
  group_by(language) %>%
  summarise(
    n_chapters = n(),
    n_with_finite_chapter_max = sum(is.finite(tom_level_chapter_max)),
    n_with_finite_chapter_instance_mean = sum(is.finite(tom_level_chapter_instance_mean)),
    n_with_work_id = sum(!is.na(work_id)),
    n_with_year = sum(is.finite(year)),
    n_in_analysis_year_range = sum(year >= YEAR_LIMITS[[1]] & year <= YEAR_LIMITS[[2]]),
    n_with_text_length = sum(is.finite(text_length)),
    n_complete_chapter_instance_mean_model = n(),
    n_works_complete_chapter_instance_mean_model = n_distinct(work_id),
    .groups = "drop"
  )
book_analysis_data <- chapter_analysis_data %>%
  filter(is.finite(tom_level_chapter_max)) %>%
  group_by(language, work_id, title, author, source_collection) %>%
  summarise(
    year = first(year),
    book_mean_chapter_max = mean(tom_level_chapter_max),
    book_mean_text_length = mean(text_length),
    book_total_text_length = sum(text_length),
    n_chapters = n_distinct(sample_id),
    n_runs = n_distinct(run_num),
    .groups = "drop"
  )
book_coverage <- book_analysis_data %>%
  group_by(language) %>%
  summarise(
    n_works = n(),
    n_chapters = sum(n_chapters),
    min_year = min(year),
    max_year = max(year),
    .groups = "drop"
  )

write_csv(
  chapter_coverage,
  file.path(RESULT_DIR, "chapter_coverage_by_language.csv")
)
write_csv(
  book_coverage,
  file.path(RESULT_DIR, "book_coverage_by_language.csv")
)
write_csv(
  book_analysis_data,
  file.path("data", "robustness", "tom_book_chapter_max_analysis_data.csv")
)


# 2. Fit the year-and-length models at each analysis level -------------------

chapter_language_data <- chapter_analysis_data %>%
  group_split(language)
names(chapter_language_data) <- map_chr(
  chapter_language_data,
  function(data) unique(data$language)
)

book_language_data <- book_analysis_data %>%
  group_split(language)
names(book_language_data) <- map_chr(
  book_language_data,
  function(data) unique(data$language)
)

chapter_models <- imap(chapter_language_data, function(data, language) {
  model <- lmer(
    scale(tom_level_chapter_instance_mean) ~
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
        "lmer_", language,
        "_chapter_instance_mean_year_text_length.txt"
      )
    )
  )
  model
})

book_models <- imap(book_language_data, function(data, language) {
  model <- lm(
    scale(book_mean_chapter_max) ~
      scale(year) +
      scale(book_mean_text_length),
    data = data
  )

  writeLines(
    capture.output(summary(model)),
    file.path(
      RESULT_DIR,
      paste0(
        "lm_", language,
        "_book_mean_chapter_max_year_text_length.txt"
      )
    )
  )
  model
})

# 3. Extract year estimates and convert to original units --------------------

chapter_year_effects <- imap_dfr(
  chapter_models,
  function(model, language) {
    coefficient <- as.data.frame(coef(summary(model))) %>%
      rownames_to_column("term") %>%
      filter(term == "scale(year)")

    tibble(
      language,
      model = "chapter_instance_mean_year_text_length",
      term = "year",
      estimate = coefficient$Estimate,
      std_error = coefficient$`Std. Error`,
      df = coefficient$df,
      statistic = coefficient$`t value`,
      p_value = coefficient$`Pr(>|t|)`,
      significant_p_lt_05 = p_value < 0.05
    )
  }
)

book_year_effects <- imap_dfr(
  book_models,
  function(model, language) {
    coefficient <- as.data.frame(coef(summary(model))) %>%
      rownames_to_column("term") %>%
      filter(term == "scale(year)")

    tibble(
      language,
      model = "book_mean_chapter_max_year_text_length",
      term = "year",
      estimate = coefficient$Estimate,
      std_error = coefficient$`Std. Error`,
      df = NA_real_,
      statistic = coefficient$`t value`,
      p_value = coefficient$`Pr(>|t|)`,
      significant_p_lt_05 = p_value < 0.05
    )
  }
)

year_effects <- bind_rows(
  chapter_year_effects,
  book_year_effects
) %>%
  arrange(language, model)

outcome_scales <- bind_rows(
  chapter_analysis_data %>%
    group_by(language) %>%
    summarise(
      model = "chapter_instance_mean_year_text_length",
      conversion = sd(tom_level_chapter_instance_mean) / sd(year) * 100,
      .groups = "drop"
    ),
  book_analysis_data %>%
    group_by(language) %>%
    summarise(
      model = "book_mean_chapter_max_year_text_length",
      conversion = sd(book_mean_chapter_max) / sd(year) * 100,
      .groups = "drop"
    )
)
year_effects <- year_effects %>%
  left_join(outcome_scales, by = c("language", "model"), relationship = "one-to-one") %>%
  mutate(
    b_per_century = estimate * conversion,
    b_ci_lower = (estimate - 1.96 * std_error) * conversion,
    b_ci_upper = (estimate + 1.96 * std_error) * conversion
  ) %>%
  select(-conversion)

# 4. Save estimates and fitted models ----------------------------------------

write_csv(
  year_effects,
  file.path(RESULT_DIR, "preregistered_validation_year_effects.csv")
)
saveRDS(
  list(
    chapter_instance_mean = chapter_models,
    book_mean_chapter_max = book_models
  ),
  file.path(RESULT_DIR, "tom_preregistered_validation_models.rds")
)

# 5. Estimate smooth trajectories and length-adjusted half-century means -----

LANGUAGE_LEVELS <- c("English", "French", "Chinese")
GAM_K <- c(English = 6, French = 6, Chinese = 8)
BIN_WIDTH <- 50

chapter_data <- chapter_analysis_data %>%
  transmute(
    language = factor(str_to_title(language), levels = LANGUAGE_LEVELS),
    work_id, year, text_length, outcome = tom_level_chapter_instance_mean
  )
work_data <- book_analysis_data %>%
  transmute(
    language = factor(str_to_title(language), levels = LANGUAGE_LEVELS),
    work_id, year, text_length = book_mean_text_length, outcome = book_mean_chapter_max
  )

fit_descriptive_trajectory <- function(data, language_name, analysis_level) {
  language_data <- data %>%
    filter(language == language_name) %>%
    mutate(length_z = as.numeric(scale(text_length)))

  model <- bam(
    outcome ~ s(year, k = GAM_K[[language_name]], bs = "tp") + length_z,
    data = language_data,
    method = "fREML",
    discrete = TRUE
  )

  prediction_year <- seq(
    min(language_data$year),
    max(language_data$year),
    length.out = 360
  )
  predicted <- predict(
    model,
    newdata = tibble(year = prediction_year, length_z = 0),
    se.fit = TRUE
  )
  predictions <- tibble(
    outcome_definition = analysis_level,
    language = language_name,
    year = prediction_year,
    fit = as.numeric(predicted$fit),
    standard_error = as.numeric(predicted$se.fit),
    ci_lower = fit - 1.96 * standard_error,
    ci_upper = fit + 1.96 * standard_error
  )

  length_beta <- unname(coef(model)[["length_z"]])
  adjusted_data <- language_data %>%
    mutate(
      adjusted_outcome = outcome - length_beta * length_z,
      bin_start = pmin(floor(year / BIN_WIDTH) * BIN_WIDTH, 1900),
      bin_mid = bin_start + BIN_WIDTH / 2
    )

  if (analysis_level == "Chapter mean") {
    work_bins <- adjusted_data %>%
      group_by(language, bin_start, bin_mid, work_id) %>%
      summarise(
        chapter_weight = n(),
        work_mean = mean(adjusted_outcome),
        .groups = "drop"
      )

    observed_bins <- work_bins %>%
      group_by(language, bin_start, bin_mid) %>%
      summarise(
        n_observations = sum(chapter_weight),
        n_works = n(),
        observed_mean = weighted.mean(work_mean, chapter_weight),
        standard_error = {
          mu <- weighted.mean(work_mean, chapter_weight)
          if (n() > 1) {
            sqrt(
              n() / (n() - 1) *
                sum((chapter_weight * (work_mean - mu))^2) /
                sum(chapter_weight)^2
            )
          } else {
            NA_real_
          }
        },
        .groups = "drop"
      )
  } else {
    observed_bins <- adjusted_data %>%
      group_by(language, bin_start, bin_mid) %>%
      summarise(
        n_observations = n(),
        n_works = n(),
        observed_mean = mean(adjusted_outcome),
        standard_error = if_else(
          n() > 1,
          sd(adjusted_outcome) / sqrt(n()),
          NA_real_
        ),
        .groups = "drop"
      )
  }

  observed_bins <- observed_bins %>%
    mutate(
      outcome_definition = analysis_level,
      ci_lower = observed_mean - 1.96 * standard_error,
      ci_upper = observed_mean + 1.96 * standard_error,
      interval_displayed = n_works >= 3 & is.finite(standard_error)
    )

  list(
    predictions = predictions,
    observed_bins = observed_bins,
    length_beta = tibble(
      outcome_definition = analysis_level,
      language = language_name,
      length_beta = length_beta
    )
  )
}

chapter_outputs <- map(
  LANGUAGE_LEVELS,
  ~ fit_descriptive_trajectory(chapter_data, .x, "Chapter mean")
)
work_outputs <- map(
  LANGUAGE_LEVELS,
  ~ fit_descriptive_trajectory(work_data, .x, "Work-level mean")
)

all_outputs <- c(chapter_outputs, work_outputs)
trajectory_predictions <- map_dfr(all_outputs, "predictions")
observed_bins <- map_dfr(all_outputs, "observed_bins")
length_adjustments <- map_dfr(all_outputs, "length_beta")

saveRDS(
  list(
    predictions = trajectory_predictions,
    bins = observed_bins,
    length_adjustments = length_adjustments
  ),
  file.path(RESULT_DIR, "alternative_trajectories.rds")
)

print(chapter_coverage, n = Inf)
print(book_coverage, n = Inf)
print(year_effects, n = Inf)
message("Outcome and aggregation robustness analysis complete.")
message("Results: ", RESULT_DIR)
