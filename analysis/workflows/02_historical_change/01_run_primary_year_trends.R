# Primary historical associations in chapter-maximum mental embeddedness.
#
# 1. Select chapters within the registered historical window.
# 2. Fit year-and-length models with a work random intercept.
# 3. Save standardized and original-unit year estimates.
# 4. Describe nonlinear trajectories and length-adjusted half-century means.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"
groundhog.library(
  c("tidyverse", "lmerTest", "mgcv"),
  GROUNDHOG_DATE
)
groundhog::show_startup()

LANGUAGES <- c("chinese", "english", "french")
YEAR_LIMITS <- c(200, 1950)
RESULT_DIR <- file.path(
  "analysis", "results", "02_historical_change", "01_primary_year_trends"
)
CHAPTER_DATA_PATH <- file.path("data", "chapters.csv")
dir.create(RESULT_DIR, recursive = TRUE, showWarnings = FALSE)


# 1. Select the chapter-level historical sample ------------------------------

analysis_data <- read_csv(
  CHAPTER_DATA_PATH,
  show_col_types = FALSE
) %>%
  filter(
    !is.na(work_id), !is.na(relative_path), is.finite(year),
    year >= YEAR_LIMITS[[1]], year <= YEAR_LIMITS[[2]],
    is.finite(text_length), is.finite(tom_level_chapter_max)
  )
analysis_summary <- analysis_data %>%
  group_by(language) %>%
  summarise(
    n_chapters = n(), n_works = n_distinct(work_id),
    min_year = min(year), max_year = max(year),
    mean_tom_level = mean(tom_level_chapter_max),
    sd_tom_level = sd(tom_level_chapter_max),
    median_text_length = median(text_length), .groups = "drop"
  )

write_csv(
  analysis_summary,
  file.path(RESULT_DIR, "analysis_summary_by_language.csv")
)


# 2. Fit the preregistered within-language year models -----------------------

language_data <- analysis_data %>%
  group_split(language)
names(language_data) <- map_chr(
  language_data,
  function(data) unique(data$language)
)

primary_models <- imap(language_data, function(data, language) {
  model <- lmer(
    scale(tom_level_chapter_max) ~
      scale(year) +
      scale(text_length) +
      (1 | work_id),
    data = data,
    REML = TRUE
  )

  writeLines(
    capture.output(summary(model)),
    file.path(
      RESULT_DIR,
      paste0("lmer_", language, "_year_text_length.txt")
    )
  )
  model
})

primary_year_effects <- imap_dfr(
  primary_models,
  function(model, language) {
    language_model_data <- language_data[[language]]
    coefficient <- as.data.frame(coef(summary(model))) %>%
      rownames_to_column("term") %>%
      filter(term == "scale(year)")

    tibble(
      language,
      term = "year",
      estimate = coefficient$Estimate,
      std_error = coefficient$`Std. Error`,
      df = coefficient$df,
      t_value = coefficient$`t value`,
      p_value = coefficient$`Pr(>|t|)`,
      ci_lower = estimate - 1.96 * std_error,
      ci_upper = estimate + 1.96 * std_error,
      b_per_century = estimate * sd(language_model_data$tom_level_chapter_max) /
        sd(language_model_data$year) * 100,
      b_ci_lower = ci_lower * sd(language_model_data$tom_level_chapter_max) /
        sd(language_model_data$year) * 100,
      b_ci_upper = ci_upper * sd(language_model_data$tom_level_chapter_max) /
        sd(language_model_data$year) * 100,
      n_chapters = nrow(language_model_data),
      n_works = n_distinct(language_model_data$work_id),
      formula = paste(
        "scale(tom_level_chapter_max) ~ scale(year) +",
        "scale(text_length) + (1 | work_id)"
      )
    )
  }
) %>%
  arrange(language) %>%
  mutate(
    p_value_fdr = p.adjust(p_value, method = "BH")
  )

# 3. Save year estimates in both reporting scales ----------------------------

write_csv(
  primary_year_effects,
  file.path(RESULT_DIR, "primary_year_effects.csv")
)
saveRDS(
  primary_models,
  file.path(RESULT_DIR, "primary_year_models.rds")
)

# 4. Describe nonlinear change separately from the linear year estimates -----

LANGUAGE_LEVELS <- c("English", "French", "Chinese")
GAM_K <- c(English = 6, French = 6, Chinese = 8)
BIN_WIDTH <- 50
MIN_WORKS_FOR_INTERVAL <- 3

chapter_data <- analysis_data %>%
  transmute(
    language = factor(str_to_title(language), levels = LANGUAGE_LEVELS),
    work_id, year, text_length, level = tom_level_chapter_max
  )

fit_descriptive_trajectory <- function(language_name) {
  data_language <- chapter_data %>%
    filter(language == language_name) %>%
    mutate(
      length_z = as.numeric(scale(text_length))
    )

  descriptive_model <- bam(
    level ~ s(year, k = GAM_K[[language_name]], bs = "tp") + length_z,
    data = data_language,
    method = "fREML",
    discrete = TRUE
  )
  prediction_year <- seq(min(data_language$year), max(data_language$year), length.out = 360)
  predicted <- predict(
    descriptive_model,
    newdata = tibble(year = prediction_year, length_z = 0),
    se.fit = TRUE
  )
  predictions <- tibble(
    language = language_name,
    year = prediction_year,
    fit = as.numeric(predicted$fit),
    lower = as.numeric(predicted$fit - 1.96 * predicted$se.fit),
    upper = as.numeric(predicted$fit + 1.96 * predicted$se.fit)
  )

  length_beta <- unname(coef(descriptive_model)[["length_z"]])
  adjusted_chapters <- data_language %>%
    mutate(
      adjusted_level = level - length_beta * length_z,
      bin_start = pmin(floor(year / BIN_WIDTH) * BIN_WIDTH, 1900),
      bin_mid = bin_start + BIN_WIDTH / 2
    )
  work_bins <- adjusted_chapters %>%
    group_by(language, bin_start, bin_mid, work_id) %>%
    summarise(
      n_chapters = n(),
      work_mean = mean(adjusted_level),
      .groups = "drop"
    )
  observed_bins <- work_bins %>%
    group_by(language, bin_start, bin_mid) %>%
    summarise(
      total_chapters = sum(n_chapters),
      n_works = n(),
      observed_mean = weighted.mean(work_mean, n_chapters),
      cluster_se = {
        mu <- weighted.mean(work_mean, n_chapters)
        if (n() > 1) {
          sqrt(
            n() / (n() - 1) *
              sum((n_chapters * (work_mean - mu))^2) / sum(n_chapters)^2
          )
        } else {
          NA_real_
        }
      },
      lower = observed_mean - 1.96 * cluster_se,
      upper = observed_mean + 1.96 * cluster_se,
      .groups = "drop"
    ) %>%
    mutate(interval_displayed = n_works >= MIN_WORKS_FOR_INTERVAL)

  list(predictions = predictions, bins = observed_bins)
}

model_outputs <- map(LANGUAGE_LEVELS, fit_descriptive_trajectory)
names(model_outputs) <- LANGUAGE_LEVELS
trajectory_predictions <- map_dfr(model_outputs, "predictions")
trajectory_bins <- map_dfr(model_outputs, "bins")

saveRDS(
  list(predictions = trajectory_predictions, bins = trajectory_bins),
  file.path(RESULT_DIR, "historical_trajectories.rds")
)

print(analysis_summary, n = Inf)
print(primary_year_effects, n = Inf)
message("Primary historical year-trend analysis complete.")
message("Results: ", RESULT_DIR)
