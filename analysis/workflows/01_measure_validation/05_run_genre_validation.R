# Mental embeddedness across independently defined narrative orientations.
#
# 1. Compare chapter depths between orientations after length adjustment.
# 2. Estimate year associations conditional on orientation and chapter length.
# 3. Estimate year associations separately within each orientation.
# 4. Estimate length-adjusted trajectories on the original depth scale.
# 5. Estimate orientation contrasts at mean year and chapter length.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"
groundhog.library(
  c("readr", "dplyr", "tidyr", "purrr", "lme4", "lmerTest", "emmeans"),
  GROUNDHOG_DATE
)
groundhog::show_startup()

RESULT_DIR <- file.path(
  "analysis", "results", "01_measure_validation", "04_genre_validation"
)

MODEL_DATA_PATH <- file.path("data", "validation", "genre_validation_model_data.csv")
SUMMARY_OUT <- file.path(RESULT_DIR, "genre_validation_summary.csv")
COEFFICIENT_OUT <- file.path(RESULT_DIR, "genre_validation_coefficients.csv")
MODEL_OUT <- file.path(RESULT_DIR, "genre_validation_models.rds")
GENRE_ADJUSTED_YEAR_OUT <- file.path(
  RESULT_DIR, "genre_adjusted_year_models.csv"
)
WITHIN_ORIENTATION_OUT <- file.path(
  RESULT_DIR, "genre_stratified_year_models.csv"
)

LANGUAGE_LEVELS <- c("English", "French", "Chinese")
GENRE_LEVELS <- c("Action/event-driven", "Social/psychological")
dir.create(RESULT_DIR, recursive = TRUE, showWarnings = FALSE)

tidy_fixed_effects <- function(model, language, model_data) {
  as.data.frame(summary(model)$coefficients) %>%
    tibble::rownames_to_column("term") %>%
    as_tibble() %>%
    rename(
      estimate = Estimate,
      std_error = `Std. Error`,
      df = df,
      t_value = `t value`,
      p_value = `Pr(>|t|)`
    ) %>%
    mutate(
      language = language,
      n_works = n_distinct(model_data$work_id),
      n_chapters = nrow(model_data),
      formula = "embeddedness_max ~ genre + length_z + (1 | work_id)",
      genre_reference = "Action/event-driven"
    ) %>%
    select(
      language, term, estimate, std_error, df, t_value, p_value,
      n_works, n_chapters, formula, genre_reference
    )
}

model_adjusted_summary <- function(model, language, model_data) {
  descriptive <- model_data %>%
    group_by(genre) %>%
    summarise(
      n_works = n_distinct(work_id),
      n_chapters = n(),
      raw_mean = mean(embeddedness_max),
      raw_sd = sd(embeddedness_max),
      .groups = "drop"
    )

  adjusted_intervals <- as.data.frame(confint(emmeans(model, ~ genre))) %>%
    as_tibble()
  lower_column <- intersect(c("lower.CL", "asymp.LCL"), names(adjusted_intervals))[1]
  upper_column <- intersect(c("upper.CL", "asymp.UCL"), names(adjusted_intervals))[1]

  adjusted <- adjusted_intervals %>%
    transmute(
      genre,
      adjusted_mean = emmean,
      adjusted_se = SE,
      adjusted_ci_lower = .data[[lower_column]],
      adjusted_ci_upper = .data[[upper_column]]
    )

  descriptive %>%
    left_join(adjusted, by = "genre") %>%
    mutate(language = language, .before = 1)
}

genre_model_data <- read_csv(MODEL_DATA_PATH, show_col_types = FALSE) %>%
  mutate(
    language = factor(language, levels = LANGUAGE_LEVELS),
    genre = factor(genre, levels = GENRE_LEVELS)
  )

language_model_data <- genre_model_data %>%
  group_split(language)
names(language_model_data) <- map_chr(
  language_model_data,
  function(data) as.character(unique(data$language))
)

# 1. Compare orientation groups after length adjustment ----------------------

genre_models <- imap(
  language_model_data,
  function(model_data, language) {
    lmer(
      embeddedness_max ~ genre + length_z + (1 | work_id),
      data = model_data,
      REML = FALSE
    )
  }
)

genre_model_summary <- imap_dfr(
  genre_models,
  function(model, language) {
    model_adjusted_summary(model, language, language_model_data[[language]])
  }
)
genre_model_coefficients <- imap_dfr(
  genre_models,
  function(model, language) {
    tidy_fixed_effects(model, language, language_model_data[[language]])
  }
) %>%
  mutate(
    p_value_fdr = {
      adjusted <- rep(NA_real_, n())
      focal <- term == "genreSocial/psychological"
      adjusted[focal] <- p.adjust(p_value[focal], method = "BH")
      adjusted
    }
  )

write_csv(genre_model_summary, SUMMARY_OUT)
write_csv(genre_model_coefficients, COEFFICIENT_OUT)
saveRDS(genre_models, MODEL_OUT)

# 2. Estimate year effects after adjustment for narrative orientation --------

genre_adjusted_year_effects <- genre_model_data %>%
  group_by(language) %>%
  group_modify(function(data, key) {
    model_data <- data %>%
      mutate(
        embeddedness_z = as.numeric(scale(embeddedness_max)),
        year_z = as.numeric(scale(year)),
        length_z_model = as.numeric(scale(text_length)),
        genre = factor(genre, levels = GENRE_LEVELS),
        work_id = factor(work_id)
      )

    model <- lmer(
      embeddedness_z ~ year_z + genre + length_z_model + (1 | work_id),
      data = model_data,
      REML = FALSE
    )
    model_is_singular <- isSingular(model)

    as.data.frame(coef(summary(model))) %>%
      tibble::rownames_to_column("term") %>%
      filter(term == "year_z") %>%
      transmute(
        model = "year_genre_length_adjusted",
        term,
        estimate = Estimate,
        std_error = `Std. Error`,
        df,
        t_value = `t value`,
        p_value = `Pr(>|t|)`,
        n_works = n_distinct(model_data$work_id),
        n_chapters = nrow(model_data),
        year_min = min(model_data$year),
        year_max = max(model_data$year),
        outcome_sd = sd(model_data$embeddedness_max),
        year_sd = sd(model_data$year),
        singular_fit = model_is_singular
      )
  }) %>%
  ungroup() %>%
  mutate(
    language = factor(language, levels = LANGUAGE_LEVELS)
  ) %>%
  arrange(language) %>%
  mutate(
    language = as.character(language),
    p_value_fdr = p.adjust(p_value, method = "BH")
  )

genre_adjusted_year_effects <- genre_adjusted_year_effects %>% mutate(
  b_per_century = estimate * outcome_sd / year_sd * 100,
  b_ci_lower = (estimate - 1.96 * std_error) * outcome_sd / year_sd * 100,
  b_ci_upper = (estimate + 1.96 * std_error) * outcome_sd / year_sd * 100)

write_csv(genre_adjusted_year_effects, GENRE_ADJUSTED_YEAR_OUT)

# 3. Estimate standardized year effects within each orientation --------------

within_orientation_effects <- genre_model_data %>%
  group_by(language, genre) %>%
  group_modify(function(data, key) {
    model_data <- data %>%
      mutate(
        embeddedness_z = as.numeric(scale(embeddedness_max)),
        year_z = as.numeric(scale(year)),
        length_z_orientation = as.numeric(scale(text_length)),
        work_id = factor(work_id)
      )

    year_length_adjusted <- lmer(
      embeddedness_z ~ year_z + length_z_orientation + (1 | work_id),
      data = model_data,
      REML = TRUE
    )

    bind_rows(
      year_length_adjusted =
        as.data.frame(coef(summary(year_length_adjusted))) %>%
        tibble::rownames_to_column("term") %>%
        filter(term == "year_z"),
      .id = "model"
    ) %>%
      transmute(
        model,
        term,
        estimate = Estimate,
        std_error = `Std. Error`,
        df,
        t_value = `t value`,
        p_value = `Pr(>|t|)`,
        n_works = n_distinct(model_data$work_id),
        n_chapters = nrow(model_data),
        year_min = min(model_data$year),
        year_max = max(model_data$year),
        outcome_sd = sd(model_data$embeddedness_max),
        year_sd = sd(model_data$year),
        singular_fit = isSingular(year_length_adjusted)
      )
  }) %>%
  ungroup() %>%
  mutate(
    language = factor(language, levels = LANGUAGE_LEVELS),
    genre = factor(genre, levels = GENRE_LEVELS),
    model = factor(model, levels = "year_length_adjusted")
  ) %>%
  arrange(language, genre, model) %>%
  mutate(
    language = as.character(language),
    genre = as.character(genre),
    model = as.character(model),
    p_value_fdr = {
      adjusted <- rep(NA_real_, n())
      focal <- genre == "Action/event-driven" &
        model == "year_length_adjusted"
      adjusted[focal] <- p.adjust(p_value[focal], method = "BH")
      adjusted
    }
  )

within_orientation_effects <- within_orientation_effects %>% mutate(
  b_per_century = estimate * outcome_sd / year_sd * 100,
  b_ci_lower = (estimate - 1.96 * std_error) * outcome_sd / year_sd * 100,
  b_ci_upper = (estimate + 1.96 * std_error) * outcome_sd / year_sd * 100)

write_csv(within_orientation_effects, WITHIN_ORIENTATION_OUT)

# 4. Estimate within-orientation trajectories in mental-state levels ---------
# Evaluate each trajectory at the language-wide reference length (length_z = 0).

ORIENTATION_ORDER <- rev(GENRE_LEVELS)
genre_chapters <- genre_model_data %>%
  transmute(
    language = factor(language, levels = LANGUAGE_LEVELS),
    genre = factor(genre, levels = ORIENTATION_ORDER),
    work_id = as.character(work_id),
    title = as.character(title),
    author = as.character(author),
    year = as.numeric(year),
    embeddedness_max = as.numeric(embeddedness_max),
    length_z = as.numeric(length_z)
  ) %>%
  filter(
    !is.na(work_id),
    is.finite(year),
    is.finite(embeddedness_max),
    is.finite(length_z)
  )

fit_orientation_trend <- function(data_group) {
  data_group <- data_group %>%
    mutate(
      year_mean = mean(year),
      year_sd = sd(year),
      year_z = (year - year_mean) / year_sd
    )

  trend_model <- lmer(
    embeddedness_max ~ year_z + length_z + (1 | work_id),
    data = data_group,
    REML = TRUE
  )

  year_grid <- seq(min(data_group$year), max(data_group$year), length.out = 180)
  prediction_data <- tibble(
    year = year_grid,
    year_z = (year_grid - first(data_group$year_mean)) / first(data_group$year_sd),
    length_z = 0
  )
  fixed_matrix <- model.matrix(~year_z + length_z, data = prediction_data)
  fixed_fit <- as.numeric(fixed_matrix %*% fixef(trend_model))
  fixed_se <- sqrt(diag(fixed_matrix %*% vcov(trend_model) %*% t(fixed_matrix)))
  predictions <- prediction_data %>%
    transmute(
      year,
      fit = fixed_fit,
      lower = fixed_fit - 1.96 * fixed_se,
      upper = fixed_fit + 1.96 * fixed_se
    )

  length_beta <- unname(fixef(trend_model)[["length_z"]])
  works <- data_group %>%
    mutate(adjusted_level = embeddedness_max - length_beta * length_z) %>%
    group_by(work_id, title, author, year) %>%
    summarise(
      n_chapters = n(),
      raw_work_mean = mean(embeddedness_max),
      adjusted_work_mean = mean(adjusted_level),
      .groups = "drop"
    )

  list(predictions = predictions, works = works)
}

genre_groups <- genre_chapters %>%
  group_by(language, genre) %>%
  group_split(.keep = TRUE)

orientation_trends <- map(genre_groups, function(data_group) {
  language_name <- as.character(first(data_group$language))
  genre_name <- as.character(first(data_group$genre))
  output <- fit_orientation_trend(data_group)
  list(
    predictions = output$predictions %>%
      mutate(language = language_name, genre = genre_name),
    works = output$works %>%
      mutate(language = language_name, genre = genre_name)
  )
})

genre_predictions <- map_dfr(orientation_trends, "predictions") %>%
  mutate(
    language = factor(language, levels = LANGUAGE_LEVELS),
    genre = factor(genre, levels = ORIENTATION_ORDER)
  )
genre_works <- map_dfr(orientation_trends, "works") %>%
  mutate(
    language = factor(language, levels = LANGUAGE_LEVELS),
    genre = factor(genre, levels = ORIENTATION_ORDER)
  )

saveRDS(
  list(predictions = genre_predictions, works = genre_works),
  file.path(RESULT_DIR, "orientation_trajectories.rds")
)

# 5. Compare orientations at the mean year and chapter length ----------------
# The unstandardized outcome keeps adjusted group means in mental-state levels.

model_data <- genre_model_data %>%
  filter(
    language %in% LANGUAGE_LEVELS,
    genre %in% GENRE_LEVELS,
    is.finite(year),
    is.finite(text_length),
    is.finite(embeddedness_max)
  ) %>%
  group_by(language) %>%
  mutate(
    year_z = as.numeric(scale(year)),
    length_z = as.numeric(scale(text_length))
  ) %>%
  ungroup() %>%
  mutate(
    language = factor(language, levels = LANGUAGE_LEVELS),
    genre = factor(genre, levels = GENRE_LEVELS),
    work_id = factor(work_id)
  )

adjusted_models <- lapply(LANGUAGE_LEVELS, function(language_name) {
  language_data <- model_data %>%
    filter(language == language_name) %>%
    droplevels()

  lmer(
    embeddedness_max ~ year_z + genre + length_z + (1 | work_id),
    data = language_data,
    REML = FALSE,
    control = lmerControl(
      optimizer = "bobyqa",
      optCtrl = list(maxfun = 2e5)
    )
  )
})
names(adjusted_models) <- LANGUAGE_LEVELS

sample_summary <- model_data %>%
  group_by(language, genre) %>%
  summarise(
    n_works = n_distinct(work_id),
    n_chapters = n(),
    year_min = min(year),
    year_max = max(year),
    .groups = "drop"
  )

extract_adjusted_means <- function(model, language_name) {
  means <- emmeans(
    model,
    ~ genre,
    at = list(year_z = 0, length_z = 0),
    lmer.df = "satterthwaite"
  )

  mean_intervals <- as.data.frame(confint(means, level = 0.95)) %>%
    as_tibble()
  lower_column <- intersect(c("lower.CL", "asymp.LCL"), names(mean_intervals))[1]
  upper_column <- intersect(c("upper.CL", "asymp.UCL"), names(mean_intervals))[1]

  mean_intervals %>%
    transmute(
      language = language_name,
      genre = as.character(genre),
      adjusted_mean = emmean,
      std_error = SE,
      df = if ("df" %in% names(mean_intervals)) df else Inf,
      ci_lower = .data[[lower_column]],
      ci_upper = .data[[upper_column]]
    )
}

adjusted_means <- bind_rows(Map(
  extract_adjusted_means,
  adjusted_models,
  LANGUAGE_LEVELS
)) %>%
  left_join(sample_summary, by = c("language", "genre")) %>%
  mutate(
    language = factor(language, levels = LANGUAGE_LEVELS),
    genre = factor(genre, levels = GENRE_LEVELS)
  )

model_coefficients <- bind_rows(lapply(LANGUAGE_LEVELS, function(language_name) {
  coefficient_table <- as.data.frame(summary(adjusted_models[[language_name]])$coefficients) %>%
    tibble::rownames_to_column("term") %>%
    as_tibble()

  coefficient_table %>%
    transmute(
      language = language_name,
      term,
      estimate = Estimate,
      std_error = `Std. Error`,
      df,
      t_value = `t value`,
      p_value = `Pr(>|t|)`
    )
})) %>%
  group_by(term) %>%
  mutate(
    p_value_fdr = if (
      first(term) %in% c("year_z", "genreSocial/psychological")
    ) {
      p.adjust(p_value, method = "BH")
    } else {
      NA_real_
    }
  ) %>%
  ungroup()

saveRDS(
  list(means = adjusted_means, coefficients = model_coefficients, sample = sample_summary),
  file.path(RESULT_DIR, "year_adjusted_orientation_contrasts.rds")
)

message("Genre validation summary")
print(genre_model_summary)
message("\nGenre contrasts")
print(
  genre_model_coefficients %>%
    filter(term == "genreSocial/psychological") %>%
    select(language, estimate, std_error, p_value, n_works, n_chapters)
)
message("\nWithin-orientation standardized year effects")
print(
  within_orientation_effects %>%
    filter(model == "year_length_adjusted") %>%
    select(
      language, genre, estimate, std_error, p_value, n_works, n_chapters
    )
)
message("\nGenre-adjusted standardized year effects")
print(
  genre_adjusted_year_effects %>%
    select(language, estimate, std_error, p_value, n_works, n_chapters)
)
