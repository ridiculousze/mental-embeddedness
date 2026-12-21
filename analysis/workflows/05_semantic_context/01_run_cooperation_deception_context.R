# Historical change in cooperation-versus-deception lexical context.
#
# 1. Construct within-language cooperation-minus-deception scores.
# 2. Estimate weighted annual trends by language and embedding level.
# 3. Save annual summaries, slope estimates, and fitted trajectories.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library(
  "tidyverse",
  GROUNDHOG_DATE
)
groundhog::show_startup()

LANGUAGES <- c("chinese", "english", "french")
LANGUAGE_LABELS <- c(
  chinese = "Chinese",
  english = "English",
  french = "French"
)
LANGUAGE_ORDER <- c("English", "French", "Chinese")
TOM_LEVELS <- c("ToM = 0", "ToM = 1", "ToM = 2", "ToM >= 3")
MIN_PUBLICATION_YEAR <- 200
MAX_PUBLICATION_YEAR <- 1950

RESULT_DIR <- file.path(
  "analysis",
  "results",
  "04_semantic_context",
  "01_cooperation_deception"
)

dir.create(RESULT_DIR, recursive = TRUE, showWarnings = FALSE)


# 1. Construct within-language semantic-balance scores -----------------------

# Chapter identities and historical years follow the current primary sample.
chapter_metadata <- read_csv(
  "data/chapters.csv",
  col_select = c(language, batch_id, sample_id, work_id, year),
  show_col_types = FALSE
) %>%
  rename(publication_year = year)

chunk_paths <- file.path(
  "data", "semantic_context",
  paste0(
    LANGUAGES,
    "_annotated_chunks_tom_level_cooperation_deception.csv.gz"
  )
)

chunk_data <- map2_dfr(
  chunk_paths,
  unname(LANGUAGE_LABELS),
  function(input_path, language_label) {
    read_csv(input_path, show_col_types = FALSE) %>%
      left_join(
        chapter_metadata,
        by = c("language", "batch_id", "sample_id"),
        relationship = "many-to-one"
      ) %>%
      transmute(
        language = language_label,
        batch_id,
        sample_id,
        work_id,
        publication_year = as.numeric(publication_year),
        chunk_max_tom = as.numeric(chunk_max_tom),
        tom_group = factor(
          case_when(
            chunk_max_tom <= 0 ~ "ToM = 0",
            chunk_max_tom == 1 ~ "ToM = 1",
            chunk_max_tom == 2 ~ "ToM = 2",
            chunk_max_tom >= 3 ~ "ToM >= 3"
          ),
          levels = TOM_LEVELS
        ),
        cooperation_hits = as.numeric(cooperation_hits),
        deception_hits = as.numeric(deception_hits)
      )
  }
)
stopifnot(!anyNA(chunk_data$publication_year))
chunk_data <- chunk_data %>%
  filter(
    !is.na(tom_group),
    is.finite(publication_year),
    publication_year >= MIN_PUBLICATION_YEAR,
    publication_year <= MAX_PUBLICATION_YEAR,
    !is.na(work_id),
    is.finite(chunk_max_tom),
    is.finite(cooperation_hits),
    is.finite(deception_hits)
  ) %>%
  mutate(language = factor(language, levels = LANGUAGE_ORDER)) %>%
  group_by(language) %>%
  mutate(
    z_cooperation = as.numeric(scale(cooperation_hits)),
    z_deception = as.numeric(scale(deception_hits)),
    z_balance = z_cooperation - z_deception
  ) %>%
  ungroup()


# 2. Summarize annual scores and fit chunk-weighted trends -------------------

annual_semantic_context <- chunk_data %>%
  group_by(language, tom_group, publication_year) %>%
  summarise(
    mean_z_balance = mean(z_balance),
    n_chunks = n(),
    .groups = "drop"
  ) %>%
  arrange(language, tom_group, publication_year)


annual_fits <- annual_semantic_context %>%
  group_by(language, tom_group) %>%
  group_split() %>%
  map(function(annual_group) {
    trend_model <- lm(
      mean_z_balance ~ publication_year,
      data = annual_group,
      weights = n_chunks
    )

    trend_summary <- summary(trend_model)
    year_coefficient <- as.data.frame(trend_summary$coefficients) %>%
      rownames_to_column("term") %>%
      filter(term == "publication_year") %>%
      transmute(
        estimate = Estimate,
        standard_error = `Std. Error`,
        t_value = `t value`,
        p_value = `Pr(>|t|)`
      )

    slope <- tibble(
      language = as.character(first(annual_group$language)),
      tom_group = as.character(first(annual_group$tom_group)),
      n_years = nrow(annual_group),
      n_chunks = sum(annual_group$n_chunks),
      slope_per_year = year_coefficient$estimate,
      slope_per_century = year_coefficient$estimate * 100,
      se_per_year = year_coefficient$standard_error,
      se_per_century = year_coefficient$standard_error * 100,
      ci_lower_per_century = (
        year_coefficient$estimate - 1.96 * year_coefficient$standard_error
      ) * 100,
      ci_upper_per_century = (
        year_coefficient$estimate + 1.96 * year_coefficient$standard_error
      ) * 100,
      t_value = year_coefficient$t_value,
      p_value = year_coefficient$p_value,
      r_squared = trend_summary$r.squared
    )

    years <- seq(min(annual_group$publication_year), max(annual_group$publication_year),
                 length.out = 80)
    predictions <- tibble(
      language = slope$language,
      tom_group = slope$tom_group,
      publication_year = years,
      fitted_balance = as.numeric(predict(trend_model, newdata = tibble(publication_year = years)))
    )
    list(slope = slope, predictions = predictions)
  })

annual_predictions <- map_dfr(annual_fits, "predictions")
weighted_annual_semantic_context_trends <- map_dfr(annual_fits, "slope") %>%
  arrange(factor(language, levels = LANGUAGE_ORDER), tom_group) %>%
  mutate(
    p_value_fdr = p.adjust(p_value, method = "BH")
  )

# 3. Save annual scores and fitted trends ------------------------------------

write_csv(
  annual_semantic_context,
  file.path(RESULT_DIR, "annual_semantic_context.csv")
)
write_csv(
  weighted_annual_semantic_context_trends,
  file.path(RESULT_DIR, "weighted_annual_semantic_context_trends.csv")
)

saveRDS(
  annual_predictions,
  file.path(RESULT_DIR, "weighted_annual_predictions.rds")
)

print(weighted_annual_semantic_context_trends)
