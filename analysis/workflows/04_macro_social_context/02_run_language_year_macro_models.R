# Annual macro-social associations with temporal autocorrelation.
#
# 1. Aggregate to language-year means and standardize the annual sample.
# 2. Fit precision-weighted GLS models with continuous-time AR(1) correlation.
# 3. Summarize model comparisons and standardized coefficients.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library(
  c("tidyverse", "nlme"),
  GROUNDHOG_DATE
)
groundhog::show_startup()

YEAR_LIMITS <- c(1500, 1950)

CHAPTER_INPUT_PATH <- file.path(
  "data", "macro_social", "chapter_region_mapping.csv"
)
MACRO_INPUT_PATH <- file.path("data", "macro_social", "annual_macro_social_data.csv")

RESULT_DIR <- file.path(
  "analysis", "results", "05_macro_social_context", "02_language_year_models"
)

dir.create(RESULT_DIR, recursive = TRUE, showWarnings = FALSE)


# 1. Construct the language-year complete-case sample ------------------------

chapter_source_data <- read_csv(
  CHAPTER_INPUT_PATH,
  show_col_types = FALSE
)
annual_macro_data <- read_csv(
  MACRO_INPUT_PATH,
  show_col_types = FALSE
)

chapter_macro_data <- chapter_source_data %>%
  transmute(
    language,
    source_collection,
    work_id,
    publication_year = as.numeric(year),
    mental_embeddedness = as.numeric(tom_level_chapter_max),
    text_length = as.numeric(text_length),
    macro_code = case_when(
      language == "chinese" ~ "CHN",
      language == "french" ~ "FRA",
      language == "english" & source_collection == "earlyprint" ~ "GBR",
      language == "english" &
        source_collection == "gutenberg" &
        gutenberg_region == "USA" ~ "USA",
      language == "english" &
        source_collection == "gutenberg" &
        gutenberg_region == "GBR" ~ "GBR",
      TRUE ~ NA_character_
    )
  ) %>%
  mutate(year = as.integer(round(publication_year))) %>%
  filter(
    year >= YEAR_LIMITS[[1]],
    year <= YEAR_LIMITS[[2]],
    !is.na(macro_code),
    !is.na(work_id),
    is.finite(mental_embeddedness),
    is.finite(publication_year),
    is.finite(text_length)
  ) %>%
  left_join(
    annual_macro_data,
    by = c("macro_code", "year")
  ) %>%
  filter(
    is.finite(gdp_per_capita),
    gdp_per_capita > 0,
    is.finite(urban_population_share),
    urban_population_share > 0
  )

language_year_analysis_data <- chapter_macro_data %>%
  group_by(language, year) %>%
  summarise(
    mean_mental_embeddedness = mean(mental_embeddedness),
    mean_text_length = mean(text_length),
    mean_gdp_per_capita = mean(gdp_per_capita),
    mean_urban_population_share = mean(urban_population_share),
    n_chapters = n(),
    n_works = n_distinct(work_id),
    .groups = "drop"
  ) %>%
  mutate(
    language = factor(
      language,
      levels = c("chinese", "english", "french")
    ),
    mental_embeddedness_z = as.numeric(scale(mean_mental_embeddedness)),
    year_z = as.numeric(scale(year)),
    text_length_z = as.numeric(scale(mean_text_length)),
    log_gdp_z = as.numeric(scale(log(mean_gdp_per_capita))),
    log_urban_z = as.numeric(scale(log(mean_urban_population_share)))
  ) %>%
  arrange(language, year)


# 2. Fit precision-weighted GLS with continuous-time AR(1) correlation -------

model_formulas <- list(
  baseline = mental_embeddedness_z ~
    year_z + text_length_z + language,
  gdp = mental_embeddedness_z ~
    year_z + text_length_z + language + log_gdp_z,
  urbanization = mental_embeddedness_z ~
    year_z + text_length_z + language + log_urban_z,
  gdp_urbanization = mental_embeddedness_z ~
    year_z + text_length_z + language + log_gdp_z + log_urban_z
)

ar1_models <- map(
  model_formulas,
  function(model_formula) {
    gls(
      model_formula,
      data = language_year_analysis_data,
      weights = varFixed(~ I(1 / n_chapters)),
      correlation = corCAR1(form = ~ year | language),
      method = "ML",
      control = glsControl(opt = "optim", msMaxIter = 100)
    )
  }
)

# 3. Summarize model comparisons and standardized coefficients ---------------

language_year_model_comparison <- imap_dfr(ar1_models, function(model_fit, model_name) {
    tibble(
      estimator = "GLS with AR(1)",
      model = model_name,
      n_language_years = nrow(language_year_analysis_data),
      aic = AIC(model_fit),
      bic = BIC(model_fit),
      log_likelihood = as.numeric(logLik(model_fit)),
      ar1_phi = as.numeric(coef(
        model_fit$modelStruct$corStruct,
        unconstrained = FALSE
      ))
    )
  }) %>%
  group_by(estimator) %>%
  mutate(
    aic_improvement_vs_baseline = aic[model == "baseline"] - aic,
    bic_improvement_vs_baseline = bic[model == "baseline"] - bic
  ) %>%
  ungroup()

language_year_model_coefficients <- imap_dfr(ar1_models, function(model_fit, model_name) {
    coefficient_table <- as.data.frame(summary(model_fit)$tTable) %>%
      rownames_to_column("term")

    transmute(
      coefficient_table,
      estimator = "GLS with AR(1)",
      model = model_name,
      term,
      estimate = Value,
      standard_error = Std.Error,
      ci_lower = Value - 1.96 * Std.Error,
      ci_upper = Value + 1.96 * Std.Error,
      t_value = `t-value`,
      p_value = `p-value`,
      n_language_years = nrow(language_year_analysis_data),
      ar1_phi = as.numeric(coef(
        model_fit$modelStruct$corStruct,
        unconstrained = FALSE
      ))
    )
  })

joint_model_fdr_values <- language_year_model_coefficients %>%
  filter(
    model == "gdp_urbanization",
    term %in% c("log_gdp_z", "log_urban_z")
  ) %>%
  group_by(estimator) %>%
  mutate(
    p_value_fdr = p.adjust(p_value, method = "BH")
  ) %>%
  ungroup() %>%
  select(estimator, model, term, p_value_fdr)

language_year_model_coefficients <- language_year_model_coefficients %>%
  left_join(
    joint_model_fdr_values,
    by = c("estimator", "model", "term")
  )

write_csv(
  language_year_analysis_data,
  file.path("data", "macro_social", "language_year_analysis_data.csv")
)
write_csv(
  language_year_model_comparison,
  file.path(RESULT_DIR, "language_year_model_comparison.csv")
)
write_csv(
  language_year_model_coefficients,
  file.path(RESULT_DIR, "language_year_model_coefficients.csv")
)

print(
  language_year_model_coefficients %>%
    filter(
      estimator == "GLS with AR(1)",
      model == "gdp_urbanization",
      term %in% c("log_gdp_z", "log_urban_z")
    )
)
print(language_year_model_comparison)
