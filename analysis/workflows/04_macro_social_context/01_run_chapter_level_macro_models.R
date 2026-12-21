# Chapter-level associations with GDP per capita and urbanization.
#
# 1. Match chapters to interpolated national series in the shared historical window.
# 2. Fit the baseline, separate-predictor, and joint mixed models.
# 3. Summarize model comparisons, coefficients, and sample coverage.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library(
  c("tidyverse", "lmerTest"),
  GROUNDHOG_DATE
)
groundhog::show_startup()

YEAR_LIMITS <- c(1500, 1950)
MACRO_CODES <- c("CHN", "FRA", "GBR", "USA")

CHAPTER_INPUT_PATH <- file.path(
  "data", "macro_social", "chapter_region_mapping.csv"
)
GDP_INPUT_PATH <- file.path(
  "data", "macro_social", "source_gdp_per_capita_owid.csv"
)
URBAN_INPUT_PATH <- file.path(
  "data", "macro_social", "source_urban_population_share_owid.csv"
)

RESULT_DIR <- file.path(
  "analysis", "results", "05_macro_social_context", "01_chapter_level_models"
)

dir.create(RESULT_DIR, recursive = TRUE, showWarnings = FALSE)


# 1. Match chapters to the national historical series ------------------------

chapter_source_data <- read_csv(
  CHAPTER_INPUT_PATH,
  show_col_types = FALSE
)
gdp_source_data <- read_csv(
  GDP_INPUT_PATH,
  col_select = c("Code", "Year", "GDP per capita"),
  show_col_types = FALSE
)
urban_source_data <- read_csv(
  URBAN_INPUT_PATH,
  col_select = c("Code", "Year", "Population share in urban areas"),
  show_col_types = FALSE
)

# Linearly interpolate each macro-social series between its observed years.
interpolate_macro_series <- function(source_data, value_column) {
  map_dfr(MACRO_CODES, function(macro_code) {
    observed_values <- source_data %>%
      filter(Code == macro_code, !is.na(.data[[value_column]])) %>%
      transmute(
        year = as.integer(Year),
        value = as.numeric(.data[[value_column]])
      ) %>%
      arrange(year)

    tibble(
      macro_code,
      year = seq(min(observed_values$year), max(observed_values$year)),
      value = approx(
        observed_values$year,
        observed_values$value,
        xout = seq(min(observed_values$year), max(observed_values$year)),
        rule = 1
      )$y
    )
  })
}

annual_gdp <- interpolate_macro_series(
  gdp_source_data,
  "GDP per capita"
) %>%
  rename(gdp_per_capita = value)

annual_urbanization <- interpolate_macro_series(
  urban_source_data,
  "Population share in urban areas"
) %>%
  rename(urban_population_share = value)

annual_macro_data <- annual_gdp %>%
  full_join(
    annual_urbanization,
    by = c("macro_code", "year")
  ) %>%
  filter(year >= 1000, year <= YEAR_LIMITS[[2]]) %>%
  arrange(macro_code, year)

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
  )

primary_analysis_data <- chapter_macro_data %>%
  filter(
    is.finite(gdp_per_capita),
    gdp_per_capita > 0,
    is.finite(urban_population_share),
    urban_population_share > 0
  ) %>%
  mutate(
    mental_embeddedness_z = as.numeric(scale(mental_embeddedness)),
    year_z = as.numeric(scale(publication_year)),
    text_length_z = as.numeric(scale(text_length)),
    log_gdp_z = as.numeric(scale(log(gdp_per_capita))),
    log_urban_z = as.numeric(scale(log(urban_population_share))),
    language = factor(
      language,
      levels = c("chinese", "english", "french")
    ),
    work_id = factor(work_id)
  )

# 2. Fit the baseline, separate-predictor, and joint models ------------------

model_control <- lmerControl(
  optimizer = "bobyqa",
  optCtrl = list(maxfun = 2e5)
)

primary_models <- list(
  baseline = lmer(
    mental_embeddedness_z ~ year_z + text_length_z + language +
      (1 | work_id),
    data = primary_analysis_data,
    REML = FALSE,
    control = model_control
  ),
  gdp = lmer(
    mental_embeddedness_z ~ year_z + text_length_z + language + log_gdp_z +
      (1 | work_id),
    data = primary_analysis_data,
    REML = FALSE,
    control = model_control
  ),
  urbanization = lmer(
    mental_embeddedness_z ~ year_z + text_length_z + language + log_urban_z +
      (1 | work_id),
    data = primary_analysis_data,
    REML = FALSE,
    control = model_control
  ),
  gdp_urbanization = lmer(
    mental_embeddedness_z ~ year_z + text_length_z + language +
      log_gdp_z + log_urban_z + (1 | work_id),
    data = primary_analysis_data,
    REML = FALSE,
    control = model_control
  )
)

# 3. Summarize model comparisons, coefficients, and sample coverage ----------

primary_model_comparison <- imap_dfr(
  primary_models,
  function(model_fit, model_name) {
    tibble(
      comparison_set = "primary",
      analysis_role = if_else(
        model_name == "gdp_urbanization",
        "primary joint model",
        "primary comparison model"
      ),
      model = model_name,
      n_chapters = nrow(primary_analysis_data),
      n_works = n_distinct(primary_analysis_data$work_id),
      aic = AIC(model_fit),
      bic = BIC(model_fit),
      log_likelihood = as.numeric(logLik(model_fit))
    )
  }
) %>%
  mutate(
    aic_improvement_vs_reference = aic[model == "baseline"] - aic,
    bic_improvement_vs_reference = bic[model == "baseline"] - bic
  )

primary_model_coefficients <- imap_dfr(
  primary_models,
  function(model_fit, model_name) {
    as.data.frame(summary(model_fit)$coefficients) %>%
      rownames_to_column("term") %>%
      transmute(
        comparison_set = "primary",
        analysis_role = if_else(
          model_name == "gdp_urbanization",
          "primary joint model",
          "primary comparison model"
        ),
        model = model_name,
        term,
        estimate = Estimate,
        standard_error = `Std. Error`,
        ci_lower = Estimate - 1.96 * `Std. Error`,
        ci_upper = Estimate + 1.96 * `Std. Error`,
        degrees_freedom = df,
        t_value = `t value`,
        p_value = `Pr(>|t|)`,
        n_chapters = nrow(primary_analysis_data),
        n_works = n_distinct(primary_analysis_data$work_id)
      )
  }
)

primary_coverage <- primary_analysis_data %>%
  group_by(
    language,
    macro_code,
    source_collection
  ) %>%
  summarise(
    n_chapters = n(),
    n_works = n_distinct(work_id),
    .groups = "drop"
  )


chapter_level_model_comparison <- primary_model_comparison
chapter_level_model_coefficients <- primary_model_coefficients %>%
  mutate(
    p_value_fdr = {
      adjusted <- rep(NA_real_, n())
      focal <- comparison_set == "primary" &
        model == "gdp_urbanization" &
        term %in% c("log_gdp_z", "log_urban_z")
      adjusted[focal] <- p.adjust(p_value[focal], method = "BH")
      adjusted
    }
  )

write_csv(
  annual_macro_data,
  file.path("data", "macro_social", "annual_macro_social_data.csv")
)
write_csv(
  primary_coverage,
  file.path(RESULT_DIR, "chapter_level_coverage.csv")
)
write_csv(
  chapter_level_model_comparison,
  file.path(RESULT_DIR, "chapter_level_model_comparison.csv")
)
write_csv(
  chapter_level_model_coefficients,
  file.path(RESULT_DIR, "chapter_level_model_coefficients.csv")
)

print(
  chapter_level_model_coefficients %>%
    filter(
      model == "gdp_urbanization",
      term %in% c("log_gdp_z", "log_urban_z")
    )
)
print(chapter_level_model_comparison)
