# Format the language-year GLS results with continuous-time AR(1) correlation.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library("tidyverse", GROUNDHOG_DATE)
groundhog::show_startup()

INPUT_DIR <- file.path(
  "analysis", "results", "05_macro_social_context", "02_language_year_models"
)
OUTPUT_DIR <- file.path(
  "analysis", "results", "06_figures_and_tables", "supplement_table",
  "13_language_year_macro_social_models"
)
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

model_comparison <- read_csv(
  file.path(INPUT_DIR, "language_year_model_comparison.csv"),
  show_col_types = FALSE
) %>%
  filter(estimator == "GLS with AR(1)") %>%
  transmute(
    Estimator = estimator,
    Model = recode(
      model,
      baseline = "Baseline",
      gdp = "GDP per capita",
      urbanization = "Urbanization",
      gdp_urbanization = "GDP + urbanization"
    ),
    `Language-years` = n_language_years,
    AIC = sprintf("%.1f", aic),
    `AIC improvement` = sprintf("%.1f", aic_improvement_vs_baseline),
    BIC = sprintf("%.1f", bic),
    `BIC improvement` = sprintf("%.1f", bic_improvement_vs_baseline),
    `AR(1) phi` = if_else(is.na(ar1_phi), NA_character_, sprintf("%.3f", ar1_phi))
  )

key_coefficients <- read_csv(
  file.path(INPUT_DIR, "language_year_model_coefficients.csv"),
  show_col_types = FALSE
) %>%
  filter(estimator == "GLS with AR(1)") %>%
  filter(
    (model == "gdp" & term == "log_gdp_z") |
      (model == "urbanization" & term == "log_urban_z") |
      (model == "gdp_urbanization" &
        term %in% c("year_z", "log_gdp_z", "log_urban_z"))
  ) %>%
  mutate(
    model_order = match(model, c("gdp", "urbanization", "gdp_urbanization")),
    term_order = match(term, c("year_z", "log_gdp_z", "log_urban_z"))
  ) %>%
  arrange(model_order, term_order) %>%
  transmute(
    Estimator = estimator,
    Model = recode(
      model,
      gdp = "GDP per capita",
      urbanization = "Urbanization",
      gdp_urbanization = "GDP + urbanization"
    ),
    Predictor = recode(
      term,
      year_z = "Year",
      log_gdp_z = "GDP per capita",
      log_urban_z = "Urbanization"
    ),
    Beta = sprintf("%+.3f", estimate),
    SE = sprintf("%.3f", standard_error),
    `95% CI` = sprintf("%.3f to %.3f", ci_lower, ci_upper),
    t = sprintf("%.2f", t_value),
    p_report = coalesce(p_value_fdr, p_value),
    P = if_else(p_report < 0.001, "<0.001", sprintf("%.3f", p_report))
  ) %>%
  select(-p_report)

write_csv(
  model_comparison,
  file.path(OUTPUT_DIR, "supp_table_s11_model_comparison.csv"),
  na = ""
)
write_csv(
  key_coefficients,
  file.path(OUTPUT_DIR, "supp_table_s11_key_coefficients.csv")
)

message("Supplementary Table S11 language-year macro-social results complete.")
