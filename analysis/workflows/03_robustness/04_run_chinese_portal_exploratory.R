# Exploratory historical associations in portal-classified Chinese fiction.
#
# 1. Compare length-adjusted models with and without the eleven categories.
# 2. Exclude shiqing and fit the historical model in the remaining sample.
# 3. Summarize year estimates and category coverage.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"
groundhog.library(
  c("readr", "dplyr", "lme4", "lmerTest"),
  GROUNDHOG_DATE
)
groundhog::show_startup()

Sys.setlocale("LC_CTYPE", "en_US.UTF-8")

INPUT_PATH <- file.path("data", "validation", "chinese_portal_category_chapters.csv")
RESULT_DIR <- file.path(
  "analysis", "results", "03_robustness", "05_chinese_portal_exploratory"
)
dir.create(RESULT_DIR, recursive = TRUE, showWarnings = FALSE)

# 1. Read the portal sample and retain its original predictor scales ---------

original <- read_csv(INPUT_PATH, show_col_types = FALSE) %>%
  mutate(work_id = factor(work_id), genre = factor(genre))
stopifnot(
  nrow(original) == 14285L,
  n_distinct(original$work_id) == 236L,
  nlevels(original$genre) == 11L
)

portal_models <- list(
  length_adjusted = lmer(
    embeddedness_max ~ year_z + length_z + (1 | work_id),
    data = original,
    REML = FALSE,
    control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
  ),
  eleven_categories = lmer(
    embeddedness_max ~ year_z + length_z + genre + (1 | work_id),
    data = original,
    REML = FALSE,
    control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
  )
)

# 2. Exclude shiqing and rescale the outcome and predictors in the subset -----

without_shiqing <- original %>%
  filter(genre != "世情小说") %>%
  mutate(
    work_id = factor(work_id),
    embeddedness_z = as.numeric(scale(embeddedness_max)),
    year_z = as.numeric(scale(year)),
    length_z = as.numeric(scale(text_length))
  )
stopifnot(
  nrow(without_shiqing) == 12329L,
  n_distinct(without_shiqing$work_id) == 175L
)

portal_models$without_shiqing <- lmer(
  embeddedness_z ~ year_z + length_z + (1 | work_id),
  data = without_shiqing,
  REML = FALSE,
  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
)

# 3. Summarize year effects and category coverage ----------------------------
# Confidence intervals use Satterthwaite degrees of freedom.

effects <- list()
diagnostics <- list()
for (name in names(portal_models)) {
  fit <- portal_models[[name]]
  model_data <- if (name == "without_shiqing") without_shiqing else original
  coefficient <- coef(summary(fit))["year_z", ]
  response_sd <- if (name == "without_shiqing") sd(model_data$embeddedness_max) else 1
  conversion <- response_sd / sd(model_data$year) * 100
  critical <- qt(.975, coefficient["df"])

  effects[[name]] <- data.frame(
    model = name,
    n_works = n_distinct(model_data$work_id),
    n_chapters = nrow(model_data),
    n_categories = n_distinct(model_data$genre),
    year_min = min(model_data$year),
    year_max = max(model_data$year),
    beta = unname(coefficient["Estimate"]) * response_sd / sd(model_data$embeddedness_max),
    b_per_century = unname(coefficient["Estimate"]) * conversion,
    b_ci_lower = unname(
      coefficient["Estimate"] - critical * coefficient["Std. Error"]
    ) * conversion,
    b_ci_upper = unname(
      coefficient["Estimate"] + critical * coefficient["Std. Error"]
    ) * conversion,
    df = unname(coefficient["df"]),
    p_value = unname(coefficient["Pr(>|t|)"]),
    estimator = "ML; Satterthwaite degrees of freedom"
  )
  diagnostics[[name]] <- data.frame(
    model = name,
    singular = isSingular(fit),
    optimizer_code = fit@optinfo$conv$opt,
    convergence_message = paste(fit@optinfo$conv$lme4$messages, collapse = " | ")
  )
}

write_csv(bind_rows(effects), file.path(RESULT_DIR, "year_effects.csv"))
write_csv(
  original %>%
    group_by(genre) %>%
    summarise(
      n_works = n_distinct(work_id),
      n_chapters = n(),
      year_min = min(year),
      year_max = max(year),
      .groups = "drop"
    ),
  file.path(RESULT_DIR, "category_coverage.csv")
)
write_csv(bind_rows(diagnostics), file.path(RESULT_DIR, "model_diagnostics.csv"))
capture.output(sessionInfo(), file = file.path(RESULT_DIR, "session_info.txt"))

print(bind_rows(effects))
