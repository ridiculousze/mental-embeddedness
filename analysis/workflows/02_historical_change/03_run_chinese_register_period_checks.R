# Chinese historical associations across register and period specifications.
#
# 1. Compare the length-only and register-adjusted models on the same chapters.
# 2. Restrict the sample to years before 1900 and refit the historical model.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"
groundhog.library(
  c("readr", "dplyr", "lme4", "lmerTest"),
  GROUNDHOG_DATE
)
groundhog::show_startup()

Sys.setlocale("LC_CTYPE", "en_US.UTF-8")

CHAPTER_DATA_PATH <- file.path("data", "chapters.csv")
REGISTER_PATH <- file.path("data", "validation", "chinese_work_register.csv")
RESULT_DIR <- file.path(
  "analysis", "results", "02_historical_change", "03_chinese_register_period_checks"
)
dir.create(RESULT_DIR, recursive = TRUE, showWarnings = FALSE)

# 1. Compare length-only and categorical-register adjustment -----------------

register <- read_csv(REGISTER_PATH, show_col_types = FALSE) %>%
  mutate(
    register = factor(register, levels = c("classical", "vernacular", "mixed"))
  )

chapters <- read_csv(CHAPTER_DATA_PATH, show_col_types = FALSE) %>%
  filter(language == "chinese") %>%
  left_join(register, by = "work_id", relationship = "many-to-one") %>%
  mutate(
    work_id = factor(work_id),
    embeddedness_z = as.numeric(scale(tom_level_chapter_max)),
    year_z = as.numeric(scale(year)),
    length_z = as.numeric(scale(text_length))
  )

stopifnot(
  nrow(chapters) == 36920,
  n_distinct(chapters$work_id) == 803,
  !anyNA(
    chapters %>%
      select(work_id, year, text_length, tom_level_chapter_max, register)
  )
)

specifications <- list(
  length_only = embeddedness_z ~ year_z + length_z + (1 | work_id),
  length_and_register = embeddedness_z ~ year_z + length_z + register + (1 | work_id)
)

register_fits <- list()
register_results <- list()
diagnostics <- list()
for (name in names(specifications)) {
  fit <- lmerTest::lmer(
    specifications[[name]],
    data = chapters,
    REML = TRUE,
    control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
  )
  register_fits[[name]] <- fit
  coefficients <- coef(summary(fit))
  b <- coefficients["year_z", "Estimate"]
  se <- coefficients["year_z", "Std. Error"]
  conversion <- sd(chapters$tom_level_chapter_max) / sd(chapters$year) * 100

  register_results[[name]] <- tibble(
    model = name,
    n_chapters = nobs(fit),
    n_works = n_distinct(chapters$work_id),
    beta = b,
    beta_ci_low = b - 1.96 * se,
    beta_ci_high = b + 1.96 * se,
    b_levels_per_century = b * conversion,
    b_ci_low = (b - 1.96 * se) * conversion,
    b_ci_high = (b + 1.96 * se) * conversion,
    p_value = coefficients["year_z", "Pr(>|t|)"],
    confidence_interval = "Wald 1.96 SE",
    p_method = "Satterthwaite"
  )
  diagnostics[[name]] <- tibble(
    model = name,
    n_observations = nobs(fit),
    singular = isSingular(fit),
    convergence_message = paste(fit@optinfo$conv$lme4$messages, collapse = " | ")
  )
}

register_results <- bind_rows(register_results) %>%
  mutate(attenuation_percent = 100 * (1 - beta / first(beta)))

write_csv(register_results, file.path(RESULT_DIR, "register_year_effects.csv"))
write_csv(
  chapters %>%
    group_by(register) %>%
    summarise(
      n_works = n_distinct(work_id),
      n_chapters = n(),
      year_min = min(year),
      year_max = max(year),
      .groups = "drop"
    ),
  file.path(RESULT_DIR, "register_corpus_coverage.csv")
)

# 2. Restrict to years before 1900 and recompute within-sample scales ---------

full_chinese <- read_csv(CHAPTER_DATA_PATH, show_col_types = FALSE) %>%
  filter(language == "chinese")

model_data <- full_chinese %>%
  filter(year < 1900) %>%
  mutate(
    work_id = factor(work_id),
    embeddedness_z = as.numeric(scale(tom_level_chapter_max)),
    year_z = as.numeric(scale(year)),
    length_z = as.numeric(scale(text_length))
  )

sample_summary <- model_data %>%
  summarise(
    n_works = n_distinct(work_id),
    n_chapters = n(),
    year_min = min(year),
    year_max = max(year),
    outcome_sd = sd(tom_level_chapter_max),
    year_sd = sd(year),
    n_excluded_chapters = nrow(full_chinese) - n(),
    n_excluded_works = n_distinct(full_chinese$work_id) - n_distinct(work_id)
  )

# Match the primary model's REML estimator on the restricted sample.
model <- lmer(
  embeddedness_z ~ year_z + length_z + (1 | work_id),
  data = model_data,
  REML = TRUE,
  control = lmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5))
)
co <- coef(summary(model))["year_z", ]

effect <- data.frame(
  sample = "chinese_year_lt1900",
  model = "year_length_work_intercept",
  beta = unname(co["Estimate"]),
  se = unname(co["Std. Error"]),
  df = unname(co["df"]),
  t = unname(co["t value"]),
  p = unname(co["Pr(>|t|)"]),
  ci_low = unname(co["Estimate"] - 1.96 * co["Std. Error"]),
  ci_high = unname(co["Estimate"] + 1.96 * co["Std. Error"]),
  singular = isSingular(model),
  convergence_message = paste(model@optinfo$conv$lme4$messages, collapse = " | ")
) %>%
  mutate(
    b_per_century = beta * sample_summary$outcome_sd / sample_summary$year_sd * 100,
    b_ci_low = ci_low * sample_summary$outcome_sd / sample_summary$year_sd * 100,
    b_ci_high = ci_high * sample_summary$outcome_sd / sample_summary$year_sd * 100,
    n_works = sample_summary$n_works,
    n_chapters = sample_summary$n_chapters
  )

stopifnot(!effect$singular, effect$convergence_message == "")
write_csv(effect, file.path(RESULT_DIR, "pre1900_year_effects.csv"))
write_csv(sample_summary, file.path(RESULT_DIR, "pre1900_sample_summary.csv"))
capture.output(sessionInfo(), file = file.path(RESULT_DIR, "session_info.txt"))

print(effect, row.names = FALSE)
print(sample_summary)
