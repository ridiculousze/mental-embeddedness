# Human validation in the period-stratified Chinese sample.
#
# 1. Compare the two coders and their ratings with the model.
# 2. Estimate human-minus-model differences conditional on year, depth, and coder.
# 3. Summarize differences across historical periods and registers.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"
groundhog.library(
  c("readr", "dplyr", "irr", "lme4", "lmerTest"),
  GROUNDHOG_DATE
)
groundhog::show_startup()

Sys.setlocale("LC_CTYPE", "en_US.UTF-8")

INPUT_PATH <- file.path("data", "validation", "chinese_period_human_ratings.csv")
REGISTER_PATH <- file.path("data", "validation", "chinese_work_register.csv")
RESULT_DIR <- file.path(
  "analysis", "results", "01_measure_validation", "06_chinese_period_validation"
)
dir.create(RESULT_DIR, recursive = TRUE, showWarnings = FALSE)

# 1. Estimate agreement between model and human ratings ---------------------

ratings <- read_csv(INPUT_PATH, show_col_types = FALSE)
stopifnot(
  nrow(ratings) == 120,
  !anyNA(ratings),
  !anyDuplicated(ratings$rater_item_id),
  all(ratings$mean_human == (ratings$rater1 + ratings$rater2) / 2),
  all(ratings$rater1 %in% 0:5),
  all(ratings$rater2 %in% 0:5)
)

comparisons <- list(
  rater1_vs_model = c("rater1", "llm_level"),
  rater2_vs_model = c("rater2", "llm_level"),
  mean_human_vs_model = c("mean_human", "llm_level"),
  rater1_vs_rater2 = c("rater1", "rater2")
)

agreement <- list()
for (name in names(comparisons)) {
  pair <- ratings %>% select(all_of(comparisons[[name]]))
  result <- irr::icc(
    pair,
    model = "twoway",
    type = "agreement",
    unit = "single"
  )
  agreement[[name]] <- tibble(
    comparison = name,
    n_passages = nrow(pair),
    icc_a1 = result$value,
    ci_low = result$lbound,
    ci_high = result$ubound,
    spearman = cor(pair[[1]], pair[[2]], method = "spearman"),
    exact_rounded_n = sum(round(pair[[1]]) == round(pair[[2]])),
    within_one_n = sum(abs(pair[[1]] - pair[[2]]) <= 1)
  )
}

agreement <- bind_rows(agreement)
write_csv(agreement, file.path(RESULT_DIR, "agreement.csv"))

# 2. Estimate temporal variation in human-minus-model differences ------------
# Rater is a fixed effect; passage accounts for the two ratings of each text.

long <- bind_rows(
  ratings %>% mutate(rater = "rater1", human_level = rater1),
  ratings %>% mutate(rater = "rater2", human_level = rater2)
) %>%
  mutate(
    difference = human_level - llm_level,
    difference_z = as.numeric(scale(difference)),
    year_z = as.numeric(scale(publication_year)),
    model_level = factor(llm_level),
    rater = factor(rater),
    passage = factor(rater_item_id)
  )

discrepancy_fit <- lmerTest::lmer(
  difference_z ~ year_z + model_level + rater + (1 | passage),
  data = long,
  REML = TRUE
)
ct <- coef(summary(discrepancy_fit))
df_year <- ct["year_z", "df"]
b <- ct["year_z", "Estimate"]
se <- ct["year_z", "Std. Error"]
conversion <- sd(long$difference) / sd(long$publication_year) * 100

year_result <- tibble(
  n_ratings = nrow(long),
  n_passages = n_distinct(long$passage),
  beta = b,
  beta_ci_low = b - qt(0.975, df_year) * se,
  beta_ci_high = b + qt(0.975, df_year) * se,
  b_difference_levels_per_century = b * conversion,
  b_ci_low = (b - qt(0.975, df_year) * se) * conversion,
  b_ci_high = (b + qt(0.975, df_year) * se) * conversion,
  df = df_year,
  p_value = ct["year_z", "Pr(>|t|)"],
  confidence_interval = "t Wald, Satterthwaite df",
  p_adjustment = "none; one Chinese test",
  sign = "human minus model; positive = model lower than human"
)
write_csv(year_result, file.path(RESULT_DIR, "signed_discrepancy_year_effect.csv"))

diagnostics <- tibble(
  model = "human_discrepancy",
  n_observations = nobs(discrepancy_fit),
  singular = isSingular(discrepancy_fit),
  convergence_message = paste(
    discrepancy_fit@optinfo$conv$lme4$messages,
    collapse = " | "
  )
)

# 3. Summarize rating differences by historical period and register ----------

ratings <- ratings %>%
  mutate(
    difference = mean_human - llm_level,
    historical_period = factor(
      historical_period,
      levels = c("魏晋南北朝", "隋唐五代", "宋元", "明", "清", "民国")
    )
  )

period_summary <- ratings %>%
  group_by(historical_period) %>%
  summarise(
    n_passages = n(),
    n_works = n_distinct(work_id),
    year_min = min(publication_year),
    year_max = max(publication_year),
    mean_human = mean(mean_human),
    mean_model = mean(llm_level),
    mean_human_minus_model = mean(difference),
    model_higher_n = sum(difference < 0),
    equal_n = sum(difference == 0),
    model_lower_n = sum(difference > 0),
    .groups = "drop"
  )

work_register <- read_csv(REGISTER_PATH, show_col_types = FALSE) %>%
  mutate(
    register = recode(
      register,
      classical = "文言",
      vernacular = "白话",
      mixed = "混合"
    )
  )

register_summary <- ratings %>%
  left_join(work_register, by = "work_id", relationship = "many-to-one") %>%
  group_by(register) %>%
  summarise(
    n_passages = n(),
    mean_human = mean(mean_human),
    mean_model = mean(llm_level),
    mean_human_minus_model = mean(difference),
    .groups = "drop"
  )

write_csv(period_summary, file.path(RESULT_DIR, "human_period_descriptives.csv"))
write_csv(register_summary, file.path(RESULT_DIR, "human_register_descriptives.csv"))
write_csv(ratings, file.path(RESULT_DIR, "paired_ratings_with_differences.csv"))

stopifnot(
  !any(diagnostics$singular),
  all(diagnostics$convergence_message == "")
)
write_csv(diagnostics, file.path(RESULT_DIR, "model_diagnostics.csv"))
saveRDS(
  list(human_discrepancy = discrepancy_fit),
  file.path(RESULT_DIR, "models.rds")
)
capture.output(sessionInfo(), file = file.path(RESULT_DIR, "session_info.txt"))

print(agreement, width = Inf)
print(year_result, width = Inf)
print(period_summary, width = Inf)
print(register_summary, width = Inf)
