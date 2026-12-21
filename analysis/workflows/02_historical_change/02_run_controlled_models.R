# Historical associations after social-interaction and syntax adjustment.
#
# 1. Select one complete-case sample per language.
# 2. Fit length-only, social, syntax, and jointly adjusted models.
# 3. Compare models and summarize their year and covariate estimates.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"
groundhog.library(c("tidyverse", "lmerTest"), GROUNDHOG_DATE)
groundhog::show_startup()

LANGUAGES <- c("chinese", "english", "french")

PRIMARY_DATA_PATH <- file.path(
  "data", "chapters.csv"
)
RESULT_DIR <- file.path(
  "analysis", "results", "02_historical_change", "02_controlled_models"
)
dir.create(RESULT_DIR, recursive = TRUE, showWarnings = FALSE)


# 1. Construct the shared complete-case controlled-model sample --------------

analysis_data <- read_csv(
  PRIMARY_DATA_PATH,
  show_col_types = FALSE
) %>%
  filter(
    !is.na(work_id), is.finite(year), is.finite(text_length),
    is.finite(tom_level_chapter_max), is.finite(mean_dependency_distance),
    is.finite(max_tree_depth), is.finite(avg_sentence_length),
    is.finite(social_interaction_score_mean)
  )
analysis_sample_coverage <- analysis_data %>%
  group_by(language) %>%
  summarise(
    n_chapters = n(),
    n_works = n_distinct(work_id),
    min_year = min(year),
    max_year = max(year),
    .groups = "drop"
  )

write_csv(
  analysis_sample_coverage,
  file.path(RESULT_DIR, "analysis_sample_coverage_by_language.csv")
)


# 2. Fit nested control models on the same complete-case sample --------------

language_data <- analysis_data %>%
  group_split(language)
names(language_data) <- map_chr(
  language_data,
  function(data) unique(data$language)
)

model_results <- imap(language_data, function(data, language) {
  baseline <- lmer(
    scale(tom_level_chapter_max) ~
      scale(year) +
      scale(text_length) +
      (1 | work_id),
    data = data,
    REML = FALSE
  )

  social_controlled <- lmer(
    scale(tom_level_chapter_max) ~
      scale(year) +
      scale(text_length) +
      scale(social_interaction_score_mean) +
      (1 | work_id),
    data = data,
    REML = FALSE
  )

  syntax_controlled <- lmer(
    scale(tom_level_chapter_max) ~
      scale(year) +
      scale(text_length) +
      scale(mean_dependency_distance) +
      scale(max_tree_depth) +
      scale(avg_sentence_length) +
      (1 | work_id),
    data = data,
    REML = FALSE
  )

  controlled <- lmer(
    scale(tom_level_chapter_max) ~
      scale(year) +
      scale(text_length) +
      scale(mean_dependency_distance) +
      scale(max_tree_depth) +
      scale(avg_sentence_length) +
      scale(social_interaction_score_mean) +
      (1 | work_id),
    data = data,
    REML = FALSE
  )

  writeLines(
    capture.output(summary(baseline)),
    file.path(
      RESULT_DIR,
      paste0("lmer_", language, "_baseline_year_text_length.txt")
    )
  )
  writeLines(
    capture.output(summary(controlled)),
    file.path(
      RESULT_DIR,
      paste0("lmer_", language, "_controlled_year_syntax_social.txt")
    )
  )
  writeLines(
    capture.output(anova(baseline, controlled)),
    file.path(
      RESULT_DIR,
      paste0("lmer_", language, "_baseline_vs_controlled.txt")
    )
  )

  list(
    baseline = baseline,
    social_controlled = social_controlled,
    syntax_controlled = syntax_controlled,
    controlled = controlled
  )
})

# 3. Compare fits and summarize fixed effects --------------------------------

model_comparisons <- imap_dfr(
  model_results,
  function(result, language) {
    comparison <- as.data.frame(anova(result$baseline, result$controlled))

    tibble(
      language,
      baseline_aic = AIC(result$baseline),
      controlled_aic = AIC(result$controlled),
      delta_aic = controlled_aic - baseline_aic,
      likelihood_ratio_chisq = comparison[["Chisq"]][[2]],
      likelihood_ratio_df = comparison[["Df"]][[2]],
      likelihood_ratio_p = comparison[["Pr(>Chisq)"]][[2]]
    )
  }
) %>%
  arrange(language)

year_effect_by_control_set <- imap_dfr(
  model_results,
  function(result, language) {
    imap_dfr(
      list(
        baseline_year_text_length = result$baseline,
        social_controlled = result$social_controlled,
        syntax_controlled = result$syntax_controlled,
        controlled_year_syntax_social = result$controlled
      ),
      function(model, model_name) {
        coefficient <- as.data.frame(coef(summary(model))) %>%
          rownames_to_column("term") %>%
          filter(term == "scale(year)")

        tibble(
          language,
          model = model_name,
          term = "year",
          estimate = coefficient$Estimate,
          std_error = coefficient$`Std. Error`,
          df = coefficient$df,
          t_value = coefficient$`t value`,
          p_value = coefficient$`Pr(>|t|)`,
          significant_p_lt_05 = p_value < 0.05
        )
      }
    )
  }
) %>%
  mutate(
    model = factor(
      model,
      levels = c(
        "baseline_year_text_length",
        "social_controlled",
        "syntax_controlled",
        "controlled_year_syntax_social"
      )
    )
  ) %>%
  arrange(language, model) %>%
  mutate(model = as.character(model))

control_scales <- analysis_data %>% group_by(language) %>%
  summarise(conversion = sd(tom_level_chapter_max) / sd(year) * 100, .groups = "drop")
year_effect_by_control_set <- year_effect_by_control_set %>%
  left_join(control_scales, by = "language", relationship = "many-to-one") %>%
  mutate(b_per_century = estimate * conversion,
    b_ci_lower = (estimate - 1.96 * std_error) * conversion,
    b_ci_upper = (estimate + 1.96 * std_error) * conversion) %>% select(-conversion)

year_effect_comparison <- year_effect_by_control_set %>%
  filter(
    model %in% c(
      "baseline_year_text_length",
      "controlled_year_syntax_social"
    )
  )

term_labels <- c(
  "scale(year)" = "Year",
  "scale(text_length)" = "Chapter length",
  "scale(social_interaction_score_mean)" = "Social interaction density",
  "scale(mean_dependency_distance)" = "Mean dependency distance",
  "scale(max_tree_depth)" = "Maximum dependency-tree depth",
  "scale(avg_sentence_length)" = "Mean sentence length"
)

controlled_fixed_effects <- imap_dfr(
  model_results,
  function(result, language) {
    as.data.frame(coef(summary(result$controlled))) %>%
      rownames_to_column("term") %>%
      filter(term %in% names(term_labels)) %>%
      transmute(
        language,
        term,
        predictor = unname(term_labels[term]),
        estimate = Estimate,
        std_error = `Std. Error`,
        df,
        t_value = `t value`,
        p_value = `Pr(>|t|)`,
        ci_lower = estimate - 1.96 * std_error,
        ci_upper = estimate + 1.96 * std_error
      )
  }
) %>%
  left_join(analysis_sample_coverage, by = "language") %>%
  mutate(
    language = factor(language, levels = c("english", "french", "chinese")),
    term = factor(term, levels = names(term_labels))
  ) %>%
  arrange(language, term) %>%
  mutate(
    language = as.character(language),
    term = as.character(term),
    p_value_fdr = {
      adjusted <- rep(NA_real_, n())
      focal <- predictor == "Year"
      adjusted[focal] <- p.adjust(p_value[focal], method = "BH")
      adjusted
    }
  )

write_csv(
  year_effect_comparison,
  file.path(RESULT_DIR, "year_effect_comparison.csv")
)
write_csv(
  year_effect_by_control_set,
  file.path(RESULT_DIR, "year_effect_by_control_set.csv")
)
write_csv(
  model_comparisons,
  file.path(RESULT_DIR, "model_comparisons.csv")
)
write_csv(
  controlled_fixed_effects,
  file.path(RESULT_DIR, "controlled_fixed_effects.csv")
)
saveRDS(
  model_results,
  file.path(RESULT_DIR, "tom_year_syntax_social_lmer_models.rds")
)

print(analysis_sample_coverage, n = Inf)
print(year_effect_by_control_set, n = Inf)
print(year_effect_comparison, n = Inf)
print(model_comparisons, n = Inf)
message("Controlled historical year-model analysis complete.")
message("Results: ", RESULT_DIR)
