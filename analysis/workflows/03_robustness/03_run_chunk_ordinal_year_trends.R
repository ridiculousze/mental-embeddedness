# Chunk-level historical associations in ordinal mental-state depth.
#
# 1. Count all observed chunk depths within chapters.
# 2. Fit cumulative-logit models with work and nested chapter intercepts.
# 3. Summarize odds ratios per century and model convergence.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"
groundhog.library(
  c("readr", "dplyr", "stringi", "ordinal"),
  GROUNDHOG_DATE
)
groundhog::show_startup()

Sys.setlocale("LC_CTYPE", "en_US.UTF-8")

CHAPTER_DATA_PATH <- file.path("data", "chapters.csv")
CHUNK_PATH_PREFIX <- "data/semantic_context/"
RESULT_DIR <- file.path(
  "analysis", "results", "03_robustness", "04_chunk_ordinal_year_trends"
)
dir.create(RESULT_DIR, recursive = TRUE, showWarnings = FALSE)

# 1. Retain all observed depth categories, including zero and depths above five

chapter_source <- read_csv(CHAPTER_DATA_PATH, show_col_types = FALSE) %>%
  mutate(chapter_index = row_number())
year_results <- list()
coverage_results <- list()
diagnostic_results <- list()

for (language_name in c("english", "french", "chinese")) {
  chapters <- chapter_source %>% filter(language == language_name)
  chunks <- read_csv(
    paste0(
      CHUNK_PATH_PREFIX, language_name,
      "_annotated_chunks_tom_level_cooperation_deception.csv.gz"
    ),
    col_select = c(language, batch_id, sample_id, chunk_id, chunk_max_tom),
    show_col_types = FALSE
  ) %>%
    inner_join(
      chapters %>% select(language, batch_id, sample_id, chapter_index),
      by = c("language", "batch_id", "sample_id"),
      relationship = "many-to-one"
    ) %>%
    select(chapter_index, chunk_id, chunk_max_tom)

  stopifnot(nrow(distinct(chunks, chapter_index, chunk_id)) == nrow(chunks))
  chapter_audit <- chunks %>%
    group_by(chapter_index) %>%
    summarise(
      reconstructed_n = n(),
      reconstructed_max = max(chunk_max_tom),
      .groups = "drop"
    )
  verified_chapters <- chapters %>%
    left_join(chapter_audit, by = "chapter_index", relationship = "one-to-one")
  stopifnot(
    all(verified_chapters$n_chunks_with_tom == verified_chapters$reconstructed_n),
    all(verified_chapters$tom_level_chapter_max == verified_chapters$reconstructed_max)
  )

  year_center <- chunks %>%
    left_join(
      chapters %>% select(chapter_index, year),
      by = "chapter_index",
      relationship = "many-to-one"
    ) %>%
    pull(year) %>%
    mean()

  # Frequency weights give each original chunk one contribution to the likelihood.
  depth_counts <- chunks %>%
    count(chapter_index, chunk_max_tom, name = "n_at_depth") %>%
    left_join(
      chapters %>% select(chapter_index, work_id, relative_path, year),
      by = "chapter_index",
      relationship = "many-to-one"
    ) %>%
    mutate(
      depth_ordered = ordered(chunk_max_tom, levels = sort(unique(chunk_max_tom))),
      # Sparse factorization depends on the order of the random-effect levels.
      work_id = factor(work_id, levels = stri_sort(unique(work_id), locale = "en_US")),
      chapter_key = factor(
        relative_path,
        levels = stri_sort(unique(relative_path), locale = "en_US")
      ),
      year_century = (year - year_center) / 100
    )

  coverage <- data.frame(
    language = language_name,
    n_chunks = sum(depth_counts$n_at_depth),
    n_chapters = n_distinct(depth_counts$chapter_index),
    n_works = n_distinct(depth_counts$work_id),
    n_levels = n_distinct(depth_counts$chunk_max_tom),
    min_depth = min(depth_counts$chunk_max_tom),
    max_depth = max(depth_counts$chunk_max_tom),
    min_year = min(depth_counts$year),
    max_year = max(depth_counts$year)
  )
  coverage_results[[language_name]] <- coverage

  # 2. Initialize fixed effects with a marginal fit, then estimate both
  # random intercepts using sparse-matrix Laplace integration.

  initial_fit <- clm(
    depth_ordered ~ year_century,
    data = depth_counts,
    weights = n_at_depth,
    link = "logit",
    threshold = "flexible"
  )
  initial_start <- list(c(initial_fit$alpha, initial_fit$beta), c(.3, .3))
  message("Fitting ordinal model: ", language_name, " at ", Sys.time())
  fit <- clmm(
    depth_ordered ~ year_century + (1 | work_id) + (1 | chapter_key),
    data = depth_counts,
    weights = n_at_depth,
    start = initial_start,
    link = "logit",
    threshold = "flexible",
    Hess = TRUE,
    nAGQ = 1L,
    control = clmm.control(
      method = "nlminb",
      useMatrix = TRUE,
      maxIter = 100L,
      gradTol = if (language_name == "french") 1e-5 else 1e-4,
      eval.max = 2000L,
      iter.max = 500L,
      rel.tol = 1e-10,
      diff.g = 1e-10
    )
  )

  # 3. Express the common year slope as a conditional odds ratio per century.

  coefficient <- coef(summary(fit))["year_century", ]
  year_results[[language_name]] <- data.frame(
    language = language_name,
    log_odds_per_century = coefficient["Estimate"],
    std_error = coefficient["Std. Error"],
    z_value = coefficient["z value"],
    p_value = coefficient["Pr(>|z|)"],
    odds_ratio_per_century = exp(coefficient["Estimate"]),
    odds_ratio_ci_lower = exp(
      coefficient["Estimate"] - qnorm(.975) * coefficient["Std. Error"]
    ),
    odds_ratio_ci_upper = exp(
      coefficient["Estimate"] + qnorm(.975) * coefficient["Std. Error"]
    ),
    n_chunks = coverage$n_chunks,
    n_chapters = coverage$n_chapters,
    n_works = coverage$n_works,
    n_levels = coverage$n_levels,
    estimator = "ML, Laplace; proportional-odds ordinal mixed model"
  )

  hessian_values <- eigen(
    fit$Hessian,
    symmetric = TRUE,
    only.values = TRUE
  )$values
  newton_step <- solve(fit$Hessian, fit$gradient)
  parameter_se <- sqrt(diag(solve(fit$Hessian)))
  diagnostic_results[[language_name]] <- data.frame(
    language = language_name,
    optimizer_code = fit$optRes$convergence,
    optimizer_message = fit$optRes$message,
    min_hessian_eigenvalue = min(hessian_values),
    max_abs_gradient = max(abs(fit$gradient)),
    max_abs_newton_step_in_se = max(abs(newton_step / parameter_se))
  )
  stopifnot(fit$optRes$convergence == 0, min(hessian_values) > 0)

  write_csv(bind_rows(year_results), file.path(RESULT_DIR, "year_effects.csv"))
  write_csv(bind_rows(coverage_results), file.path(RESULT_DIR, "sample_coverage.csv"))
  write_csv(bind_rows(diagnostic_results), file.path(RESULT_DIR, "model_diagnostics.csv"))
}

capture.output(sessionInfo(), file = file.path(RESULT_DIR, "session_info.txt"))
print(bind_rows(year_results))
