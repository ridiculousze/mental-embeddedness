# Visualize historical trends after adjustment for textual covariates.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library(
  c("tidyverse", "lmerTest", "ragg", "svglite"),
  GROUNDHOG_DATE
)
groundhog::show_startup()

try(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"), silent = TRUE)

source("analysis/shared/R/themes.R")

INPUT_PATH <- file.path("data", "chapters.csv")
MODEL_PATH <- file.path("analysis", "results",
  "02_historical_change", "02_controlled_models",
  "tom_year_syntax_social_lmer_models.rds"
)
OUTPUT_DIR <- file.path("analysis", "results",
  "06_figures_and_tables", "supplement_figure", "07_textual_adjustment"
)
FIGURE_DIR <- OUTPUT_DIR
SOURCE_DATA_DIR <- file.path(OUTPUT_DIR, "source_data")

dir.create(FIGURE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(SOURCE_DATA_DIR, recursive = TRUE, showWarnings = FALSE)
LANGUAGE_LEVELS <- c("English", "French", "Chinese")
LANGUAGE_LABELS <- c(
  english = "English",
  french = "French",
  chinese = "Chinese"
)
BIN_WIDTH <- 50

CONTROL_COLUMNS <- c(
  text_length = "scale(text_length)",
  mean_dependency_distance = "scale(mean_dependency_distance)",
  max_tree_depth = "scale(max_tree_depth)",
  avg_sentence_length = "scale(avg_sentence_length)",
  social_interaction_score_mean = "scale(social_interaction_score_mean)"
)

work_metadata <- read_csv(
  "data/works.csv", col_select = c(language, work_id, title),
  show_col_types = FALSE
)

chapter_data <- read_csv(INPUT_PATH, show_col_types = FALSE) %>%
  left_join(work_metadata, by = c("language", "work_id"), relationship = "many-to-one") %>%
  transmute(
    language_key = as.character(language),
    language = recode(language, !!!LANGUAGE_LABELS),
    work_id = as.character(work_id),
    title = as.character(title),
    year = as.numeric(year),
    chapter_max = as.numeric(tom_level_chapter_max),
    text_length = as.numeric(text_length),
    mean_dependency_distance = as.numeric(mean_dependency_distance),
    max_tree_depth = as.numeric(max_tree_depth),
    avg_sentence_length = as.numeric(avg_sentence_length),
    social_interaction_score_mean = as.numeric(social_interaction_score_mean)
  ) %>%
  filter(
    language %in% LANGUAGE_LEVELS,
    !is.na(work_id),
    is.finite(year),
    year >= 200,
    year <= 1950,
    if_all(
      all_of(c("chapter_max", names(CONTROL_COLUMNS))),
      is.finite
    )
  ) %>%
  mutate(language = factor(language, levels = LANGUAGE_LEVELS))

model_sets <- readRDS(MODEL_PATH)

summarize_scale <- function(x) {
  c(mean = mean(x), sd = sd(x))
}

fixed_prediction <- function(model, year_grid, scales, series_name) {
  beta <- lme4::fixef(model)
  variance <- as.matrix(vcov(model))
  year_z <- (year_grid - scales[["year_mean"]]) / scales[["year_sd"]]

  design <- matrix(
    0,
    nrow = length(year_grid),
    ncol = length(beta),
    dimnames = list(NULL, names(beta))
  )
  design[, "(Intercept)"] <- 1
  design[, "scale(year)"] <- year_z

  fit_z <- as.numeric(design %*% beta)
  se_z <- sqrt(rowSums((design %*% variance) * design))

  tibble(
    year = year_grid,
    series = series_name,
    fit = scales[["outcome_mean"]] + scales[["outcome_sd"]] * fit_z,
    standard_error = scales[["outcome_sd"]] * se_z,
    lower = fit - 1.96 * standard_error,
    upper = fit + 1.96 * standard_error
  )
}

build_language_display <- function(language_name) {
  language_key <- tolower(language_name)
  data_language <- chapter_data %>%
    filter(language == language_name)
  model_set <- model_sets[[language_key]]

  if (is.null(model_set)) {
    stop("No stored controlled model for ", language_name, ".")
  }
  if (
    nobs(model_set$baseline) != nrow(data_language) ||
      nobs(model_set$controlled) != nrow(data_language)
  ) {
    stop("Stored models and complete-case data differ for ", language_name, ".")
  }

  outcome_scale <- summarize_scale(data_language$chapter_max)
  year_scale <- summarize_scale(data_language$year)
  scales <- c(
    outcome_mean = outcome_scale[["mean"]],
    outcome_sd = outcome_scale[["sd"]],
    year_mean = year_scale[["mean"]],
    year_sd = year_scale[["sd"]]
  )

  standardized_controls <- map_dfc(
    names(CONTROL_COLUMNS),
    function(column_name) {
      values <- data_language[[column_name]]
      scale_values <- summarize_scale(values)
      tibble(
        !!paste0(column_name, "_z") :=
          (values - scale_values[["mean"]]) / scale_values[["sd"]]
      )
    }
  )
  data_language <- bind_cols(data_language, standardized_controls)

  controlled_beta <- lme4::fixef(model_set$controlled)
  adjustment_z <- rep(0, nrow(data_language))
  for (column_name in names(CONTROL_COLUMNS)) {
    adjustment_z <- adjustment_z +
      controlled_beta[[CONTROL_COLUMNS[[column_name]]]] *
      data_language[[paste0(column_name, "_z")]]
  }

  adjusted_chapters <- data_language %>%
    mutate(
      fully_adjusted_chapter_max =
        chapter_max - scales[["outcome_sd"]] * adjustment_z,
      bin_start = pmin(floor(year / BIN_WIDTH) * BIN_WIDTH, 1900),
      bin_mid = bin_start + BIN_WIDTH / 2
    )

  work_means <- adjusted_chapters %>%
    group_by(
      language,
      work_id,
      title,
      year,
      bin_start,
      bin_mid
    ) %>%
    summarise(
      n_chapters = n(),
      adjusted_work_mean = mean(fully_adjusted_chapter_max),
      .groups = "drop"
    )

  observed_bins <- work_means %>%
    group_by(language, bin_start, bin_mid) %>%
    summarise(
      n_works = n(),
      n_chapters = sum(n_chapters),
      observed_mean = mean(adjusted_work_mean),
      standard_error = if_else(
        n() > 1,
        sd(adjusted_work_mean) / sqrt(n()),
        NA_real_
      ),
      lower = observed_mean - 1.96 * standard_error,
      upper = observed_mean + 1.96 * standard_error,
      .groups = "drop"
    ) %>%
    mutate(display = n_works >= 3 & is.finite(standard_error))

  year_grid <- seq(
    min(data_language$year),
    max(data_language$year),
    length.out = 360
  )
  predictions <- bind_rows(
    fixed_prediction(
      model_set$controlled,
      year_grid,
      scales,
      "Full textual adjustment"
    ),
    fixed_prediction(
      model_set$baseline,
      year_grid,
      scales,
      "Length only"
    )
  ) %>%
    mutate(language = language_name)

  coefficient_table <- tibble(
    language = language_name,
    predictor = names(controlled_beta),
    standardized_coefficient = unname(controlled_beta),
    raw_outcome_change_per_sd =
      scales[["outcome_sd"]] * standardized_coefficient,
    outcome_mean = scales[["outcome_mean"]],
    outcome_sd = scales[["outcome_sd"]],
    year_mean = scales[["year_mean"]],
    year_sd = scales[["year_sd"]]
  )

  list(
    work_means = work_means,
    observed_bins = observed_bins,
    predictions = predictions,
    coefficients = coefficient_table
  )
}

language_outputs <- map(LANGUAGE_LEVELS, build_language_display)

adjusted_work_means <- map_dfr(language_outputs, "work_means") %>%
  mutate(language = factor(language, levels = LANGUAGE_LEVELS))
observed_bins <- map_dfr(language_outputs, "observed_bins") %>%
  mutate(language = factor(language, levels = LANGUAGE_LEVELS))
predictions <- map_dfr(language_outputs, "predictions") %>%
  mutate(
    language = factor(language, levels = LANGUAGE_LEVELS),
    series = factor(
      series,
      levels = c("Full textual adjustment", "Length only")
    )
  )
adjustment_coefficients <- map_dfr(language_outputs, "coefficients") %>%
  mutate(language = factor(language, levels = LANGUAGE_LEVELS))

write_csv(
  adjusted_work_means %>%
    mutate(language = as.character(language)),
  file.path(
    SOURCE_DATA_DIR,
    "supp_figure_s07_fully_adjusted_work_means.csv"
  )
)
write_csv(
  observed_bins %>%
    mutate(language = as.character(language)),
  file.path(
    SOURCE_DATA_DIR,
    "supp_figure_s07_50year_work_means.csv"
  )
)
write_csv(
  predictions %>%
    mutate(
      language = as.character(language),
      series = as.character(series)
    ),
  file.path(
    SOURCE_DATA_DIR,
    "supp_figure_s07_fitted_year_trends.csv"
  )
)
write_csv(
  adjustment_coefficients %>%
    mutate(language = as.character(language)),
  file.path(
    SOURCE_DATA_DIR,
    "supp_figure_s07_adjustment_coefficients.csv"
  )
)

display_bins <- observed_bins %>%
  filter(display)
controlled_predictions <- predictions %>%
  filter(series == "Full textual adjustment")

year_breaks <- function(limits) {
  if (min(limits) < 1000) {
    c(300, 600, 900, 1200, 1500, 1800)
  } else {
    c(1500, 1600, 1700, 1800, 1900)
  }
}

figure_s07 <- ggplot() +
  geom_ribbon(
    data = controlled_predictions,
    aes(
      x = year,
      ymin = lower,
      ymax = upper,
      fill = language
    ),
    alpha = 0.075,
    colour = NA,
    show.legend = FALSE
  ) +
  geom_line(
    data = predictions,
    aes(
      x = year,
      y = fit,
      colour = language,
      linetype = series,
      alpha = series
    ),
    linewidth = 0.58
  ) +
  geom_errorbar(
    data = display_bins,
    aes(
      x = bin_mid,
      ymin = lower,
      ymax = upper,
      colour = language
    ),
    width = 0,
    linewidth = 0.30,
    alpha = 0.48,
    show.legend = FALSE
  ) +
  geom_point(
    data = display_bins,
    aes(
      x = bin_mid,
      y = observed_mean,
      size = n_works,
      colour = language
    ),
    shape = 21,
    fill = "white",
    stroke = 0.46,
    alpha = 0.98,
    show.legend = c(size = TRUE, colour = FALSE)
  ) +
  facet_wrap(~language, nrow = 1, scales = "free_x") +
  scale_colour_manual(
    values = FIGURE_LANGUAGE_COLORS,
    guide = "none"
  ) +
  scale_fill_manual(
    values = FIGURE_LANGUAGE_COLORS,
    guide = "none"
  ) +
  scale_linetype_manual(
    name = NULL,
    values = c(
      "Full textual adjustment" = "solid",
      "Length only" = "32"
    ),
    labels = c(
      "Full textual adjustment" = "Fully adjusted",
      "Length only" = "Year + length"
    )
  ) +
  scale_alpha_manual(
    values = c(
      "Full textual adjustment" = 0.88,
      "Length only" = 0.34
    ),
    guide = "none"
  ) +
  scale_size_area(
    name = "No. works",
    max_size = 2.9,
    breaks = c(10, 50, 200)
  ) +
  scale_x_continuous(
    breaks = year_breaks,
    expand = expansion(mult = c(0.025, 0.025))
  ) +
  scale_y_continuous(
    breaks = c(1.0, 1.4, 1.8, 2.2, 2.6),
    expand = expansion(mult = c(0, 0))
  ) +
  coord_cartesian(ylim = c(0.90, 2.62), clip = "off") +
  labs(
    x = "Publication or composition year",
    y = "Mental-state level"
  ) +
  guides(
    linetype = guide_legend(
      order = 1,
      override.aes = list(
        colour = "#596268",
        alpha = c(0.90, 0.42),
        linewidth = 0.62
      )
    ),
    size = guide_legend(
      order = 2,
      title.position = "left",
      override.aes = list(
        shape = 21,
        fill = "white",
        colour = "#596268",
        alpha = 1
      )
    )
  ) +
  theme_manuscript(base_size = 7.2, base_family = "Helvetica") +
  theme(
    panel.grid.major.y = element_line(
      colour = "#E8EBED",
      linewidth = 0.27
    ),
    panel.grid.major.x = element_blank(),
    axis.text = element_text(colour = "#30353A", size = 6.7),
    axis.title = element_text(colour = "#25292C", size = 7.4),
    strip.text = element_text(size = 7.8, face = "bold"),
    panel.spacing.x = grid::unit(5.5, "mm"),
    legend.position = "top",
    legend.direction = "horizontal",
    legend.box = "horizontal",
    legend.justification = "center",
    legend.key.width = grid::unit(7, "mm"),
    legend.key.height = grid::unit(3.2, "mm"),
    legend.title = element_text(size = 6.7),
    legend.text = element_text(size = 6.5),
    legend.spacing.x = grid::unit(2.5, "mm"),
    plot.margin = margin(4, 6, 4, 6)
  )

figure_stem <- file.path(
  FIGURE_DIR,
  "supp_figure_s07_textual_adjustment"
)
save_manuscript_plot(
  figure_s07,
  figure_stem,
  width_mm = 183,
  height_mm = 78,
  dpi = 600
)

message("Textual-adjustment historical trend figure complete.")
message("Saved files under: ", FIGURE_DIR)
