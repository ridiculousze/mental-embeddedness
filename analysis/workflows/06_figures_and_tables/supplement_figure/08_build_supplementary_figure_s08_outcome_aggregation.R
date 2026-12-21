# Compare historical trajectories under alternative outcome and aggregation definitions.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library(
  c("tidyverse", "patchwork", "ragg", "svglite"),
  GROUNDHOG_DATE
)
groundhog::show_startup()

try(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"), silent = TRUE)

source("analysis/shared/R/themes.R")

TRAJECTORY_PATH <- file.path(
  "analysis", "results", "03_robustness", "01_outcome_aggregation",
  "alternative_trajectories.rds"
)
OUTPUT_DIR <- file.path("analysis", "results",
  "06_figures_and_tables", "supplement_figure", "08_outcome_aggregation"
)
FIGURE_DIR <- OUTPUT_DIR
SOURCE_DATA_DIR <- file.path(OUTPUT_DIR, "source_data")

dir.create(FIGURE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(SOURCE_DATA_DIR, recursive = TRUE, showWarnings = FALSE)
LANGUAGE_LEVELS <- c("English", "French", "Chinese")

X_LIMITS <- list(
  English = c(1450, 1950),
  French = c(1450, 1950),
  Chinese = c(275, 1950)
)
X_BREAKS <- list(
  English = c(1500, 1600, 1700, 1800, 1900),
  French = c(1500, 1600, 1700, 1800, 1900),
  Chinese = c(300, 600, 900, 1200, 1500, 1800)
)
Y_LIMITS <- list(
  chapter_mean = c(0.60, 1.25),
  work_mean = c(0.90, 2.60)
)
Y_BREAKS <- list(
  chapter_mean = c(0.6, 0.8, 1.0, 1.2),
  work_mean = c(1.0, 1.5, 2.0, 2.5)
)

trajectories <- readRDS(TRAJECTORY_PATH)
trajectory_predictions <- trajectories$predictions
observed_bins <- trajectories$bins
length_adjustments <- trajectories$length_adjustments

write_csv(
  trajectory_predictions,
  file.path(
    SOURCE_DATA_DIR,
    "supp_figure_s08_descriptive_trajectory_predictions.csv"
  )
)
write_csv(
  observed_bins,
  file.path(
    SOURCE_DATA_DIR,
    "supp_figure_s08_50year_observed_bins.csv"
  )
)
write_csv(
  length_adjustments,
  file.path(
    SOURCE_DATA_DIR,
    "supp_figure_s08_length_adjustments.csv"
  )
)

panel_theme <- theme_manuscript(base_size = 7.3, base_family = "Helvetica") +
  theme(
    panel.grid.major.y = element_line(color = "#ECEEEF", linewidth = 0.28),
    panel.grid.major.x = element_blank(),
    axis.text = element_text(color = "#25292C", size = 6.8),
    axis.title = element_text(color = "#25292C", size = 7.5),
    plot.title = element_text(size = 8.0, face = "bold"),
    plot.margin = margin(5, 6, 4, 6)
  )

build_panel <- function(
  outcome_name,
  language_name,
  show_y = TRUE,
  show_x_title = FALSE,
  panel_tag = NULL
) {
  colour <- FIGURE_LANGUAGE_COLORS[[language_name]]
  curve <- trajectory_predictions %>%
    filter(
      outcome_definition == outcome_name,
      language == language_name
    )
  points <- observed_bins %>%
    filter(
      outcome_definition == outcome_name,
      language == language_name
    )
  intervals <- points %>%
    filter(interval_displayed)
  mean_only_points <- points %>%
    filter(!interval_displayed)
  outcome_key <- if_else(
    outcome_name == "Chapter mean",
    "chapter_mean",
    "work_mean"
  )

  ggplot() +
    geom_line(
      data = curve,
      aes(x = year, y = fit),
      color = colour,
      linewidth = 0.50,
      alpha = 0.74
    ) +
    geom_errorbar(
      data = intervals,
      aes(x = bin_mid, ymin = ci_lower, ymax = ci_upper),
      width = 0,
      color = colour,
      linewidth = 0.30,
      alpha = 0.48
    ) +
    geom_point(
      data = intervals,
      aes(x = bin_mid, y = observed_mean, size = n_works),
      shape = 21,
      fill = "white",
      color = colour,
      stroke = 0.48,
      alpha = 0.98
    ) +
    geom_point(
      data = mean_only_points,
      aes(x = bin_mid, y = observed_mean, size = n_works),
      shape = 21,
      fill = colour,
      color = colour,
      stroke = 0.25,
      alpha = 0.48
    ) +
    scale_size_continuous(range = c(0.80, 2.25), guide = "none") +
    scale_x_continuous(
      limits = X_LIMITS[[language_name]],
      breaks = X_BREAKS[[language_name]],
      expand = expansion(mult = c(0.01, 0.01))
    ) +
    scale_y_continuous(
      breaks = Y_BREAKS[[outcome_key]],
      expand = expansion(mult = c(0, 0))
    ) +
    coord_cartesian(
      ylim = Y_LIMITS[[outcome_key]],
      clip = "off"
    ) +
    labs(
      x = if (show_x_title) "Publication or composition year" else NULL,
      y = if (show_y) {
        "Mental-state level"
      } else {
        NULL
      },
      title = if (outcome_name == "Chapter mean") language_name else NULL,
      tag = panel_tag
    ) +
    panel_theme +
    theme(
      plot.title = element_text(color = colour),
      axis.text.y = if (show_y) element_text() else element_blank(),
      axis.ticks.y = if (show_y) element_line(linewidth = 0.32) else element_blank(),
      axis.line.y = if (show_y) element_line(linewidth = 0.32) else element_blank()
    )
}

top_row <- build_panel("Chapter mean", "English", panel_tag = "a") |
  build_panel("Chapter mean", "French", show_y = FALSE) |
  build_panel("Chapter mean", "Chinese", show_y = FALSE)

bottom_row <- build_panel(
  "Work-level mean", "English", show_x_title = TRUE, panel_tag = "b"
) |
  build_panel(
    "Work-level mean", "French", show_y = FALSE, show_x_title = TRUE
  ) |
  build_panel(
    "Work-level mean", "Chinese", show_y = FALSE, show_x_title = TRUE
  )

figure_s08 <- (top_row / bottom_row) +
  plot_layout(heights = c(1, 1)) &
  theme(plot.tag = element_text(size = 9.4, face = "bold"))

figure_stem <- file.path(
  FIGURE_DIR,
  "supp_figure_s08_outcome_aggregation"
)
save_manuscript_plot(
  figure_s08,
  figure_stem,
  width_mm = 183,
  height_mm = 118,
  dpi = 600
)

message("Alternative-outcome trajectory figure complete.")
message("Saved files under: ", FIGURE_DIR)
