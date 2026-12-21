# Compare mental embeddedness across narrative orientations after adjustment for year.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library(
  c(
    "tidyverse", "patchwork", "ragg",
    "svglite"
  ),
  GROUNDHOG_DATE
)
groundhog::show_startup()

try(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"), silent = TRUE)

source("analysis/shared/R/themes.R")

INPUT_PATH <- file.path(
  "analysis", "results", "01_measure_validation", "04_genre_validation",
  "year_adjusted_orientation_contrasts.rds"
)
OUTPUT_DIR <- file.path("analysis", "results",
  "06_figures_and_tables", "supplement_figure", "05_genre_year_adjustment"
)
FIGURE_DIR <- OUTPUT_DIR
SOURCE_DATA_DIR <- file.path(OUTPUT_DIR, "source_data")

dir.create(FIGURE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(SOURCE_DATA_DIR, recursive = TRUE, showWarnings = FALSE)
LANGUAGE_LEVELS <- c("English", "French", "Chinese")
GENRE_COLORS <- FIGURE_GENRE_COLORS

orientation_results <- readRDS(INPUT_PATH)
adjusted_means <- orientation_results$means
sample_summary <- orientation_results$sample
model_coefficients <- orientation_results$coefficients

adjusted_contrasts <- model_coefficients %>%
  filter(term == "genreSocial/psychological") %>%
  transmute(
    language = factor(language, levels = rev(LANGUAGE_LEVELS)),
    contrast = "Social/psychological - Action/event-driven",
    adjusted_difference = estimate,
    std_error,
    df,
    ci_lower = estimate - 1.96 * std_error,
    ci_upper = estimate + 1.96 * std_error,
    test_statistic = t_value,
    p_value,
    p_value_fdr,
    significance = case_when(
      p_value_fdr < 0.001 ~ "***",
      p_value_fdr < 0.01 ~ "**",
      p_value_fdr < 0.05 ~ "*",
      TRUE ~ "ns"
    )
  )

write_csv(
  adjusted_means %>%
    mutate(language = as.character(language), genre = as.character(genre)),
  file.path(SOURCE_DATA_DIR, "supp_figure_s05_adjusted_means.csv")
)
write_csv(
  adjusted_contrasts %>%
    mutate(language = as.character(language)),
  file.path(SOURCE_DATA_DIR, "supp_figure_s05_adjusted_contrasts.csv")
)
write_csv(
  sample_summary %>%
    mutate(language = as.character(language), genre = as.character(genre)),
  file.path(SOURCE_DATA_DIR, "supp_figure_s05_sample_summary.csv")
)
write_csv(
  model_coefficients,
  file.path(SOURCE_DATA_DIR, "supp_figure_s05_model_coefficients.csv")
)

base_theme <- theme_manuscript(base_size = 8.0, base_family = "Helvetica") +
  theme(
    axis.text = element_text(color = "#25292C", size = 7.5),
    axis.title = element_text(color = "#25292C", size = 8.0),
    legend.position = "none",
    panel.grid.major.x = element_line(color = "#E5E7E8", linewidth = 0.3),
    plot.margin = margin(5, 7, 4, 5)
  )

means_plot <- ggplot(
  adjusted_means,
  aes(x = adjusted_mean, y = genre, color = genre)
) +
  geom_errorbar(
    aes(xmin = ci_lower, xmax = ci_upper),
    orientation = "y",
    width = 0,
    linewidth = 0.75
  ) +
  geom_point(
    aes(fill = genre),
    shape = 21,
    size = 2.65,
    stroke = 0.45,
    color = "white"
  ) +
  facet_grid(
    rows = vars(language),
    switch = "y"
  ) +
  scale_color_manual(values = GENRE_COLORS) +
  scale_fill_manual(values = GENRE_COLORS) +
  scale_x_continuous(
    limits = c(1.65, 2.28),
    breaks = seq(1.7, 2.2, by = 0.1),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  labs(
    x = "Mental-state level",
    y = NULL
  ) +
  base_theme +
  theme(
    strip.placement = "outside",
    strip.text.y.left = element_text(
      face = "bold", size = 8.3, angle = 0, hjust = 1
    ),
    axis.text.y = element_text(size = 7.8),
    panel.spacing.y = unit(7, "pt")
  )

contrast_plot <- ggplot(
  adjusted_contrasts,
  aes(x = adjusted_difference, y = language)
) +
  geom_vline(
    xintercept = 0,
    color = "#9DA4A8",
    linewidth = 0.45,
    linetype = "dashed"
  ) +
  geom_errorbar(
    aes(xmin = ci_lower, xmax = ci_upper),
    orientation = "y",
    width = 0,
    linewidth = 0.65,
    color = "#666E73"
  ) +
  geom_point(
    shape = 21,
    size = 2.75,
    stroke = 0.45,
    fill = GENRE_COLORS[["Social/psychological"]],
    color = "white"
  ) +
  geom_text(
    aes(x = ci_upper + 0.012, label = significance),
    hjust = 0,
    vjust = 0.42,
    family = "Helvetica",
    fontface = "bold",
    size = 3.0,
    color = "#25292C"
  ) +
  scale_x_continuous(
    limits = c(-0.02, 0.25),
    breaks = c(0, 0.1, 0.2),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  labs(
    x = "Mental-state-level difference",
    y = NULL
  ) +
  base_theme +
  theme(
    axis.text.y = element_text(face = "bold", size = 7.8),
    panel.grid.major.y = element_blank(),
    plot.margin = margin(5, 5, 4, 7)
  )

figure_s05 <- means_plot + contrast_plot +
  plot_layout(widths = c(1.55, 1.0)) +
  plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(size = 9.8, face = "bold"))

figure_stem <- file.path(
  FIGURE_DIR,
  "supp_figure_s05_genre_year_adjustment"
)
save_manuscript_plot(
  figure_s05,
  figure_stem,
  width_mm = 183,
  height_mm = 88,
  dpi = 600
)

message("Year-adjusted genre contrasts")
print(adjusted_contrasts)
message("Saved files under: ", FIGURE_DIR)
