# Compare model predictions across the three versions of the Whalen benchmark.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library(
  c("tidyverse", "ragg", "svglite"),
  GROUNDHOG_DATE
)
groundhog::show_startup()


WHALEN_TABLE_DIR <- file.path("analysis", "results",
  "01_measure_validation", "01_whalen_benchmark"
)
OUTPUT_DIR <- file.path("analysis", "results",
  "06_figures_and_tables", "supplement_figure", "03_whalen_benchmark"
)
FIGURE_DIR <- OUTPUT_DIR
SOURCE_DATA_DIR <- file.path(OUTPUT_DIR, "source_data")

dir.create(FIGURE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(SOURCE_DATA_DIR, recursive = TRUE, showWarnings = FALSE)
LANGUAGE_COLORS <- c(
  English = "#3182bd",
  French = "#31a354",
  Chinese = "#e6550d"
)

item_summary <- read_csv(
  file.path(WHALEN_TABLE_DIR, "whalen_item_summary.csv"),
  show_col_types = FALSE
)

level_summary <- read_csv(
  file.path(WHALEN_TABLE_DIR, "whalen_level_summary.csv"),
  show_col_types = FALSE
)

language_items <- item_summary %>%
  filter(validation_type == "translated_version") %>%
  rename(language = condition) %>%
  mutate(language = factor(language, levels = names(LANGUAGE_COLORS)))

language_levels <- level_summary %>%
  filter(validation_type == "translated_version") %>%
  rename(language = condition) %>%
  mutate(language = factor(language, levels = names(LANGUAGE_COLORS)))

# Plot item scores and level means for the English originals
# and the French and Chinese translations.
supp_figure_s03 <- ggplot() +
  geom_abline(
    intercept = 0,
    slope = 1,
    colour = "grey82",
    linewidth = 0.38
  ) +
  geom_point(
    data = language_items,
    aes(
      x = ground_truth_level,
      y = mean_predicted_level,
      colour = language
    ),
    position = position_jitter(width = 0.09, height = 0, seed = 42),
    alpha = 0.38,
    size = 1.25
  ) +
  geom_errorbar(
    data = language_levels,
    aes(
      x = ground_truth_level,
      ymin = mean_predicted - sd_predicted,
      ymax = mean_predicted + sd_predicted,
      colour = language
    ),
    width = 0.09,
    linewidth = 0.42
  ) +
  geom_line(
    data = language_levels,
    aes(
      x = ground_truth_level,
      y = mean_predicted,
      colour = language,
      group = language
    ),
    linewidth = 0.72
  ) +
  geom_point(
    data = language_levels,
    aes(
      x = ground_truth_level,
      y = mean_predicted,
      colour = language
    ),
    size = 1.9
  ) +
  facet_wrap(~ language, nrow = 1) +
  scale_colour_manual(values = LANGUAGE_COLORS, guide = "none") +
  scale_x_continuous(breaks = 0:5) +
  scale_y_continuous(
    breaks = 0:7,
    limits = c(0, 7),
    expand = expansion(mult = c(0.01, 0.02))
  ) +
  labs(
    x = "Benchmark mental-state level",
    y = "Predicted mental-state level"
  ) +
  theme_classic(base_size = 7.5, base_family = "Helvetica") +
  theme(
    axis.line = element_line(linewidth = 0.35, colour = "black"),
    axis.ticks = element_line(linewidth = 0.35, colour = "black"),
    axis.title = element_text(size = 7.8),
    axis.text = element_text(size = 7.1),
    strip.background = element_blank(),
    strip.text = element_text(size = 8.1, face = "bold"),
    panel.spacing = unit(9, "points"),
    plot.margin = margin(5, 5, 5, 5)
  )

figure_stem <- file.path(
  FIGURE_DIR,
  "supp_figure_s03_whalen_benchmark"
)
figure_width <- 183 / 25.4
figure_height <- 78 / 25.4

ggsave(
  paste0(figure_stem, ".pdf"),
  supp_figure_s03,
  width = figure_width,
  height = figure_height,
  device = grDevices::pdf,
  family = "Helvetica"
)
ggsave(
  paste0(figure_stem, ".svg"),
  supp_figure_s03,
  width = figure_width,
  height = figure_height,
  device = svglite::svglite
)
ggsave(
  paste0(figure_stem, ".png"),
  supp_figure_s03,
  width = figure_width,
  height = figure_height,
  dpi = 600,
  device = ragg::agg_png
)
ggsave(
  paste0(figure_stem, ".tiff"),
  supp_figure_s03,
  width = figure_width,
  height = figure_height,
  dpi = 600,
  compression = "lzw",
  device = ragg::agg_tiff
)

write_csv(
  language_items %>% mutate(language = as.character(language)),
  file.path(SOURCE_DATA_DIR, "supp_figure_s03_item_means.csv")
)
write_csv(
  language_levels %>% mutate(language = as.character(language)),
  file.path(SOURCE_DATA_DIR, "supp_figure_s03_level_summaries.csv")
)
