# Show how chunk size and prompt structure alter matched chapter maxima.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library(
  c("tidyverse", "ragg", "svglite"),
  GROUNDHOG_DATE
)
groundhog::show_startup()

try(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"), silent = TRUE)

source("analysis/shared/R/themes.R")

INPUT_PATH <- file.path("data", "robustness", "chapter_max_analysis_data.csv")
OUTPUT_DIR <- file.path("analysis", "results",
  "06_figures_and_tables", "supplement_figure", "09_chunk_prompt_sensitivity"
)
FIGURE_DIR <- OUTPUT_DIR
SOURCE_DATA_DIR <- file.path(OUTPUT_DIR, "source_data")

dir.create(FIGURE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(SOURCE_DATA_DIR, recursive = TRUE, showWarnings = FALSE)
BASELINE_CONDITION <- "baseline_chunk500_prompt1"
COMPARISON_LEVELS <- c(
  "chunk250_prompt1",
  "chunk1000_prompt1",
  "chunk500_prompt2_deepest"
)
COMPARISON_LABELS <- c(
  chunk250_prompt1 = "a   ≈250-unit chunks",
  chunk1000_prompt1 = "b   ≈1,000-unit chunks",
  chunk500_prompt2_deepest = "c   Deepest-only prompt"
)
LANGUAGE_LEVELS <- c("English", "French", "Chinese")
LANGUAGE_LABELS <- c(
  english = "English",
  french = "French",
  chinese = "Chinese"
)
EXPECTED_MATCHED_COUNTS <- c(
  English = 1000L,
  French = 1000L,
  Chinese = 999L
)
DISPLAY_LEVEL_MAX <- 5

analysis_data <- read_csv(INPUT_PATH, show_col_types = FALSE) %>%
  transmute(
    language = recode(language, !!!LANGUAGE_LABELS),
    condition = as.character(condition),
    sample_id = as.character(sample_id),
    chapter_max_raw = as.numeric(tom_level_chapter_max)
  ) %>%
  filter(
    language %in% LANGUAGE_LEVELS,
    condition %in% c(BASELINE_CONDITION, COMPARISON_LEVELS),
    !is.na(sample_id),
    is.finite(chapter_max_raw)
  )

duplicate_keys <- analysis_data %>%
  count(language, condition, sample_id) %>%
  filter(n != 1)
if (nrow(duplicate_keys) > 0) {
  stop("Expected one chapter maximum per language, condition, and sample ID.")
}

baseline <- analysis_data %>%
  filter(condition == BASELINE_CONDITION) %>%
  select(
    language,
    sample_id,
    baseline_raw = chapter_max_raw
  )

matched_chapters <- analysis_data %>%
  filter(condition %in% COMPARISON_LEVELS) %>%
  select(
    language,
    condition,
    sample_id,
    perturbed_raw = chapter_max_raw
  ) %>%
  inner_join(baseline, by = c("language", "sample_id")) %>%
  mutate(
    baseline_level = pmin(baseline_raw, DISPLAY_LEVEL_MAX),
    perturbed_level = pmin(perturbed_raw, DISPLAY_LEVEL_MAX),
    level_change = perturbed_level - baseline_level,
    language = factor(language, levels = LANGUAGE_LEVELS),
    comparison = factor(
      unname(COMPARISON_LABELS[condition]),
      levels = unname(COMPARISON_LABELS[COMPARISON_LEVELS])
    )
  )

matched_counts <- matched_chapters %>%
  count(language, condition) %>%
  mutate(language = as.character(language))
if (any(matched_counts$n != EXPECTED_MATCHED_COUNTS[matched_counts$language])) {
  stop("Matched chapter counts do not match the expected validation samples.")
}

agreement_cells <- matched_chapters %>%
  count(
    language,
    comparison,
    condition,
    baseline_level,
    perturbed_level,
    name = "n_chapters"
  ) %>%
  arrange(comparison, language, baseline_level, perturbed_level)

agreement_statistics <- read_csv(
  "analysis/results/03_robustness/02_chunk_prompt_sensitivity/agreement_with_baseline.csv",
  show_col_types = FALSE
) %>%
  mutate(
    language = factor(recode(language, !!!LANGUAGE_LABELS), levels = LANGUAGE_LEVELS),
    comparison = factor(unname(COMPARISON_LABELS[condition]),
      levels = unname(COMPARISON_LABELS[COMPARISON_LEVELS]))
  ) %>%
  mutate(
    annotation = sprintf(
      "Spearman’s ρ %.2f  |  exact %.0f%%\nwithin 1 level %.0f%%  |  mean change %+.2f",
      spearman_rho,
      100 * exact_agreement,
      100 * within_one_level_agreement,
      mean_level_change
    ),
    annotation_x = 0.10,
    annotation_y = 4.88
  ) %>%
  arrange(comparison, language)

write_csv(
  matched_chapters %>%
    mutate(
      language = as.character(language),
      comparison = as.character(comparison)
    ),
  file.path(
    SOURCE_DATA_DIR,
    "supp_figure_s09_matched_chapter_levels.csv"
  )
)
write_csv(
  agreement_cells %>%
    mutate(
      language = as.character(language),
      comparison = as.character(comparison)
    ),
  file.path(
    SOURCE_DATA_DIR,
    "supp_figure_s09_agreement_cells.csv"
  )
)
write_csv(
  agreement_statistics %>%
    select(-annotation_x, -annotation_y) %>%
    mutate(
      language = as.character(language),
      comparison = as.character(comparison)
    ),
  file.path(
    SOURCE_DATA_DIR,
    "supp_figure_s09_agreement_statistics.csv"
  )
)

panel_theme <- theme_manuscript(base_size = 7.1, base_family = "Helvetica") +
  theme(
    panel.grid.major = element_line(color = "#E7EAEC", linewidth = 0.26),
    panel.grid.minor = element_blank(),
    axis.line = element_line(color = "#30353A", linewidth = 0.32),
    axis.ticks = element_line(color = "#30353A", linewidth = 0.30),
    axis.text = element_text(color = "#30353A", size = 6.7),
    axis.title = element_text(color = "#25292C", size = 7.5),
    strip.background = element_blank(),
    strip.text.x = element_text(
      color = "#25292C",
      size = 7.7,
      face = "bold",
      margin = margin(b = 3.5)
    ),
    strip.text.y.left = element_text(
      color = "#25292C",
      size = 7.2,
      face = "bold",
      angle = 0,
      hjust = 1,
      margin = margin(r = 3.5)
    ),
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.title = element_text(size = 6.8),
    legend.text = element_text(size = 6.5),
    legend.key.width = grid::unit(7, "mm"),
    legend.margin = margin(t = -1, b = 0),
    legend.box.margin = margin(t = -2),
    panel.spacing.x = grid::unit(4.5, "mm"),
    panel.spacing.y = grid::unit(3.0, "mm"),
    plot.margin = margin(4, 6, 3, 4)
  )

figure_s09 <- ggplot(
  agreement_cells,
  aes(x = baseline_level, y = perturbed_level)
) +
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "#7B8388",
    linewidth = 0.38,
    linetype = "22"
  ) +
  geom_point(
    aes(size = n_chapters, fill = language),
    shape = 21,
    color = "white",
    stroke = 0.24,
    alpha = 0.86
  ) +
  geom_label(
    data = agreement_statistics,
    aes(
      x = annotation_x,
      y = annotation_y,
      label = annotation
    ),
    inherit.aes = FALSE,
    hjust = 0,
    vjust = 1,
    size = 1.96,
    lineheight = 1.02,
    label.padding = grid::unit(0.08, "lines"),
    label.r = grid::unit(0, "lines"),
    linewidth = 0,
    fill = "white",
    color = "#30353A"
  ) +
  facet_grid(
    rows = vars(language),
    cols = vars(comparison),
    switch = "y"
  ) +
  scale_fill_manual(
    values = FIGURE_LANGUAGE_COLORS,
    guide = "none"
  ) +
  scale_size_area(
    name = "Matched chapters, n",
    max_size = 6.5,
    breaks = c(25, 100, 300),
    limits = c(1, max(agreement_cells$n_chapters))
  ) +
  scale_x_continuous(
    breaks = 0:5,
    labels = c("0", "1", "2", "3", "4", "5+"),
    limits = c(-0.10, 5.10),
    expand = expansion(mult = 0)
  ) +
  scale_y_continuous(
    breaks = 0:5,
    labels = c("0", "1", "2", "3", "4", "5+"),
    limits = c(-0.10, 5.10),
    expand = expansion(mult = 0)
  ) +
  coord_fixed(clip = "off") +
  labs(
    x = "Baseline mental-state level",
    y = "Perturbed-condition mental-state level"
  ) +
  guides(
    size = guide_legend(
      title.position = "left",
      title.hjust = 0.5,
      nrow = 1,
      byrow = TRUE,
      override.aes = list(
        shape = 21,
        fill = "#727B80",
        color = "white",
        alpha = 0.86
      )
    )
  ) +
  panel_theme

figure_stem <- file.path(
  FIGURE_DIR,
  "supp_figure_s09_chunk_prompt_sensitivity"
)
save_manuscript_plot(
  figure_s09,
  figure_stem,
  width_mm = 183,
  height_mm = 157,
  dpi = 600,
  unicode_pdf = TRUE
)

message("Chunk-size and prompt-sensitivity figure complete.")
message("Saved files under: ", FIGURE_DIR)
