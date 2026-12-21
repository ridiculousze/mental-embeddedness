# Historical distribution of the text represented in the primary analyses.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library(
  c("tidyverse", "patchwork", "ragg", "svglite"),
  GROUNDHOG_DATE
)
groundhog::show_startup()

source("analysis/shared/R/themes.R")

INPUT_PATH <- file.path("data", "chapters.csv")
OUTPUT_DIR <- file.path("analysis", "results",
  "06_figures_and_tables", "supplement_figure", "01_text_volume"
)
FIGURE_DIR <- OUTPUT_DIR
TABLE_DIR <- file.path(OUTPUT_DIR, "source_data")
dir.create(FIGURE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
LANGUAGE_LEVELS <- c("English", "French", "Chinese")
LANGUAGE_LABELS <- c(english = "English", french = "French", chinese = "Chinese")
BIN_WIDTH <- 50
FINAL_BIN_START <- 1900

chapter_data <- read_csv(INPUT_PATH, show_col_types = FALSE) %>%
  transmute(
    language = recode(language, !!!LANGUAGE_LABELS),
    work_id = as.character(work_id),
    year = as.numeric(year),
    text_length = as.numeric(text_length),
    text_length_unit = as.character(text_length_unit)
  ) %>%
  filter(
    language %in% LANGUAGE_LEVELS,
    !is.na(work_id),
    is.finite(year),
    year >= 200,
    year <= 1950,
    is.finite(text_length),
    text_length > 0
  ) %>%
  mutate(
    language = factor(language, levels = LANGUAGE_LEVELS),
    period_start = pmin(floor(year / BIN_WIDTH) * BIN_WIDTH, FINAL_BIN_START)
  )

period_volume <- chapter_data %>%
  group_by(language, period_start) %>%
  summarise(
    text_length_unit = first(text_length_unit),
    text_volume = sum(text_length),
    n_chapters = n(),
    n_works = n_distinct(work_id),
    .groups = "drop"
  ) %>%
  group_by(language) %>%
  complete(
    period_start = seq(min(period_start), max(period_start), by = BIN_WIDTH),
    fill = list(text_volume = 0, n_chapters = 0L, n_works = 0L)
  ) %>%
  fill(text_length_unit, .direction = "downup") %>%
  mutate(
    period_end = if_else(period_start == FINAL_BIN_START, 1950, period_start + 49),
    period_mid = period_start + BIN_WIDTH / 2,
    period_label = paste0(period_start, "-", period_end),
    log10_text_volume = if_else(text_volume > 0, log10(text_volume), NA_real_)
  ) %>%
  ungroup() %>%
  arrange(language, period_start)

language_totals <- chapter_data %>%
  group_by(language, text_length_unit) %>%
  summarise(
    total_text_volume = sum(text_length),
    n_chapters = n(),
    n_works = n_distinct(work_id),
    min_year = min(year),
    max_year = max(year),
    .groups = "drop"
  ) %>%
  mutate(
    total_label = case_when(
      text_length_unit == "hanzi" ~ paste0(
        scales::number(total_text_volume / 1e6, accuracy = 0.1),
        " million Han characters"
      ),
      TRUE ~ paste0(
        scales::number(total_text_volume / 1e6, accuracy = 0.1),
        " million words"
      )
    )
  )

write_csv(
  period_volume,
  file.path(TABLE_DIR, "supp_figure_s01_period_text_volume.csv")
)
write_csv(
  language_totals,
  file.path(TABLE_DIR, "supp_figure_s01_language_totals.csv")
)

YEAR_LIMITS <- list(
  English = c(1450, 1950),
  French = c(1500, 1950),
  Chinese = c(300, 1950)
)
YEAR_BREAKS <- list(
  English = seq(1500, 1900, by = 100),
  French = seq(1500, 1900, by = 100),
  Chinese = c(300, 600, 900, 1200, 1500, 1800)
)

coverage_theme <- theme_manuscript(base_size = 7.2) +
  theme(
    panel.grid.major.y = element_line(colour = "grey91", linewidth = 0.25),
    axis.line = element_line(colour = "grey25", linewidth = 0.32),
    plot.title = element_text(size = 8.2),
    plot.subtitle = element_text(size = 6.4, colour = "grey42"),
    plot.margin = margin(5, 6, 5, 6)
  )

coverage_panel <- function(language_name, show_y = TRUE) {
  panel_data <- period_volume %>%
    filter(language == language_name, is.finite(log10_text_volume))
  subtitle_text <- language_totals %>%
    filter(language == language_name) %>%
    pull(total_label)
  colour <- FIGURE_LANGUAGE_COLORS[[language_name]]

  ggplot(panel_data, aes(x = period_mid, y = text_volume)) +
    geom_segment(
      aes(xend = period_mid, y = 1e4, yend = text_volume),
      colour = colour,
      linewidth = 0.42,
      alpha = 0.52
    ) +
    geom_point(
      shape = 16,
      colour = colour,
      size = 1.65,
      alpha = 0.92
    ) +
    scale_x_continuous(
      limits = YEAR_LIMITS[[language_name]],
      breaks = YEAR_BREAKS[[language_name]],
      expand = expansion(mult = c(0.01, 0.01))
    ) +
    scale_y_log10(
      limits = c(1e4, 1e8),
      breaks = 10^(4:8),
      labels = c("10K", "100K", "1M", "10M", "100M"),
      expand = expansion(mult = c(0, 0.02))
    ) +
    labs(
      x = "Publication or composition year",
      y = if (show_y) "Text volume per 50-year period (log scale)" else NULL,
      title = language_name,
      subtitle = subtitle_text
    ) +
    coverage_theme +
    theme(
      plot.title = element_text(colour = colour),
      axis.text.y = if (show_y) element_text() else element_blank(),
      axis.ticks.y = if (show_y) element_line(linewidth = 0.32) else element_blank(),
      axis.line.y = if (show_y) element_line(linewidth = 0.32) else element_blank()
    )
}

figure <- (
  coverage_panel("English") |
    coverage_panel("French", show_y = FALSE)
) / coverage_panel("Chinese") +
  plot_layout(heights = c(1, 1.08))

save_manuscript_plot(
  figure,
  file.path(FIGURE_DIR, "supp_figure_s01_text_volume"),
  width_mm = 183,
  height_mm = 112,
  dpi = 600
)

message("Supplementary Figure S1 text-volume figure complete.")
