# Historical distributions of chapter and comparable-unit lengths.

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
  "06_figures_and_tables", "supplement_figure", "02_chapter_lengths"
)
FIGURE_DIR <- OUTPUT_DIR
SOURCE_DIR <- file.path(OUTPUT_DIR, "source_data")
dir.create(FIGURE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(SOURCE_DIR, recursive = TRUE, showWarnings = FALSE)
LANGUAGE_LEVELS <- c("English", "French", "Chinese")
LANGUAGE_LABELS <- c(english = "English", french = "French", chinese = "Chinese")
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
    bin_width = if_else(language == "Chinese", 100, 50),
    period_start = pmin(floor(year / bin_width) * bin_width, FINAL_BIN_START),
    period_end = if_else(
      period_start == FINAL_BIN_START,
      1950,
      period_start + bin_width - 1
    ),
    period_mid = (period_start + period_end) / 2,
    display_width = period_end - period_start + 1,
    period = paste0(period_start, "-", period_end)
  )

period_summaries <- chapter_data %>%
  group_by(language, bin_width, period_start, period_end, period_mid, period) %>%
  summarise(
    n_works = n_distinct(work_id),
    n_units = n(),
    median_unit_length = median(text_length),
    q25_unit_length = quantile(text_length, 0.25),
    q75_unit_length = quantile(text_length, 0.75),
    .groups = "drop"
  )

write_csv(
  chapter_data %>%
    select(
      language, work_id, year, period, period_start, period_end,
      period_mid, bin_width, display_width, text_length, text_length_unit
    ),
  file.path(SOURCE_DIR, "supp_figure_s02_unit_lengths.csv")
)
write_csv(
  period_summaries,
  file.path(SOURCE_DIR, "supp_figure_s02_period_length_summaries.csv")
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

distribution_theme <- theme_manuscript(base_size = 7.2) +
  theme(
    panel.grid.major.y = element_line(colour = "grey91", linewidth = 0.25),
    plot.title = element_text(size = 8.2),
    plot.margin = margin(5, 6, 5, 6)
  )

length_panel <- function(language_name, show_y = TRUE) {
  panel_data <- chapter_data %>%
    filter(language == language_name)
  colour <- FIGURE_LANGUAGE_COLORS[[language_name]]

  ggplot(
    panel_data,
    aes(x = period_mid, y = text_length, group = period_mid)
  ) +
    geom_boxplot(
      aes(width = display_width * 0.62),
      fill = scales::alpha(colour, 0.20),
      colour = colour,
      linewidth = 0.32,
      outlier.shape = NA
    ) +
    stat_summary(
      fun = median,
      geom = "point",
      shape = 21,
      fill = "white",
      colour = colour,
      stroke = 0.44,
      size = 1.10
    ) +
    scale_x_continuous(
      limits = YEAR_LIMITS[[language_name]],
      breaks = YEAR_BREAKS[[language_name]],
      expand = expansion(mult = c(0.01, 0.01))
    ) +
    scale_y_log10(
      limits = c(1, 2e5),
      breaks = c(1, 10, 100, 1000, 10000, 100000),
      labels = c("1", "10", "100", "1K", "10K", "100K"),
      expand = expansion(mult = c(0.01, 0.04))
    ) +
    labs(
      x = "Publication or composition year",
      y = if (show_y) "Chapter length" else NULL,
      title = language_name
    ) +
    distribution_theme +
    theme(
      plot.title = element_text(colour = colour),
      axis.text.y = if (show_y) element_text() else element_blank(),
      axis.ticks.y = if (show_y) element_line(linewidth = 0.32) else element_blank(),
      axis.line.y = if (show_y) element_line(linewidth = 0.32) else element_blank()
    )
}

figure <- (
  length_panel("English") |
    length_panel("French", show_y = FALSE)
) / length_panel("Chinese") +
  plot_layout(heights = c(1, 1.08))

save_manuscript_plot(
  figure,
  file.path(FIGURE_DIR, "supp_figure_s02_chapter_lengths"),
  width_mm = 183,
  height_mm = 112,
  dpi = 600
)

message("Supplementary Figure S2 chapter-length figure complete.")
