#!/usr/bin/env Rscript

# Generate a schematic year-by-chapter-maximum scatter panel.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library(
  c("tidyverse", "ragg", "svglite"),
  GROUNDHOG_DATE
)
groundhog::show_startup()

source(file.path("analysis", "shared", "R", "themes.R"))

OUT_DIR <- file.path(
  "analysis", "results", "06_figures_and_tables", "figure",
  "01_scatter_panel"
)
FIG_DIR <- OUT_DIR
DATA_DIR <- file.path(OUT_DIR, "source_data")
dir.create(FIG_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(DATA_DIR, recursive = TRUE, showWarnings = FALSE)

set.seed(20260713)

# Simulated points illustrate the historical-model inputs.
scatter_data <- bind_rows(
  tibble(
    Language = "English",
    year = sort(sample(1473:1950, 8)),
    chapter_max_tom_level = sample(1:5, 8, replace = TRUE)
  ),
  tibble(
    Language = "French",
    year = sort(sample(1500:1950, 7)),
    chapter_max_tom_level = sample(1:5, 7, replace = TRUE)
  ),
  tibble(
    Language = "Chinese",
    year = sort(sample(200:1950, 10)),
    chapter_max_tom_level = sample(1:5, 10, replace = TRUE)
  )
) %>%
  mutate(Language = factor(Language, levels = c("English", "French", "Chinese")))

write_csv(
  scatter_data %>% mutate(Language = as.character(Language)),
  file.path(DATA_DIR, "figure_01_scatter_panel_source_data.csv")
)

square_panel <- ggplot(
  scatter_data,
  aes(x = year, y = chapter_max_tom_level, colour = Language)
) +
  geom_point(size = 2.35, alpha = 0.68) +
  annotate(
    "point", x = 1813, y = 3, shape = 21, size = 5.2,
    stroke = 0.85, colour = "#C84848", fill = "white"
  ) +
  scale_colour_manual(values = FIGURE_LANGUAGE_COLORS) +
  scale_x_continuous(
    limits = c(200, 1950),
    breaks = c(500, 1000, 1500, 1950),
    expand = expansion(mult = c(0, 0.015))
  ) +
  scale_y_continuous(
    limits = c(0, 5.15),
    breaks = 0:5,
    labels = c("0", "1", "2", "3", "4", "5+"),
    expand = expansion(mult = c(0, 0))
  ) +
  labs(
    x = "Publication or composition year",
    y = "Mental-state level\n(chapter maximum)"
  ) +
  theme_manuscript(base_size = 10.5, base_family = "Helvetica") +
  theme(
    legend.position = "none",
    axis.title = element_text(size = 10.5),
    axis.text = element_text(size = 9.5),
    plot.margin = margin(10, 12, 10, 10),
    plot.background = element_rect(fill = "white", colour = NA)
  )

base <- file.path(FIG_DIR, "panel_historical_modeling")
save_manuscript_plot(
  square_panel,
  base_path = base,
  width_mm = 100,
  height_mm = 100,
  dpi = 600
)

message("Wrote Figure 1 scatter panel to: ", base)
