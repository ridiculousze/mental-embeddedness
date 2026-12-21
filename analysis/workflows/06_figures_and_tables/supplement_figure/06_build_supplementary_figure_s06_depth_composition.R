# Show how the full distribution of mental-state depth changed across historical periods.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library(
  c("tidyverse", "patchwork", "ragg", "svglite"),
  GROUNDHOG_DATE
)
groundhog::show_startup()

try(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"), silent = TRUE)

source("analysis/shared/R/themes.R")

INPUT_PATH <- file.path("data", "chapters.csv")
OUTPUT_DIR <- file.path("analysis", "results",
  "06_figures_and_tables", "supplement_figure", "06_depth_composition"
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
EXPECTED_COUNTS <- c(
  English = 43841L,
  French = 25784L,
  Chinese = 36920L
)
BIN_WIDTH <- 50

DEPTH_LEVELS <- c(
  "0",
  "1",
  "2",
  "3+"
)
DEPTH_COLORS <- c(
  "0" = "#DDE2E5",
  "1" = "#A7BAC2",
  "2" = "#5C8998",
  "3+" = "#1E5263"
)
RAW_DEPTH_LEVELS <- c("0", "1", "2", "3", "4", "5+")
RAW_DEPTH_COLORS <- c(
  "0" = "#DDE2E5",
  "1" = "#A7BAC2",
  "2" = "#5C8998",
  "3" = "#397487",
  "4" = "#286275",
  "5+" = "#164A5C"
)
CATEGORY_COLORS <- c(
  "1" = "#98ABB4",
  "2" = "#4E8191",
  "3+" = "#164A5C"
)
CATEGORY_SHAPES <- c(
  "1" = 16,
  "2" = 17,
  "3+" = 15
)

chapter_data <- read_csv(INPUT_PATH, show_col_types = FALSE) %>%
  transmute(
    language = recode(language, !!!LANGUAGE_LABELS),
    work_id = as.character(work_id),
    year = as.numeric(year),
    level = as.numeric(tom_level_chapter_max)
  ) %>%
  filter(
    language %in% LANGUAGE_LEVELS,
    !is.na(work_id),
    is.finite(year),
    is.finite(level),
    year >= 200,
    year <= 1950
  ) %>%
  mutate(
    language = factor(language, levels = LANGUAGE_LEVELS),
    bin_start = pmin(floor(year / BIN_WIDTH) * BIN_WIDTH, 1900),
    bin_end = if_else(bin_start == 1900, 1950, bin_start + BIN_WIDTH - 1),
    bin_mid = bin_start + BIN_WIDTH / 2,
    depth = case_when(
      level == 0 ~ "0",
      level == 1 ~ "1",
      level == 2 ~ "2",
      level >= 3 ~ "3+",
      TRUE ~ NA_character_
    ),
    raw_depth = case_when(
      level >= 5 ~ "5+",
      level >= 0 ~ as.character(as.integer(level)),
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(depth), !is.na(raw_depth))

observed_counts <- chapter_data %>%
  count(
    language, bin_start, bin_end, bin_mid, depth,
    name = "n_chapters"
  )

period_totals <- chapter_data %>%
  group_by(language, bin_start, bin_end, bin_mid) %>%
  summarise(
    n_total = n(),
    n_works = n_distinct(work_id),
    .groups = "drop"
  )

composition_data <- observed_counts %>%
  group_by(language, bin_start, bin_end, bin_mid) %>%
  complete(depth = DEPTH_LEVELS, fill = list(n_chapters = 0L)) %>%
  ungroup() %>%
  left_join(
    period_totals,
    by = c("language", "bin_start", "bin_end", "bin_mid")
  ) %>%
  mutate(
    share = n_chapters / n_total,
    depth = factor(depth, levels = DEPTH_LEVELS),
    period = if_else(
      bin_start == 1900,
      "1900-1950",
      paste0(bin_start, "-", bin_end)
    )
  ) %>%
  arrange(language, bin_start, depth)

level_composition_data <- chapter_data %>%
  count(
    language, bin_start, bin_end, bin_mid, raw_depth,
    name = "n_chapters"
  ) %>%
  group_by(language, bin_start, bin_end, bin_mid) %>%
  complete(raw_depth = RAW_DEPTH_LEVELS, fill = list(n_chapters = 0L)) %>%
  ungroup() %>%
  left_join(
    period_totals,
    by = c("language", "bin_start", "bin_end", "bin_mid")
  ) %>%
  mutate(
    share = n_chapters / n_total,
    raw_depth = factor(raw_depth, levels = RAW_DEPTH_LEVELS),
    depth_index = as.numeric(raw_depth)
  ) %>%
  arrange(language, bin_start, raw_depth)

category_data <- chapter_data %>%
  group_by(language, bin_start, bin_end, bin_mid) %>%
  summarise(
    n_total = n(),
    n_works = n_distinct(work_id),
    simple_attribution = sum(level == 1),
    basic_tom = sum(level == 2),
    higher_order_tom = sum(level >= 3),
    .groups = "drop"
  ) %>%
  pivot_longer(
    cols = c(simple_attribution, basic_tom, higher_order_tom),
    names_to = "category_id",
    values_to = "n_chapters"
  ) %>%
  mutate(
    category = recode(
      category_id,
      simple_attribution = "1",
      basic_tom = "2",
      higher_order_tom = "3+"
    ),
    category = factor(category, levels = names(CATEGORY_COLORS)),
    share = n_chapters / n_total,
    standard_error = sqrt(share * (1 - share) / n_total),
    ci_lower = pmax(0, share - 1.96 * standard_error),
    ci_upper = pmin(1, share + 1.96 * standard_error)
  )

observed_language_counts <- chapter_data %>%
  count(language) %>%
  mutate(language = as.character(language)) %>%
  tibble::deframe()

count_difference <- as.numeric(
  observed_language_counts[names(EXPECTED_COUNTS)]
) - as.numeric(EXPECTED_COUNTS)

if (any(count_difference != 0)) {
  stop("Historical composition sample does not match the canonical language totals.")
}

share_check <- composition_data %>%
  group_by(language, bin_start) %>%
  summarise(share_sum = sum(share), .groups = "drop")

if (any(abs(share_check$share_sum - 1) > 1e-10)) {
  stop("At least one observed 50-year period does not sum to 100%.")
}

source_data_path <- file.path(
  SOURCE_DATA_DIR,
  "supp_figure_s06_depth_composition_by_50year_period.csv"
)
write_csv(
  composition_data %>%
    mutate(
      language = as.character(language),
      depth = as.character(depth)
    ),
  source_data_path
)
write_csv(
  level_composition_data %>%
    mutate(
      language = as.character(language),
      raw_depth = as.character(raw_depth)
    ),
  file.path(
    SOURCE_DATA_DIR,
    "supp_figure_s06_six_level_heatmap_by_50year_period.csv"
  )
)
write_csv(
  category_data %>%
    mutate(
      language = as.character(language),
      category = as.character(category)
    ),
  file.path(
    SOURCE_DATA_DIR,
    "supp_figure_s06_grouped_level_trends_by_50year_period.csv"
  )
)

panel_theme <- theme_manuscript(base_size = 7.5, base_family = "Helvetica") +
  theme(
    axis.text = element_text(color = "#25292C", size = 7.0),
    axis.title = element_text(color = "#25292C", size = 7.7),
    strip.text = element_text(color = "#25292C", size = 8.0, face = "bold"),
    panel.spacing.x = unit(7, "pt"),
    plot.margin = margin(4, 7, 3, 5)
  )

heatmap_plot <- ggplot(
  level_composition_data,
  aes(fill = raw_depth, alpha = share)
) +
  geom_rect(
    aes(
      xmin = bin_start,
      xmax = bin_end,
      ymin = depth_index - 0.46,
      ymax = depth_index + 0.46
    ),
    color = "white",
    linewidth = 0.22
  ) +
  facet_wrap(~language, nrow = 1) +
  scale_x_continuous(
    limits = c(200, 1950),
    breaks = c(500, 1000, 1500, 1900),
    expand = expansion(mult = c(0, 0))
  ) +
  scale_y_continuous(
    breaks = seq_along(RAW_DEPTH_LEVELS),
    labels = RAW_DEPTH_LEVELS,
    limits = c(0.5, length(RAW_DEPTH_LEVELS) + 0.5),
    expand = expansion(mult = c(0, 0))
  ) +
  scale_fill_manual(values = RAW_DEPTH_COLORS, guide = "none") +
  scale_alpha_continuous(
    name = "Proportion of chapters",
    range = c(0.08, 1),
    limits = c(0, 1),
    breaks = c(0.25, 0.50, 0.75, 1.00),
    labels = scales::label_percent(accuracy = 1),
    guide = guide_legend(
      title.position = "left",
      override.aes = list(fill = "#164A5C")
    )
  ) +
  labs(
    x = NULL,
    y = "Mental-state level"
  ) +
  panel_theme +
  theme(
    panel.grid = element_blank(),
    legend.position = "top",
    legend.direction = "horizontal",
    legend.title = element_text(size = 6.7),
    legend.text = element_text(size = 6.5),
    legend.key.width = unit(4.5, "mm"),
    plot.margin = margin(4, 7, 2, 5)
  )

trend_plot <- ggplot(
  category_data,
  aes(
    x = bin_mid,
    y = share,
    color = category,
    shape = category,
    group = category
  )
) +
  geom_errorbar(
    data = category_data,
    aes(ymin = ci_lower, ymax = ci_upper),
    width = 0,
    linewidth = 0.27,
    alpha = 0.42
  ) +
  geom_line(linewidth = 0.48, alpha = 0.82) +
  geom_point(size = 1.55, stroke = 0.25, alpha = 0.98) +
  facet_wrap(~language, nrow = 1) +
  scale_x_continuous(
    limits = c(200, 1950),
    breaks = c(500, 1000, 1500, 1900),
    expand = expansion(mult = c(0, 0))
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = c(0, 0.25, 0.5, 0.75, 1),
    labels = scales::label_percent(accuracy = 1),
    expand = expansion(mult = c(0, 0.02))
  ) +
  scale_color_manual(values = CATEGORY_COLORS, name = "Mental-state level") +
  scale_shape_manual(values = CATEGORY_SHAPES, name = "Mental-state level") +
  labs(
    x = "Publication or composition year",
    y = "Proportion of chapters"
  ) +
  panel_theme +
  theme(
    panel.grid.major.y = element_line(color = "#ECEEEF", linewidth = 0.28),
    panel.grid.major.x = element_blank(),
    legend.position = "top",
    legend.justification = "center",
    legend.text = element_text(size = 6.7),
    legend.key.width = unit(4.5, "mm"),
    strip.text = element_blank(),
    plot.margin = margin(2, 7, 5, 5)
  )

figure_s06 <- heatmap_plot / trend_plot +
  plot_annotation(tag_levels = "a") +
  plot_layout(heights = c(0.82, 1.08)) &
  theme(plot.tag = element_text(size = 9.4, face = "bold"))

figure_stem <- file.path(
  FIGURE_DIR,
  "supp_figure_s06_depth_composition"
)
save_manuscript_plot(
  figure_s06,
  figure_stem,
  width_mm = 183,
  height_mm = 150,
  dpi = 600
)

message("Full-period depth-composition figure complete.")
message("Saved files under: ", FIGURE_DIR)
