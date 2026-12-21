# Historical trajectories and the accompanying change in depth composition.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library(
  c("tidyverse", "patchwork", "ragg", "svglite"),
  GROUNDHOG_DATE
)
groundhog::show_startup()

source("analysis/shared/R/themes.R")

INPUT_PATH <- file.path("data", "chapters.csv")
PRIMARY_EFFECT_PATH <- file.path("analysis", "results",
  "02_historical_change", "01_primary_year_trends",
  "primary_year_effects.csv"
)
FIGURE_DIR <- file.path(
  "analysis", "results", "06_figures_and_tables", "figure",
  "03_historical_change"
)
TABLE_DIR <- file.path(FIGURE_DIR, "source_data")
PANEL_DIR <- FIGURE_DIR
dir.create(FIGURE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(PANEL_DIR, recursive = TRUE, showWarnings = FALSE)
LANGUAGE_LEVELS <- c("English", "French", "Chinese")
LANGUAGE_LABELS <- c(english = "English", french = "French", chinese = "Chinese")
YEAR_LIMITS <- list(
  English = c(1450, 1950),
  French = c(1450, 1950),
  Chinese = c(275, 1950)
)
YEAR_BREAKS <- list(
  English = c(1500, 1600, 1700, 1800, 1900),
  French = c(1500, 1600, 1700, 1800, 1900),
  Chinese = c(300, 600, 900, 1200, 1500, 1800)
)
Y_LIMITS <- list(
  English = c(1.45, 2.44),
  French = c(1.45, 2.44),
  Chinese = c(0.75, 2.40)
)
Y_BREAKS <- list(
  English = c(1.5, 1.8, 2.1, 2.4),
  French = c(1.5, 1.8, 2.1, 2.4),
  Chinese = c(0.8, 1.2, 1.6, 2.0, 2.4)
)
BIN_WIDTH <- 50

chapter_data <- read_csv(INPUT_PATH, show_col_types = FALSE) %>%
  transmute(
    language = recode(language, !!!LANGUAGE_LABELS),
    work_id = as.character(work_id),
    year = as.numeric(year),
    text_length = as.numeric(text_length),
    level = as.numeric(tom_level_chapter_max)
  ) %>%
  filter(
    language %in% LANGUAGE_LEVELS,
    !is.na(work_id),
    is.finite(year),
    is.finite(text_length),
    is.finite(level),
    year >= 200,
    year <= 1950
  ) %>%
  mutate(language = factor(language, levels = LANGUAGE_LEVELS))

work_counts <- chapter_data %>%
  distinct(language, work_id) %>%
  count(language, name = "n_works") %>%
  mutate(language = as.character(language)) %>%
  deframe()

trajectories <- readRDS(
  file.path(dirname(PRIMARY_EFFECT_PATH), "historical_trajectories.rds")
)
trajectory_predictions <- trajectories$predictions
trajectory_bins <- trajectories$bins

primary_results <- read_csv(PRIMARY_EFFECT_PATH, show_col_types = FALSE) %>%
  transmute(
    language = recode(language, !!!LANGUAGE_LABELS),
    n_chapters,
    n_works,
    beta = estimate,
    b_per_century, b_ci_lower, b_ci_upper,
    se = std_error,
    lower = ci_lower,
    upper = ci_upper
  ) %>%
  mutate(language = factor(language, levels = LANGUAGE_LEVELS)) %>%
  arrange(language) %>%
  mutate(language = as.character(language))

write_csv(
  trajectory_predictions,
  file.path(TABLE_DIR, "historical_trajectory_predictions.csv")
)
write_csv(
  trajectory_bins,
  file.path(TABLE_DIR, "historical_50year_observed_bins.csv")
)
write_csv(
  primary_results,
  file.path(TABLE_DIR, "primary_year_effects.csv")
)

depth_levels <- c("0", "1", "2", "3+")

depth_composition <- chapter_data %>%
  mutate(
    bin_start = pmin(floor(year / BIN_WIDTH) * BIN_WIDTH, 1900),
    depth = case_when(
      level == 0 ~ "0",
      level == 1 ~ "1",
      level == 2 ~ "2",
      level >= 3 ~ "3+"
    )
  ) %>%
  count(language, bin_start, depth, name = "n_chapters") %>%
  group_by(language, bin_start) %>%
  complete(depth = depth_levels, fill = list(n_chapters = 0L)) %>%
  mutate(
    n_total = sum(n_chapters),
    share = n_chapters / n_total,
    depth = factor(depth, levels = depth_levels)
  ) %>%
  ungroup() %>%
  group_by(language) %>%
  filter(bin_start %in% c(min(bin_start), max(bin_start))) %>%
  mutate(
    period = if_else(bin_start == min(bin_start), "Early", "Latest"),
    period = factor(period, levels = c("Latest", "Early")),
    period_years = if_else(
      period == "Latest",
      "1900-1950",
      paste0(bin_start, "-", bin_start + 49)
    ),
    period_label = paste0(as.character(period), "\n", period_years)
  ) %>%
  ungroup() %>%
  mutate(
    period_label = factor(
      period_label,
      levels = c(
        "Latest\n1900-1950",
        "Early\n1450-1499",
        "Early\n1500-1549",
        "Early\n300-349"
      )
    )
  )

write_csv(
  depth_composition,
  file.path(TABLE_DIR, "early_latest_depth_composition.csv")
)

composition_layout <- tribble(
  ~language, ~header_y, ~key_y, ~row_start,
  "English", 13.40, 12.77, 11.85,
  "French", 8.50, 7.87, 6.95,
  "Chinese", 3.60, 2.97, 2.05
)

composition_periods <- depth_composition %>%
  distinct(language, period, period_years) %>%
  mutate(period = as.character(period)) %>%
  pivot_wider(names_from = period, values_from = period_years) %>%
  left_join(composition_layout, by = "language")

composition_axis_labels <- composition_layout %>%
  transmute(
    language,
    label_y = row_start - 1.14,
    label = "Mental-state level"
  )

composition_period_keys <- composition_periods %>%
  select(language, header_y, key_y, Early, Latest) %>%
  pivot_longer(
    cols = c(Early, Latest),
    names_to = "period",
    values_to = "period_years"
  ) %>%
  mutate(
    period = factor(period, levels = c("Early", "Latest")),
    key_x = if_else(period == "Early", 0.205, 0.505),
    label_x = key_x + 0.035,
    period_label = paste0(
      as.character(period), "\n",
      str_replace(period_years, "-", "\u2013")
    )
  )

depth_composition_dumbbell <- depth_composition %>%
  select(language, depth, period, share) %>%
  mutate(period = as.character(period)) %>%
  pivot_wider(names_from = period, values_from = share) %>%
  left_join(composition_layout, by = "language") %>%
  mutate(
    depth_order = match(as.character(depth), rev(depth_levels)),
    depth_label = as.character(depth),
    row_y = row_start - 0.76 * (depth_order - 1),
    change_x = (Early + Latest) / 2,
    change_y = row_y + 0.22,
    change_label = sprintf("%+.1f", 100 * (Latest - Early))
  )

depth_composition_points <- depth_composition_dumbbell %>%
  pivot_longer(
    cols = c(Early, Latest),
    names_to = "period",
    values_to = "share"
  ) %>%
  mutate(
    period = factor(period, levels = c("Early", "Latest")),
    point_y = row_y
  )

composition_y_labels <- depth_composition_dumbbell %>%
  arrange(desc(row_y)) %>%
  select(row_y, depth_label)

depth_point_colors <- c(
  "0" = "#AEB9BD",
  "1" = "#899BA1",
  "2" = "#607E87",
  "3+" = "#365F6B"
)

trajectory_theme <- theme_manuscript(base_size = 7.4) +
  theme(
    panel.grid = element_blank(),
    axis.title = element_text(size = 7.0),
    axis.text = element_text(size = 6.5),
    plot.margin = margin(6, 6, 4, 6)
  )

historical_rail <- function(language_name, y) {
  if (language_name %in% c("English", "French")) {
    return(NULL)
  }

  chinese_periods <- tribble(
    ~start, ~end, ~label, ~label_row,
    275, 589, "Six Dynasties", 0,
    581, 907, "Sui\u2013Tang", 1,
    907, 960, "Five Dynasties", 0,
    960, 1279, "Song", 1,
    1271, 1368, "Yuan", 0,
    1368, 1644, "Ming", 1,
    1644, 1912, "Qing", 0,
    1912, 1949, NA_character_, 1
  )
  labeled_periods <- chinese_periods %>%
    filter(!is.na(label))

  list(
    annotate(
      "segment",
      x = chinese_periods$start,
      xend = chinese_periods$end,
      y = y,
      yend = y,
      linewidth = 0.28,
      colour = "grey52"
    ),
    annotate(
      "segment",
      x = unique(c(chinese_periods$start, chinese_periods$end)),
      xend = unique(c(chinese_periods$start, chinese_periods$end)),
      y = y - 0.014,
      yend = y + 0.014,
      linewidth = 0.28,
      colour = "grey52"
    ),
    annotate(
      "text",
      x = (labeled_periods$start + labeled_periods$end) / 2,
      y = y + 0.045 + 0.068 * labeled_periods$label_row,
      label = labeled_periods$label,
      hjust = 0.5,
      size = 6.0,
      size.unit = "pt",
      lineheight = 0.90,
      colour = "grey32"
    )
  )
}

trajectory_panel <- function(
  language_name,
  show_y = TRUE,
  show_y_title = show_y,
  show_x_title = language_name == "Chinese",
  panel_tag = NULL
) {
  colour <- FIGURE_LANGUAGE_COLORS[[language_name]]
  curve <- filter(trajectory_predictions, language == language_name)
  points <- filter(trajectory_bins, language == language_name)
  intervals <- filter(points, interval_displayed)
  mean_only_points <- filter(points, !interval_displayed)
  rail_y <- if_else(language_name == "Chinese", 2.205, 2.32)

  panel <- ggplot() +
    geom_ribbon(
      data = curve,
      aes(x = year, ymin = lower, ymax = upper),
      fill = colour,
      alpha = 0.09,
      colour = NA
    ) +
    geom_line(
      data = curve,
      aes(x = year, y = fit),
      colour = colour,
      linewidth = 0.55,
      alpha = 0.84
    ) +
    geom_errorbar(
      data = intervals,
      aes(x = bin_mid, ymin = lower, ymax = upper),
      width = 0,
      colour = colour,
      linewidth = 0.27,
      alpha = 0.44
    ) +
    geom_point(
      data = intervals,
      aes(x = bin_mid, y = observed_mean, size = n_works),
      shape = 21,
      fill = "white",
      colour = colour,
      stroke = 0.42,
      alpha = 0.96
    ) +
    geom_point(
      data = mean_only_points,
      aes(x = bin_mid, y = observed_mean, size = n_works),
      shape = 21,
      fill = colour,
      colour = colour,
      stroke = 0.25,
      alpha = 0.48
    ) +
    historical_rail(language_name, rail_y) +
    scale_size_continuous(range = c(0.80, 2.25), guide = "none") +
    scale_x_continuous(
      limits = YEAR_LIMITS[[language_name]],
      breaks = YEAR_BREAKS[[language_name]],
      expand = expansion(mult = c(0.01, 0.01))
    ) +
    scale_y_continuous(
      breaks = Y_BREAKS[[language_name]],
      expand = expansion(mult = c(0, 0))
    ) +
    coord_cartesian(ylim = Y_LIMITS[[language_name]], clip = "on") +
    labs(
      x = if (show_x_title) "Publication or composition year" else NULL,
      y = if (show_y_title) "Mental-state level" else NULL,
      title = bquote(
        bold(.(language_name)) ~
          plain(.(paste0("(", scales::comma(work_counts[[language_name]]), " works)")))
      ),
      tag = panel_tag
    ) +
    trajectory_theme +
    theme(
      plot.title = element_text(
        colour = "#202428",
        size = 8.2,
        face = "plain",
        margin = margin(b = 1.5)
      ),
      plot.title.position = "panel",
      axis.text.y = if (show_y) element_text() else element_blank(),
      axis.ticks.y = if (show_y) element_line(linewidth = 0.32) else element_blank(),
      axis.line.y = if (show_y) element_line(linewidth = 0.32) else element_blank()
    )

  panel
}

top_trajectory_panels <-
  trajectory_panel("English", panel_tag = "a") |
  trajectory_panel("French", show_y = FALSE)

english_trajectory_plot <- trajectory_panel(
  "English",
  show_x_title = TRUE,
  panel_tag = "a"
)
french_trajectory_plot <- trajectory_panel(
  "French",
  show_x_title = TRUE
)
chinese_trajectory_plot <- trajectory_panel(
  "Chinese",
  show_x_title = TRUE
)

trajectory_block_base <- (
  top_trajectory_panels /
    plot_spacer() /
    trajectory_panel("Chinese")
) +
  plot_layout(
    heights = c(1, 0.07, 1.03),
    axis_titles = "collect"
  )

composition_plot <- ggplot(depth_composition_dumbbell) +
  geom_hline(
    yintercept = c(9.05, 4.15),
    linewidth = 0.24,
    colour = "grey91"
  ) +
  geom_segment(
    aes(
      x = Early,
      xend = Latest,
      y = row_y,
      yend = row_y,
      colour = depth
    ),
    linewidth = 0.56,
    alpha = 0.68
  ) +
  geom_point(
    data = depth_composition_points,
    aes(
      x = share,
      y = point_y,
      colour = depth,
      shape = period
    ),
    fill = "white",
    size = 2.30,
    stroke = 0.48
  ) +
  geom_text(
    aes(x = change_x, y = change_y, label = change_label),
    size = 6.5,
    size.unit = "pt",
    colour = "grey28"
  ) +
  geom_text(
    data = filter(composition_periods, language == "English"),
    aes(x = 0, y = header_y, label = language),
    hjust = 0,
    fontface = "bold",
    size = 7.4,
    size.unit = "pt",
    colour = FIGURE_LANGUAGE_COLORS[["English"]]
  ) +
  geom_text(
    data = filter(composition_periods, language == "French"),
    aes(x = 0, y = header_y, label = language),
    hjust = 0,
    fontface = "bold",
    size = 7.4,
    size.unit = "pt",
    colour = FIGURE_LANGUAGE_COLORS[["French"]]
  ) +
  geom_text(
    data = filter(composition_periods, language == "Chinese"),
    aes(x = 0, y = header_y, label = language),
    hjust = 0,
    fontface = "bold",
    size = 7.4,
    size.unit = "pt",
    colour = FIGURE_LANGUAGE_COLORS[["Chinese"]]
  ) +
  geom_text(
    data = composition_axis_labels,
    aes(x = -0.095, y = label_y, label = label),
    angle = 90,
    size = 6.5,
    size.unit = "pt",
    colour = "grey35"
  ) +
  geom_point(
    data = composition_period_keys,
    aes(x = key_x, y = key_y, shape = period),
    colour = "#202428",
    fill = "white",
    size = 1.85,
    stroke = 0.46
  ) +
  geom_text(
    data = composition_period_keys,
    aes(x = label_x, y = key_y, label = period_label),
    hjust = 0,
    size = 6.5,
    size.unit = "pt",
    lineheight = 0.92,
    colour = "grey42"
  ) +
  scale_colour_manual(values = depth_point_colors, guide = "none") +
  scale_shape_manual(
    values = c(Early = 21, Latest = 16),
    name = NULL,
    guide = "none"
  ) +
  scale_x_continuous(
    breaks = c(0, 0.25, 0.50, 0.75),
    labels = scales::label_percent(accuracy = 1),
    expand = expansion(mult = c(0, 0))
  ) +
  scale_y_continuous(
    limits = c(-0.75, 13.70),
    breaks = composition_y_labels$row_y,
    labels = composition_y_labels$depth_label,
    expand = expansion(mult = c(0, 0))
  ) +
  labs(
    x = "Proportion of chapters",
    y = NULL,
    tag = "b"
  ) +
  theme_manuscript(base_size = 7.4) +
  coord_cartesian(xlim = c(-0.04, 0.80), clip = "off") +
  theme(
    legend.position = "none",
    axis.title.x = element_text(size = 7.0, margin = margin(t = 4.0)),
    axis.title.y = element_blank(),
    axis.text.x = element_text(size = 6.5),
    axis.text.y = element_text(size = 6.5, colour = "grey30"),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    panel.grid = element_blank(),
    plot.title = element_text(size = 7.6, face = "bold", hjust = 0),
    plot.margin = margin(4, 5, 4, 15)
  )

save_manuscript_plot(
  trajectory_block_base,
  file.path(PANEL_DIR, "panel_a_historical_trajectories"),
  width_mm = 123,
  height_mm = 146
)

save_manuscript_plot(
  english_trajectory_plot,
  file.path(PANEL_DIR, "panel_a_english_trajectory"),
  width_mm = 61,
  height_mm = 67
)

save_manuscript_plot(
  french_trajectory_plot,
  file.path(PANEL_DIR, "panel_a_french_trajectory"),
  width_mm = 61,
  height_mm = 67
)

save_manuscript_plot(
  chinese_trajectory_plot,
  file.path(PANEL_DIR, "panel_a_chinese_trajectory"),
  width_mm = 123,
  height_mm = 67
)

save_manuscript_plot(
  composition_plot,
  file.path(PANEL_DIR, "panel_b_depth_composition"),
  width_mm = 60,
  height_mm = 160
)

message("Historical-change figure complete.")
