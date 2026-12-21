# Historical trends by narrative orientation and year estimates adjusted
# for social-interaction density and syntactic complexity.
#
# 1. Display length-adjusted historical trends by narrative orientation.
# 2. Express covariate-adjusted year effects in mental-state levels per century.
# 3. Place the adjusted estimates above the trends by narrative orientation.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library(
  c("tidyverse", "ggrepel", "patchwork", "ragg", "svglite"),
  GROUNDHOG_DATE
)
groundhog::show_startup()

try(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"), silent = TRUE)

source("analysis/shared/R/themes.R")

FIGURE_DIR <- file.path(
  "analysis", "results", "06_figures_and_tables", "figure",
  "04_historical_robustness"
)
TABLE_DIR <- file.path(FIGURE_DIR, "source_data")
PANEL_DIR <- FIGURE_DIR
dir.create(FIGURE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(PANEL_DIR, recursive = TRUE, showWarnings = FALSE)
WITHIN_ORIENTATION_PATH <- file.path("analysis", "results",
  "01_measure_validation", "04_genre_validation",
  "genre_stratified_year_models.csv"
)
CONTROL_EFFECT_PATH <- file.path("analysis", "results",
  "02_historical_change", "02_controlled_models",
  "year_effect_by_control_set.csv"
)
CONTROL_DATA_PATH <- "data/chapters.csv"

LANGUAGE_LEVELS <- c("English", "French", "Chinese")
GENRE_LEVELS <- c("Social/psychological", "Action/event-driven")
GENRE_COLORS <- c(
  "Action/event-driven" = "#66747C",
  "Social/psychological" = "#B45F7A"
)

# 1. Display length-adjusted historical trends by narrative orientation ------

genre_registered <- read_csv(
  WITHIN_ORIENTATION_PATH,
  show_col_types = FALSE
) %>%
  filter(model == "year_length_adjusted", term == "year_z") %>%
  mutate(
    language = factor(language, levels = LANGUAGE_LEVELS),
    genre = factor(genre, levels = GENRE_LEVELS),
    lower = estimate - 1.96 * std_error,
    upper = estimate + 1.96 * std_error
  ) %>%
  arrange(language, genre)

orientation_trends <- readRDS(
  file.path(dirname(WITHIN_ORIENTATION_PATH), "orientation_trajectories.rds")
)
genre_predictions <- orientation_trends$predictions
genre_works <- orientation_trends$works

selected_labels <- tribble(
  ~work_id, ~work_label,
  "english:A21703", "Le Morte Darthur",
  "english:pg521", "Robinson Crusoe",
  "english:pg940", "The Last of the\nMohicans",
  "english:pg60", "The Scarlet\nPimpernel",
  "french:bpt6k1526151f", "Lancelot du Lac",
  "french:bpt6k110567p", "Le Bossu",
  "french:bpt6k6527499n", "Un capitaine de\nquinze ans",
  "chinese:\u641c\u795e\u8bb0", "In Search of the\nSupernatural",
  "chinese:\u804a\u658b\u5fd7\u5f02", "Strange Tales",
  "chinese:\u6c34\u6d52\u4f20", "Water Margin",
  "chinese:\u4e09\u4fa0\u4e94\u4e49", "Seven Heroes and\nFive Gallants"
)

labeled_works <- genre_works %>%
  inner_join(selected_labels, by = "work_id")

write_csv(
  genre_registered,
  file.path(TABLE_DIR, "genre_stratified_year_effects.csv")
)
write_csv(
  genre_predictions,
  file.path(TABLE_DIR, "genre_linear_predictions.csv")
)
write_csv(
  genre_works,
  file.path(TABLE_DIR, "genre_work_level_scatter.csv")
)
write_csv(
  labeled_works,
  file.path(TABLE_DIR, "genre_labeled_works.csv")
)

scatter_breaks <- function(limits) {
  if (min(limits) < 1000) {
    c(300, 600, 900, 1200, 1500, 1800)
  } else {
    c(1500, 1700, 1900)
  }
}

make_genre_panel <- function(language_name, show_y_title = FALSE, panel_tag = NULL) {
  language_predictions <- genre_predictions %>%
    filter(language == language_name)
  language_works <- genre_works %>%
    filter(language == language_name)
  language_labels <- labeled_works %>%
    filter(language == language_name)
  ggplot() +
    geom_ribbon(
      data = language_predictions,
      aes(x = year, ymin = lower, ymax = upper, fill = genre, group = genre),
      alpha = 0.09,
      colour = NA
    ) +
    geom_line(
      data = language_predictions,
      aes(x = year, y = fit, colour = genre, group = genre),
      linewidth = 0.58,
      alpha = 0.92
    ) +
    geom_point(
      data = language_works,
      aes(
        x = year,
        y = adjusted_work_mean,
        size = n_chapters,
        colour = genre
      ),
      alpha = 0.24,
      stroke = 0
    ) +
    geom_text_repel(
      data = language_labels,
      aes(
        x = year,
        y = adjusted_work_mean,
        label = work_label
      ),
      colour = "#202428",
      size = 2.30,
      fontface = "italic",
      box.padding = 0.22,
      point.padding = 0.15,
      min.segment.length = 0,
      segment.size = 0.20,
      max.overlaps = Inf,
      seed = 20260803,
      show.legend = FALSE
    ) +
    scale_colour_manual(
      values = GENRE_COLORS,
      breaks = GENRE_LEVELS,
      name = NULL
    ) +
    scale_fill_manual(values = GENRE_COLORS, guide = "none") +
    scale_size_continuous(
      range = c(0.45, 2.65),
      trans = "sqrt",
      guide = "none"
    ) +
    scale_x_continuous(
      breaks = scatter_breaks,
      expand = expansion(mult = c(0.035, 0.07))
    ) +
    scale_y_continuous(
      breaks = c(1.0, 1.5, 2.0, 2.5, 3.0),
      expand = expansion(mult = c(0, 0))
    ) +
    coord_cartesian(ylim = c(0.90, 3.15), clip = "off") +
    labs(
      x = "Publication or composition year",
      y = if (show_y_title) {
        "Mental-state level"
      } else {
        NULL
      },
      title = language_name,
      tag = panel_tag
    ) +
    theme_manuscript(base_size = 7.2) +
    theme(
      legend.position = "top",
      legend.title = element_text(size = 6.6),
      legend.key.width = unit(5.5, "mm"),
      legend.text = element_text(size = 6.6),
      plot.title = element_text(
        size = 7.7,
        face = "bold",
        colour = FIGURE_LANGUAGE_COLORS[[language_name]],
        margin = margin(b = 1.0)
      ),
      panel.grid = element_blank(),
      plot.margin = margin(5, 7, 5, 7)
    ) +
    guides(
      colour = guide_legend(
        override.aes = list(linewidth = 0.58, alpha = 0.92, size = 0)
      )
    )
}

orientation_panel <- wrap_plots(
  make_genre_panel("English", show_y_title = TRUE, panel_tag = "b"),
  make_genre_panel("French"),
  make_genre_panel("Chinese"),
  nrow = 1,
  guides = "collect",
  axis_titles = "collect"
) +
  plot_annotation(
    title = "Historical trends by narrative orientation",
    theme = theme(
      plot.title = element_text(
        family = "Helvetica",
        colour = "#202428",
        size = 8.2,
        face = "bold",
        hjust = 0
      )
    )
  ) &
  theme(legend.position = "top")

# 2. Express covariate-adjusted year effects in levels per century -----------

control_sample_scales <- read_csv(
  CONTROL_DATA_PATH,
  col_select = c(language, work_id, year, text_length, tom_level_chapter_max,
      social_interaction_score_mean, mean_dependency_distance, max_tree_depth, avg_sentence_length),
  show_col_types = FALSE
) %>%
  filter(if_all(c(year, text_length, tom_level_chapter_max, social_interaction_score_mean,
    mean_dependency_distance, max_tree_depth, avg_sentence_length), is.finite)) %>%
  group_by(language) %>%
  summarise(
    n_chapters = n(),
    n_works = n_distinct(work_id),
    year_sd = sd(year),
    outcome_sd = sd(tom_level_chapter_max),
    .groups = "drop"
  ) %>%
  mutate(per_century_factor = 100 * outcome_sd / year_sd)

control_effects <- read_csv(
  CONTROL_EFFECT_PATH,
  show_col_types = FALSE
) %>%
  filter(term == "year") %>%
  left_join(control_sample_scales, by = "language", relationship = "many-to-one") %>%
  transmute(
    language = str_to_title(language),
    adjustment = recode(
      model,
      baseline_year_text_length = "None",
      social_controlled = "Social-interaction density",
      syntax_controlled = "Syntactic complexity",
      controlled_year_syntax_social = "Both"
    ),
    estimate_standardized = estimate,
    std_error_standardized = std_error,
    estimate = estimate * per_century_factor,
    std_error = std_error * per_century_factor,
    p_value,
    unit = "mental-state levels per century",
    n_chapters,
    n_works,
    year_sd,
    outcome_sd,
    per_century_factor
  ) %>%
  mutate(
    language = factor(language, levels = LANGUAGE_LEVELS),
    adjustment = factor(
      adjustment,
      levels = c(
        "None",
        "Social-interaction density",
        "Syntactic complexity",
        "Both"
      )
    ),
    lower = estimate - 1.96 * std_error,
    upper = estimate + 1.96 * std_error,
    significance = case_when(
      p_value < 0.001 ~ "***",
      p_value < 0.01 ~ "**",
      p_value < 0.05 ~ "*",
      TRUE ~ "ns"
    ),
    significance_y = upper + 0.008
  ) %>%
  arrange(language, adjustment)

write_csv(
  control_effects,
  file.path(TABLE_DIR, "textual_control_year_effects.csv")
)

adjustment_labels <- c(
  "None" = "Length only",
  "Social-interaction density" = "Social interaction",
  "Syntactic complexity" = "Syntactic complexity",
  "Both" = "Social interaction and syntax"
)

make_control_panel <- function(language_name, show_y_title = FALSE, panel_tag = NULL) {
  language_effects <- control_effects %>%
    filter(language == language_name)

  ggplot(
    language_effects,
    aes(x = adjustment, y = estimate)
  ) +
    geom_hline(yintercept = 0, colour = "grey72", linewidth = 0.30) +
    geom_errorbar(
      aes(ymin = lower, ymax = upper),
      width = 0.15,
      linewidth = 0.50,
      colour = FIGURE_LANGUAGE_COLORS[[language_name]]
    ) +
    geom_point(
      size = 2.05,
      colour = FIGURE_LANGUAGE_COLORS[[language_name]]
    ) +
    geom_text(
      aes(y = significance_y, label = significance),
      size = 6.5,
      size.unit = "pt",
      colour = "#202428"
    ) +
    scale_x_discrete(labels = adjustment_labels) +
    scale_y_continuous(
      breaks = c(0, 0.05, 0.10, 0.15),
      labels = scales::label_number(accuracy = 0.01),
      expand = expansion(mult = c(0, 0))
    ) +
    coord_cartesian(ylim = c(0, 0.15), clip = "off") +
    labs(
      x = NULL,
      y = if (show_y_title) {
        "Year effect\n(levels per century)"
      } else {
        NULL
      },
      title = language_name,
      tag = panel_tag
    ) +
    theme_manuscript(base_size = 7.2) +
    theme(
      plot.title = element_text(
        size = 7.7,
        face = "bold",
        colour = FIGURE_LANGUAGE_COLORS[[language_name]]
      ),
      panel.grid = element_blank(),
      axis.text.x = element_text(
        size = 6.2,
        angle = 30,
        hjust = 1,
        vjust = 1
      ),
      axis.text.y = element_text(size = 6.5),
      axis.title = element_text(size = 7.0),
      plot.margin = margin(5, 7, 5, 7)
    )
}

control_panel <- wrap_plots(
  make_control_panel("English", show_y_title = TRUE, panel_tag = "a"),
  make_control_panel("French"),
  make_control_panel("Chinese"),
  nrow = 1,
  axis_titles = "collect"
) +
  plot_annotation(
    title = paste0(
      "Historical trends after accounting for social interaction and ",
      "syntactic complexity"
    ),
    subtitle = "All models account for chapter length",
    caption = "*** P < 0.001",
    theme = theme(
      plot.title = element_text(
        family = "Helvetica",
        colour = "#202428",
        size = 8.2,
        face = "bold",
        hjust = 0
      ),
      plot.subtitle = element_text(
        family = "Helvetica",
        colour = "#687076",
        size = 6.4,
        hjust = 0
      ),
      plot.caption = element_text(
        family = "Helvetica",
        colour = "#202428",
        size = 6.2,
        hjust = 1
      )
    )
  )

# 3. Arrange covariate adjustment above orientation trends -------------------

control_body <- wrap_plots(
  make_control_panel("English", show_y_title = TRUE),
  make_control_panel("French"),
  make_control_panel("Chinese"),
  nrow = 1,
  axis_titles = "collect"
)

orientation_body <- wrap_plots(
  make_genre_panel("English", show_y_title = TRUE),
  make_genre_panel("French"),
  make_genre_panel("Chinese"),
  nrow = 1,
  guides = "collect",
  axis_titles = "collect"
) & theme(legend.position = "top")

control_heading <- wrap_elements(full = grid::grobTree(
  grid::textGrob("a", x = 0.02, just = "left",
    gp = grid::gpar(fontfamily = "Helvetica", fontsize = 9, fontface = "bold")),
  grid::textGrob(
    "Historical trends after accounting for social interaction and syntactic complexity",
    x = 0.52,
    gp = grid::gpar(fontfamily = "Helvetica", fontsize = 8.2, fontface = "bold")
  )
))

orientation_heading <- wrap_elements(full = grid::grobTree(
  grid::textGrob("b", x = 0.02, just = "left",
    gp = grid::gpar(fontfamily = "Helvetica", fontsize = 9, fontface = "bold")),
  grid::textGrob("Historical trends by narrative orientation", x = 0.52,
    gp = grid::gpar(fontfamily = "Helvetica", fontsize = 8.2, fontface = "bold"))
))

# Measure the layout without opening a default graphics file.
grDevices::pdf(NULL)
combined_figure <- wrap_plots(
  control_heading,
  wrap_elements(full = patchworkGrob(control_body)),
  plot_spacer(),
  orientation_heading,
  wrap_elements(full = patchworkGrob(orientation_body)),
  ncol = 1,
  heights = c(8, 44, 4, 8, 68)
)
grDevices::dev.off()

save_manuscript_plot(
  control_panel,
  file.path(PANEL_DIR, "panel_a_textual_adjustment"),
  width_mm = 183,
  height_mm = 66
)

save_manuscript_plot(
  orientation_panel,
  file.path(PANEL_DIR, "panel_b_narrative_orientation"),
  width_mm = 183,
  height_mm = 88
)

save_manuscript_plot(
  combined_figure,
  file.path(PANEL_DIR, "figure_4"),
  width_mm = 183,
  height_mm = 132
)

message("Historical-robustness figure complete.")
