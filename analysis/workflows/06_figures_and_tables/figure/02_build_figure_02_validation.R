# Plot the four validation tests for mental embeddedness.
#
# 1. Read validation results and prepare the plotted summaries.
# 2. Plot recovery of predefined recursive levels.
# 3. Plot model-human and human-human agreement.
# 4. Plot convergence with lexical and semantic measures.
# 5. Plot narrative-orientation contrasts and selected literary examples.
# 6. Export the four panels and their source data.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"
groundhog.library(
  c("tidyverse", "patchwork", "ragg", "svglite"),
  GROUNDHOG_DATE
)
groundhog::show_startup()

try(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"), silent = TRUE)

source("analysis/shared/R/themes.R")

OUTPUT_DIR <- file.path(
  "analysis", "results", "06_figures_and_tables", "figure", "02_validation"
)
SOURCE_DATA_DIR <- file.path(OUTPUT_DIR, "source_data")
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(SOURCE_DATA_DIR, recursive = TRUE, showWarnings = FALSE)

WHALEN_LEVEL_TABLE <- file.path("analysis", "results",
  "01_measure_validation", "01_whalen_benchmark", "whalen_level_summary.csv"
)
HUMAN_AGREEMENT_TABLE <- file.path("analysis", "results",
  "01_measure_validation", "02_historical_human_alignment",
  "human_agreement_summary.csv"
)
DICTIONARY_CORRELATION_TABLE <- file.path("analysis", "results",
  "01_measure_validation", "03_lexical_semantic_validation",
  "02_dictionary_frequency", "primary_spearman_results.csv"
)
BGE_CORRELATION_TABLE <- file.path("analysis", "results",
  "01_measure_validation", "03_lexical_semantic_validation", "01_bge",
  "primary_spearman_results.csv"
)

LANGUAGE_COLORS <- FIGURE_LANGUAGE_COLORS
MODEL_COLORS <- FIGURE_VALIDATION_MODEL_COLORS
MODEL_SHAPES <- c("DeepSeek-V4-Pro" = 16, "GPT-4.1" = 17, "Claude Sonnet" = 15)
MODEL_LINETYPES <- c("DeepSeek-V4-Pro" = "solid", "GPT-4.1" = "dashed", "Claude Sonnet" = "dotted")

theme_validation <- function(base_size = 8.2) {
  theme_manuscript(base_size = base_size, base_family = "Helvetica") +
    theme(
      legend.title = element_blank(),
      legend.text = element_text(size = base_size - 0.5),
      legend.key.width = unit(0.7, "lines"),
      legend.key.height = unit(0.7, "lines"),
      axis.title.y = element_text(margin = margin(r = 3)),
      plot.tag = element_text(size = base_size + 1.5, face = "bold"),
      plot.tag.position = c(0.01, 0.99),
      plot.margin = margin(5, 5, 5, 5)
    )
}

COMPONENT_GENRE_COLORS <- c(
  "Social/psychological" = "#B45F7A",
  "Action/event-driven" = "#66747C"
)

transparent_theme <- theme(
  plot.background = element_rect(fill = "transparent", colour = NA),
  panel.background = element_rect(fill = "transparent", colour = NA),
  legend.background = element_rect(fill = "transparent", colour = NA),
  legend.box.background = element_rect(fill = "transparent", colour = NA)
)

# 1. Read validation results and prepare the plotted summaries --------------

# Compare mean predictions across models at each English benchmark level.
whalen_model <- read_csv(WHALEN_LEVEL_TABLE, show_col_types = FALSE) %>%
  filter(validation_type == "model_family") %>%
  rename(model_label = condition) %>%
  mutate(
    model_label = factor(model_label, levels = names(MODEL_COLORS)),
    ground_truth_level = as.numeric(ground_truth_level)
  )

# In historical chunks, model-rater agreement is compared with
# agreement between the two human raters in the same language.
human_agreement <- read_csv(HUMAN_AGREEMENT_TABLE, show_col_types = FALSE) %>%
  filter(comparison != "LLM vs mean human rating") %>%
  mutate(
    language = factor(language, levels = c("English", "French", "Chinese")),
    comparison = recode(
      comparison,
      "LLM vs rater 1" = "LLM–Rater A",
      "LLM vs rater 2" = "LLM–Rater B",
      "Rater 1 vs rater 2" = "Rater A–Rater B"
    ),
    comparison = factor(
      comparison,
      levels = c("LLM–Rater A", "LLM–Rater B", "Rater A–Rater B")
    )
  ) %>%
  transmute(
    language,
    comparison,
    icc = icc_a1,
    lower = icc_lower,
    upper = icc_upper
  )

# Plot Spearman correlations between chapter-level embeddedness and measures
# of mental-state, physical-action, and physical-description language.
dictionary_heatmap <- read_csv(DICTIONARY_CORRELATION_TABLE, show_col_types = FALSE) %>%
  filter(
    method == "spearman",
    metric %in% c(
      "mental_hits_per_1000",
      "physical_action_hits_per_1000",
      "physical_description_hits_per_1000",
      "mental_action_ratio_smooth",
      "mental_description_ratio_smooth"
    )
  ) %>%
  transmute(
    language = str_to_title(language),
    metric_key = recode(
      metric,
      mental_hits_per_1000 = "mental",
      physical_action_hits_per_1000 = "physical_action",
      physical_description_hits_per_1000 = "physical_description",
      mental_action_ratio_smooth = "mental_action",
      mental_description_ratio_smooth = "mental_description"
    ),
    estimate,
    p_value,
    n,
    method = "Word frequency"
  )

bge_heatmap <- read_csv(BGE_CORRELATION_TABLE, show_col_types = FALSE) %>%
  filter(
    method == "spearman",
    metric %in% c(
      "chapter_mental_similarity",
      "chapter_physical_verb_similarity",
      "chapter_physical_descriptor_similarity",
      "chapter_mental_action_ratio",
      "chapter_mental_description_ratio"
    )
  ) %>%
  transmute(
    language = str_to_title(language),
    metric_key = recode(
      metric,
      chapter_mental_similarity = "mental",
      chapter_physical_verb_similarity = "physical_action",
      chapter_physical_descriptor_similarity = "physical_description",
      chapter_mental_action_ratio = "mental_action",
      chapter_mental_description_ratio = "mental_description"
    ),
    estimate,
    p_value,
    n,
    method = "Semantic similarity"
  )

heatmap_data <- bind_rows(dictionary_heatmap, bge_heatmap) %>%
  mutate(
    method = factor(
      method,
      levels = c("Word frequency", "Semantic similarity")
    ),
    metric = recode(
      metric_key,
      mental = "Mental",
      physical_action = "Physical\naction",
      physical_description = "Physical\ndescription",
      mental_action = "Mental-to-action ratio",
      mental_description = "Mental-to-description ratio"
    ),
    label = sprintf("%.2f", estimate)
  )

heatmap_data <- heatmap_data %>%
  mutate(
    language_position = recode(language, Chinese = 1, French = 2, English = 3),
    metric_position = recode(
      metric_key,
      mental = 1,
      physical_action = 2,
      physical_description = 3,
      mental_action = 4.35,
      mental_description = 5.35
    )
  )

ANALYSIS_TABLE_DIR <- file.path(
  "analysis", "results", "01_measure_validation", "04_genre_validation"
)
model_data <- read_csv(
  file.path("data", "validation", "genre_validation_model_data.csv"),
  show_col_types = FALSE
)
genre_summary <- read_csv(
  file.path(ANALYSIS_TABLE_DIR, "genre_validation_summary.csv"),
  show_col_types = FALSE
)
genre_coefficients <- read_csv(
  file.path(ANALYSIS_TABLE_DIR, "genre_validation_coefficients.csv"),
  show_col_types = FALSE
)

length_effects <- genre_coefficients %>%
  filter(term == "length_z") %>%
  transmute(
    language,
    length_beta = estimate
  )

model_data <- model_data %>%
  left_join(length_effects, by = "language") %>%
  mutate(
    embeddedness_length_adjusted = embeddedness_max - length_beta * length_z
  )

language_levels <- c("English", "French", "Chinese")
genre_levels <- c("Action/event-driven", "Social/psychological")
genre_row_levels <- c(
  "English::Action/event-driven", "English::Social/psychological",
  "French::Action/event-driven", "French::Social/psychological",
  "Chinese::Action/event-driven", "Chinese::Social/psychological"
)
genre_colors <- FIGURE_GENRE_COLORS

# Select familiar literary examples with adequate chapter coverage.
selected_works <- tribble(
  ~language, ~genre, ~work_id, ~work_label, ~display_order,
  "English", "Social/psychological", "english:pg145", "Middlemarch", 1,
  "English", "Social/psychological", "english:pg6053", "Evelina", 2,
  "English", "Social/psychological", "english:pg4262", "The Golden Bowl", 3,
  "English", "Action/event-driven", "english:A21703", "Le Morte Darthur", 4,
  "English", "Action/event-driven", "english:pg60", "The Scarlet Pimpernel", 5,
  "English", "Action/event-driven", "english:pg521", "Robinson Crusoe", 6,
  "French", "Social/psychological", "french:bpt6k8720828p", "Clelia", 1,
  "French", "Social/psychological", "french:bpt6k79082", "The Grand Cyrus", 2,
  "French", "Social/psychological", "french:bpt6k5674694r", "Astrea", 3,
  "French", "Action/event-driven", "french:bpt6k3208644", "Lancelot of the Lake", 4,
  "French", "Action/event-driven", "french:bpt6k3135744", "Perceforest", 5,
  "French", "Action/event-driven", "french:bpt6k6586705z", "Tristan", 6,
  "Chinese", "Social/psychological", "chinese:\u7ea2\u697c\u68a6", "Dream of the Red Chamber", 1,
  "Chinese", "Social/psychological", "chinese:\u91d1\u74f6\u6885", "The Plum in the Golden Vase", 2,
  "Chinese", "Social/psychological", "chinese:\u6d77\u4e0a\u82b1\u5217\u4f20", "The Sing-song Girls of Shanghai", 3,
  "Chinese", "Action/event-driven", "chinese:\u804a\u658b\u5fd7\u5f02", "Strange Tales from a Chinese Studio", 4,
  "Chinese", "Action/event-driven", "chinese:\u641c\u795e\u8bb0", "In Search of the Supernatural", 5,
  "Chinese", "Action/event-driven", "chinese:\u6c34\u6d52\u4f20", "Water Margin", 6
) %>%
  mutate(
    language = factor(language, levels = language_levels),
    genre = factor(genre, levels = genre_levels)
  )

selected_data <- model_data %>%
  inner_join(
    selected_works,
    by = c("language", "genre", "work_id")
  )

selected_summary <- selected_data %>%
  group_by(
    language, genre, work_id, work_label, display_order,
    title, author, year, genre_source, genre_detail
  ) %>%
  summarise(
    n_chapters = n(),
    raw_mean_embeddedness = mean(embeddedness_max),
    adjusted_mean_embeddedness = mean(embeddedness_length_adjusted),
    adjusted_sd_embeddedness = sd(embeddedness_length_adjusted),
    adjusted_std_error = adjusted_sd_embeddedness / sqrt(n_chapters),
    adjusted_ci_lower = adjusted_mean_embeddedness - 1.96 * adjusted_std_error,
    adjusted_ci_upper = adjusted_mean_embeddedness + 1.96 * adjusted_std_error,
    .groups = "drop"
  ) %>%
  arrange(language, display_order)

work_means <- model_data %>%
  group_by(language, genre, work_id) %>%
  summarise(
    work_mean = mean(embeddedness_length_adjusted),
    .groups = "drop"
  ) %>%
  mutate(
    language = factor(language, levels = language_levels),
    genre = factor(genre, levels = genre_levels),
    genre_row = factor(
      paste(language, genre, sep = "::"),
      levels = genre_row_levels
    )
  )

genre_summary <- genre_summary %>%
  mutate(
    language = factor(language, levels = language_levels),
    genre = factor(genre, levels = genre_levels),
    genre_row = factor(
      paste(language, genre, sep = "::"),
      levels = genre_row_levels
    )
  )

significance_brackets <- genre_coefficients %>%
  filter(term == "genreSocial/psychological") %>%
  transmute(
    language = factor(language, levels = language_levels),
    x_tip = 3.55,
    x_bar = 3.66,
    x_label = 3.82,
    y_low = 1,
    y_high = 2,
    label = case_when(
      p_value < 0.001 ~ "***",
      p_value < 0.01 ~ "**",
      p_value < 0.05 ~ "*",
      TRUE ~ "ns"
    )
  )

work_label_levels <- selected_works %>%
  arrange(language, display_order) %>%
  pull(work_label)

selected_data <- selected_data %>%
  mutate(
    language = factor(language, levels = language_levels),
    genre = factor(genre, levels = genre_levels),
    work_label = factor(work_label, levels = rev(work_label_levels))
  )

selected_summary <- selected_summary %>%
  mutate(
    language = factor(language, levels = language_levels),
    genre = factor(genre, levels = genre_levels),
    work_label = factor(work_label, levels = rev(work_label_levels))
  )

# 2. Plot recovery of predefined recursive levels --------------------------

panel_a <- ggplot(
  whalen_model,
  aes(
    x = ground_truth_level,
    y = mean_predicted,
    colour = model_label,
    shape = model_label,
    linetype = model_label,
    group = model_label
  )
) +
  geom_abline(intercept = 0, slope = 1, colour = "grey84", linewidth = 0.42) +
  geom_errorbar(
    aes(ymin = mean_predicted - sd_predicted, ymax = mean_predicted + sd_predicted),
    width = 0.07,
    linewidth = 0.34,
    alpha = 0.9
  ) +
  geom_line(linewidth = 0.48, alpha = 0.82) +
  geom_point(size = 1.95, stroke = 0.45) +
  scale_colour_manual(values = MODEL_COLORS) +
  scale_shape_manual(values = MODEL_SHAPES) +
  scale_linetype_manual(values = MODEL_LINETYPES) +
  scale_x_continuous(breaks = 0:5) +
  scale_y_continuous(breaks = 0:6, limits = c(0, 6), expand = expansion(mult = c(0, 0.02))) +
  labs(
    x = "Benchmark mental-state level",
    y = "Predicted mental-state level"
  ) +
  theme_validation() +
  theme(
    legend.position = "top",
    legend.text = element_text(size = 7.0),
    legend.key.width = grid::unit(0.55, "lines"),
    legend.spacing.x = grid::unit(0.10, "lines")
  )

component_a <- panel_a +
  guides(
    colour = guide_legend(nrow = 1, byrow = TRUE),
    shape = guide_legend(nrow = 1, byrow = TRUE),
    linetype = guide_legend(nrow = 1, byrow = TRUE)
  ) +
  theme(
    text = element_text(family = "Helvetica", colour = "#202428"),
    axis.title = element_text(size = 6.5),
    axis.text = element_text(size = 6.0),
    axis.line = element_line(linewidth = 0.30, colour = "#202428"),
    axis.ticks = element_line(linewidth = 0.30, colour = "#202428"),
    legend.position = "top",
    legend.justification = "left",
    legend.text = element_text(size = 4.8),
    legend.key.width = grid::unit(0.38, "lines"),
    legend.spacing.x = grid::unit(0.04, "lines"),
    plot.margin = margin(2, 2, 2, 2)
  ) +
  transparent_theme

# 3. Plot model-human and human-human agreement ----------------------------

panel_b <- ggplot(
  human_agreement,
  aes(x = language, y = icc, colour = language, group = comparison)
) +
  geom_errorbar(
    aes(ymin = lower, ymax = upper),
    width = 0.06,
    linewidth = 0.38,
    position = position_dodge(width = 0.48)
  ) +
  geom_point(
    aes(shape = comparison, fill = comparison),
    size = 2.05,
    stroke = 0.52,
    position = position_dodge(width = 0.48)
  ) +
  scale_colour_manual(values = LANGUAGE_COLORS, guide = "none") +
  scale_shape_manual(
    values = c("LLM–Rater A" = 16, "LLM–Rater B" = 17, "Rater A–Rater B" = 21)
  ) +
  scale_fill_manual(
    values = c("LLM–Rater A" = "grey25", "LLM–Rater B" = "grey25", "Rater A–Rater B" = "white"),
    guide = "none"
  ) +
  scale_y_continuous(
    limits = c(0, 1),
    breaks = seq(0, 1, 0.2),
    expand = expansion(mult = c(0, 0.03))
  ) +
  labs(x = NULL, y = "Intraclass correlation (ICC)") +
  theme_validation() +
  theme(
    legend.position = "top",
    legend.text = element_text(size = 7.0),
    legend.key.width = grid::unit(0.55, "lines"),
    legend.spacing.x = grid::unit(0.10, "lines"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  )

component_b <- panel_b +
  guides(shape = guide_legend(nrow = 1, byrow = TRUE)) +
  theme(
    text = element_text(family = "Helvetica", colour = "#202428"),
    axis.title = element_text(size = 6.5),
    axis.text = element_text(size = 6.0),
    axis.line = element_line(linewidth = 0.30, colour = "#202428"),
    axis.ticks = element_line(linewidth = 0.30, colour = "#202428"),
    panel.grid = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "top",
    legend.location = "plot",
    legend.justification = "center",
    legend.margin = margin(1, 0, 1, 0),
    legend.text = element_text(size = 4.8, margin = margin(l = 1.5, r = 2)),
    legend.key.width = grid::unit(0.38, "lines"),
    legend.spacing.x = grid::unit(0.04, "lines"),
    plot.margin = margin(3, 4, 4, 8)
  ) +
  transparent_theme

# 4. Plot convergence with lexical and semantic measures -------------------

component_c_data <- heatmap_data %>%
  mutate(
    display_x = case_when(
      metric_position == 1 ~ 1.00,
      metric_position == 2 ~ 1.54,
      metric_position == 3 ~ 2.18,
      metric_position == 4.35 ~ 2.90,
      metric_position == 5.35 ~ 3.46
    ),
    block_offset = if_else(method == "Word frequency", 3.30, 0),
    display_y = 1.10 + (language_position - 1) * 0.78 + block_offset
  )

language_label_data <- component_c_data %>%
  distinct(method, language, display_y) %>%
  mutate(display_x = 0.74)

proxy_column_labels <- tibble(
  display_x = c(1.00, 1.54, 2.18, 2.90, 3.46),
  metric_position = c(1, 2, 3, 4.35, 5.35)
) %>%
  mutate(
    label = recode(
      as.character(metric_position),
      `1` = "Mental\nstate",
      `2` = "Physical\naction",
      `3` = "Physical\ndescr.",
      `4.35` = "Mental /\naction",
      `5.35` = "Mental /\ndescr."
    ),
    label_y = 7.90
  )

proxy_block_titles <- tibble(
  label = c("Word frequency", "Semantic similarity"),
  display_x = 0.62,
  label_y = c(6.60, 3.50)
)

proxy_group_titles <- tibble(
  label = c("Base measures", "Ratios"),
  display_x = c(1.59, 3.18),
  label_y = 8.75
)

PANEL_C_MIN_TEXT_MM <- 6 / 2.845276

proxy_colorbar_data <- tibble(
  estimate = seq(-0.10, 0.50, length.out = 121)
) %>%
  mutate(
    display_x = scales::rescale(
      estimate,
      to = c(1.00, 3.46),
      from = c(-0.10, 0.50)
    ),
    display_y = -0.06
  )

proxy_colorbar_ticks <- tibble(
  estimate = c(-0.10, 0, 0.50),
  label = c("-0.1", "0.0", "0.5")
) %>%
  mutate(
    display_x = scales::rescale(
      estimate,
      to = c(1.00, 3.46),
      from = c(-0.10, 0.50)
    ),
    display_y = -0.38
  )

component_c <- ggplot(
  component_c_data,
  aes(x = display_x, y = display_y, fill = estimate)
) +
  geom_tile(
    colour = "white", linewidth = 0.45,
    width = 0.42, height = 0.74
  ) +
  geom_tile(
    data = proxy_colorbar_data,
    aes(x = display_x, y = display_y, fill = estimate),
    inherit.aes = FALSE,
    width = (3.46 - 1.00) / 120 * 1.02,
    height = 0.14
  ) +
  geom_text(
    aes(label = label),
    size = PANEL_C_MIN_TEXT_MM,
    colour = "grey15"
  ) +
  geom_text(
    data = language_label_data,
    aes(
      x = display_x,
      y = display_y,
      label = language,
      colour = language
    ),
    inherit.aes = FALSE,
    hjust = 1,
    fontface = "bold",
    family = "Helvetica",
    size = PANEL_C_MIN_TEXT_MM
  ) +
  geom_text(
    data = proxy_column_labels,
    aes(x = display_x, y = label_y, label = label),
    inherit.aes = FALSE,
    family = "Helvetica",
    size = PANEL_C_MIN_TEXT_MM,
    lineheight = 0.84
  ) +
  geom_text(
    data = proxy_block_titles,
    aes(x = display_x, y = label_y, label = label),
    inherit.aes = FALSE,
    hjust = 0,
    family = "Helvetica",
    fontface = "plain",
    colour = "#707070",
    size = PANEL_C_MIN_TEXT_MM
  ) +
  geom_text(
    data = proxy_group_titles,
    aes(x = display_x, y = label_y, label = label),
    inherit.aes = FALSE,
    family = "Helvetica",
    size = PANEL_C_MIN_TEXT_MM
  ) +
  annotate(
    "text",
    x = (1.00 + 3.46) / 2,
    y = 0.28,
    label = expression(paste("Spearman's ", rho)),
    family = "Helvetica",
    size = PANEL_C_MIN_TEXT_MM
  ) +
  geom_text(
    data = proxy_colorbar_ticks,
    aes(x = display_x, y = display_y, label = label),
    inherit.aes = FALSE,
    family = "Helvetica",
    size = PANEL_C_MIN_TEXT_MM
  ) +
  scale_colour_manual(values = FIGURE_LANGUAGE_COLORS, guide = "none") +
  scale_fill_gradientn(
    colours = c("#DCE8ED", "#FBF8F5", "#EDC6BD", "#DB9282"),
    values = scales::rescale(
      c(-0.10, 0, 0.25, 0.50),
      from = c(-0.10, 0.50)
    ),
    limits = c(-0.10, 0.50),
    breaks = c(-0.10, 0, 0.50),
    oob = scales::squish,
    guide = "none"
  ) +
  scale_x_continuous(
    breaks = NULL,
    expand = expansion(mult = 0)
  ) +
  scale_y_continuous(
    breaks = NULL,
    limits = c(-0.62, 9.12),
    expand = expansion(mult = 0)
  ) +
  labs(x = NULL, y = NULL) +
  coord_cartesian(xlim = c(-0.20, 3.78), clip = "off") +
  theme_manuscript(base_size = 6.2, base_family = "Helvetica") +
  theme(
    axis.text.x = element_blank(),
    axis.text.y = element_blank(),
    axis.line = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank(),
    legend.position = "none",
    plot.margin = margin(2, 2, 2, 2)
  ) +
  transparent_theme

# 5. Plot narrative-orientation contrasts and literary examples -------------

left_work_data <- work_means %>%
  mutate(
    display_y = case_when(
      language == "English" & genre == "Social/psychological" ~ 6,
      language == "English" & genre == "Action/event-driven" ~ 5,
      language == "French" & genre == "Social/psychological" ~ 4,
      language == "French" & genre == "Action/event-driven" ~ 3,
      language == "Chinese" & genre == "Social/psychological" ~ 2,
      language == "Chinese" & genre == "Action/event-driven" ~ 1
    )
  )

left_count_data <- genre_summary %>%
  mutate(
    display_y = case_when(
      language == "English" & genre == "Social/psychological" ~ 6,
      language == "English" & genre == "Action/event-driven" ~ 5,
      language == "French" & genre == "Social/psychological" ~ 4,
      language == "French" & genre == "Action/event-driven" ~ 3,
      language == "Chinese" & genre == "Social/psychological" ~ 2,
      language == "Chinese" & genre == "Action/event-driven" ~ 1
    ),
    count_label = paste0("n = ", n_works)
  )

left_language_labels <- tibble(
  language = factor(c("English", "French", "Chinese"), levels = language_levels),
  display_x = 0.05,
  display_y = c(5.5, 3.5, 1.5)
)

PANEL_D_LANGUAGE_TEXT_MM <- 6.6 / 2.845276

left_significance_data <- significance_brackets %>%
  mutate(
    y_low = case_when(
      language == "English" ~ 5,
      language == "French" ~ 3,
      language == "Chinese" ~ 1
    ),
    y_high = y_low + 1,
    x_tip = 3.24,
    x_bar = 3.34,
    x_label = 3.46
  )

component_d_left <- ggplot() +
  geom_hline(
    yintercept = c(2.5, 4.5),
    colour = "#D4D4D4",
    linewidth = 0.28
  ) +
  geom_boxplot(
    data = left_work_data,
    aes(
      x = work_mean,
      y = display_y,
      fill = genre,
      group = interaction(language, genre)
    ),
    orientation = "y",
    width = 0.34,
    outlier.shape = NA,
    alpha = 0.14,
    linewidth = 0.38,
    colour = "#333333"
  ) +
  geom_point(
    data = left_work_data %>% filter(work_mean <= 3.6),
    aes(x = work_mean, y = display_y, colour = genre),
    position = position_jitter(width = 0, height = 0.13, seed = 42),
    alpha = 0.34,
    size = 0.55,
    show.legend = FALSE
  ) +
  geom_segment(
    data = left_significance_data,
    aes(x = x_tip, xend = x_bar, y = y_low, yend = y_low),
    linewidth = 0.36,
    inherit.aes = FALSE
  ) +
  geom_segment(
    data = left_significance_data,
    aes(x = x_tip, xend = x_bar, y = y_high, yend = y_high),
    linewidth = 0.36,
    inherit.aes = FALSE
  ) +
  geom_segment(
    data = left_significance_data,
    aes(x = x_bar, xend = x_bar, y = y_low, yend = y_high),
    linewidth = 0.36,
    inherit.aes = FALSE
  ) +
  geom_text(
    data = left_significance_data,
    aes(x = x_label, y = (y_low + y_high) / 2, label = label),
    family = "Helvetica",
    fontface = "bold",
    size = 2.35,
    inherit.aes = FALSE
  ) +
  geom_text(
    data = left_count_data,
    aes(x = 0.46, y = display_y, label = count_label),
    inherit.aes = FALSE,
    hjust = 1,
    family = "Helvetica",
    size = PANEL_C_MIN_TEXT_MM,
    colour = "#646A6E"
  ) +
  geom_text(
    data = left_language_labels,
    aes(x = display_x, y = display_y, label = language),
    inherit.aes = FALSE,
    hjust = 1,
    family = "Helvetica",
    fontface = "bold",
    size = PANEL_D_LANGUAGE_TEXT_MM,
    colour = unname(FIGURE_LANGUAGE_COLORS[left_language_labels$language])
  ) +
  scale_colour_manual(values = COMPONENT_GENRE_COLORS, guide = "none") +
  scale_fill_manual(values = COMPONENT_GENRE_COLORS, guide = "none") +
  scale_x_continuous(
    limits = c(-0.6, 4.0),
    breaks = seq(1, 3.5, by = 0.5),
    expand = expansion(mult = 0)
  ) +
  scale_y_continuous(
    limits = c(0.5, 6.5),
    breaks = NULL,
    expand = expansion(mult = 0)
  ) +
  labs(
    x = "Mental-state level",
    y = NULL
  ) +
  coord_cartesian(xlim = c(0.5, 3.6), clip = "off") +
  theme_manuscript(base_size = 6.2, base_family = "Helvetica") +
  theme(
    axis.text = element_text(size = 6.0),
    axis.text.y = element_blank(),
    axis.title = element_text(size = 6.2),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    panel.grid = element_blank(),
    legend.position = "none",
    plot.margin = margin(2, 3, 2, 55)
  ) +
  transparent_theme

right_display_data <- selected_summary %>%
  mutate(
    display_y = case_when(
      language == "English" ~ 19 - display_order,
      language == "French" ~ 13 - display_order,
      language == "Chinese" ~ 7 - display_order
    )
  )

selected_label_colors <- unname(
  FIGURE_LANGUAGE_COLORS[as.character(right_display_data$language)]
)

component_d_right <- ggplot(right_display_data) +
  geom_hline(
    yintercept = c(6.5, 12.5),
    colour = "#C9C9C9",
    linewidth = 0.30
  ) +
  geom_errorbar(
    aes(
      y = display_y,
      xmin = adjusted_ci_lower,
      xmax = adjusted_ci_upper,
      colour = genre
    ),
    width = 0,
    orientation = "y",
    linewidth = 0.58
  ) +
  geom_point(
    aes(x = adjusted_mean_embeddedness, y = display_y, fill = genre),
    shape = 23,
    size = 2.05,
    stroke = 0.40,
    colour = "white"
  ) +
  geom_text(
    aes(x = 0.48, y = display_y, label = work_label),
    colour = selected_label_colors,
    hjust = 1,
    family = "Helvetica",
    size = PANEL_C_MIN_TEXT_MM,
    inherit.aes = FALSE
  ) +
  scale_colour_manual(values = COMPONENT_GENRE_COLORS, guide = "none") +
  scale_fill_manual(values = COMPONENT_GENRE_COLORS, guide = "none") +
  scale_x_continuous(
    limits = c(-0.6, 4.0),
    breaks = seq(1, 3.5, by = 0.5),
    expand = expansion(mult = 0)
  ) +
  scale_y_continuous(
    limits = c(0.5, 18.5),
    breaks = NULL,
    expand = expansion(mult = 0)
  ) +
  labs(
    x = "Mental-state level",
    y = NULL
  ) +
  coord_cartesian(xlim = c(0.5, 3.6), clip = "off") +
  theme_manuscript(base_size = 6.2, base_family = "Helvetica") +
  theme(
    axis.text = element_text(size = 6.0),
    axis.text.y = element_blank(),
    axis.title = element_text(size = 6.2),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    panel.grid = element_blank(),
    legend.position = "none",
    plot.margin = margin(2, 3, 2, 100)
  ) +
  transparent_theme

header_legend_data <- tibble(
  genre = factor(
    c("Social/psychological", "Action/event-driven"),
    levels = c("Social/psychological", "Action/event-driven")
  ),
  x = c(0.75, 0.90),
  label_x = c(0.77, 0.92),
  y = 0.50
)

component_d_header <- ggplot() +
  annotate(
    "text",
    x = -0.03,
    y = 0.50,
    label = "d",
    hjust = 0,
    family = "Helvetica",
    fontface = "bold",
    size = 2.75,
    colour = "#202428"
  ) +
  annotate(
    "text",
    x = 0.025,
    y = 0.50,
    label = "Validation against narrative orientations",
    hjust = 0,
    family = "Helvetica",
    fontface = "bold",
    size = 2.75,
    colour = "#202428"
  ) +
  geom_point(
    data = header_legend_data,
    aes(x = x, y = y, colour = genre),
    size = 2.0
  ) +
  geom_text(
    data = header_legend_data,
    aes(x = label_x, y = y, label = genre),
    hjust = 0,
    family = "Helvetica",
    size = 2.05,
    colour = "#202428"
  ) +
  scale_colour_manual(values = COMPONENT_GENRE_COLORS, guide = "none") +
  coord_cartesian(xlim = c(-0.04, 1), ylim = c(0, 1), clip = "off") +
  theme_void(base_family = "Helvetica") +
  theme(plot.margin = margin(0, 0, 0, 0)) +
  transparent_theme

component_d_content <- component_d_left + component_d_right +
  plot_layout(widths = c(80, 103))

component_d <- wrap_elements(full = component_d_header) / component_d_content +
  plot_layout(heights = c(8, 62))

# 6. Export the four panels and their source data --------------------------

write_csv(
  whalen_model,
  file.path(SOURCE_DATA_DIR, "panel_a_recovery_levels.csv")
)
write_csv(
  human_agreement,
  file.path(SOURCE_DATA_DIR, "panel_b_human_agreement.csv")
)
write_csv(
  heatmap_data,
  file.path(SOURCE_DATA_DIR, "panel_c_textual_proxies.csv")
)
write_csv(
  work_means,
  file.path(SOURCE_DATA_DIR, "panel_d_left_work_means.csv")
)
write_csv(
  significance_brackets,
  file.path(SOURCE_DATA_DIR, "panel_d_left_significance.csv")
)
write_csv(
  selected_summary,
  file.path(SOURCE_DATA_DIR, "panel_d_right_selected_works.csv")
)

save_component <- function(
  plot,
  filename,
  width_mm,
  height_mm,
  dpi = 600,
  background = "transparent"
) {
  base_path <- file.path(OUTPUT_DIR, filename)
  width_in <- width_mm / 25.4
  height_in <- height_mm / 25.4

  svglite::svglite(
    paste0(base_path, ".svg"),
    width = width_in,
    height = height_in,
    bg = background
  )
  print(plot)
  dev.off()

  grDevices::pdf(
    paste0(base_path, ".pdf"),
    width = width_in,
    height = height_in,
    family = "Helvetica",
    encoding = "WinAnsi.enc",
    useDingbats = FALSE,
    bg = background
  )
  print(plot)
  dev.off()

  ragg::agg_png(
    paste0(base_path, ".png"),
    width = width_in,
    height = height_in,
    units = "in",
    res = dpi,
    background = background
  )
  print(plot)
  dev.off()

  ragg::agg_tiff(
    paste0(base_path, ".tiff"),
    width = width_in,
    height = height_in,
    units = "in",
    res = dpi,
    compression = "lzw",
    background = background
  )
  print(plot)
  dev.off()
}

save_component(component_a, "panel_a_recovery_levels", 58, 58)
save_component(component_b, "panel_b_human_agreement", 58, 58)
save_component(component_c, "panel_c_textual_proxies", 58, 75)
save_component(component_d, "panel_d_narrative_orientation_validation", 183, 70)

message("Saved validation panels under: ", OUTPUT_DIR)
