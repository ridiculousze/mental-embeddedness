# Social contexts accompanying historical change in mental embeddedness.
#
# Plot annual cooperation-minus-deception scores and fitted trends by embedding level.
# Matched 50-year summaries compare mental embeddedness with macro-social
# context, and joint-model coefficients summarize their associations.
# Temporal-autocorrelation models are reported separately.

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
  "analysis", "results", "06_figures_and_tables", "figure",
  "05_social_contexts"
)
FIGURE_DIR <- OUTPUT_DIR
PANEL_DIR <- OUTPUT_DIR
TABLE_DIR <- file.path(OUTPUT_DIR, "source_data")
dir.create(FIGURE_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(PANEL_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(TABLE_DIR, recursive = TRUE, showWarnings = FALSE)
SEMANTIC_YEAR_TABLE <- file.path("analysis", "results",
  "04_semantic_context", "01_cooperation_deception",
  "annual_semantic_context.csv"
)
SEMANTIC_MODEL_TABLE <- file.path("analysis", "results",
  "04_semantic_context", "01_cooperation_deception",
  "weighted_annual_semantic_context_trends.csv"
)
TOM_MACRO_TABLE <- file.path(
  "data", "macro_social", "chapter_region_mapping.csv"
)
MACRO_YEAR_TABLE <- file.path("data", "macro_social", "annual_macro_social_data.csv")
CHAPTER_MACRO_COEFFICIENT_TABLE <- file.path("analysis", "results",
  "05_macro_social_context", "01_chapter_level_models",
  "chapter_level_model_coefficients.csv"
)

LANGUAGE_LEVELS <- c("English", "French", "Chinese")
MACRO_REGION_LEVELS <- c(
  "Britain\n(English)",
  "United States\n(English)",
  "France\n(French)",
  "China\n(Chinese)"
)
LEVEL_LABELS <- c(
  "ToM = 0" = "0",
  "ToM = 1" = "1",
  "ToM = 2" = "2",
  "ToM >= 3" = "3+"
)
LEVEL_COLORS <- c(
  "0" = "#596166",
  "1" = "#9AA2A6",
  "2" = "#687278",
  "3+" = "#30383D"
)
LEVEL_LINETYPES <- c(
  "0" = "22",
  "1" = "solid",
  "2" = "solid",
  "3+" = "solid"
)
SERIES_COLORS <- FIGURE_VARIABLE_COLORS
TRAJECTORY_COLORS <- c(
  "Mental embeddedness" = SERIES_COLORS[["Mental embeddedness"]],
  "Urbanization" = SERIES_COLORS[["Urbanization"]],
  "GDP per capita" = SERIES_COLORS[["GDP per capita"]]
)
TRAJECTORY_SHAPES <- c(
  "Mental embeddedness" = 16,
  "Urbanization" = 17,
  "GDP per capita" = 15
)
TRAJECTORY_LINETYPES <- c(
  "Mental embeddedness" = "solid",
  "Urbanization" = "longdash",
  "GDP per capita" = "dotted"
)
REGION_COLORS <- c(
  "Britain\n(English)" = "#356EB5",
  "United States\n(English)" = "#8CB8DD",
  "France\n(French)" = "#2C9B91",
  "China\n(Chinese)" = "#D9683A"
)
REGION_SHAPES <- c(
  "Britain\n(English)" = 16,
  "United States\n(English)" = 17,
  "France\n(French)" = 15,
  "China\n(Chinese)" = 18
)
REGION_LABELS <- c(
  "Britain\n(English)" = "Britain",
  "United States\n(English)" = "United States",
  "France\n(French)" = "France",
  "China\n(Chinese)" = "China"
)
theme_social_context <- function(base_size = 7.3) {
  theme_manuscript(base_size = base_size, base_family = "Helvetica") +
    theme(
      axis.title = element_text(size = base_size + 0.2),
      axis.text = element_text(size = base_size - 0.2, colour = "grey15"),
      legend.title = element_blank(),
      legend.text = element_text(size = base_size - 0.45),
      legend.key.width = unit(0.9, "lines"),
      legend.key.height = unit(0.72, "lines"),
      strip.text = element_text(size = base_size + 0.2, face = "bold"),
      plot.tag = element_text(size = base_size + 1.7, face = "bold"),
      plot.tag.position = c(0.006, 0.995),
      plot.margin = margin(4, 5, 4, 5)
    )
}

# All observed annual cells are shown. Point area reflects the number of chunks,
# and fitted trends weight years by that number. Level 0 provides a comparison
# for chunks without an attribution.
semantic_data <- read_csv(SEMANTIC_YEAR_TABLE, show_col_types = FALSE) %>%
  filter(tom_group %in% names(LEVEL_LABELS)) %>%
  mutate(
    language = factor(language, levels = LANGUAGE_LEVELS),
    mental_state_level = factor(
      recode(tom_group, !!!LEVEL_LABELS),
      levels = unname(LEVEL_LABELS)
    )
  ) %>%
  arrange(language, mental_state_level, publication_year)

semantic_predictions <- readRDS(
  file.path(dirname(SEMANTIC_MODEL_TABLE), "weighted_annual_predictions.rds")
) %>%
  mutate(
    mental_state_level = factor(
      recode(tom_group, !!!LEVEL_LABELS),
      levels = unname(LEVEL_LABELS)
    )
  )

semantic_slopes <- read_csv(SEMANTIC_MODEL_TABLE, show_col_types = FALSE) %>%
  filter(tom_group %in% names(LEVEL_LABELS)) %>%
  mutate(
    language = factor(language, levels = LANGUAGE_LEVELS),
    mental_state_level = factor(
      recode(tom_group, !!!LEVEL_LABELS),
      levels = unname(LEVEL_LABELS)
    )
  )

write_csv(
  semantic_data %>%
    select(language, mental_state_level, publication_year, mean_z_balance, n_chunks),
  file.path(TABLE_DIR, "panel_c_continuous_semantic_context_source_data.csv")
)
write_csv(
  semantic_slopes %>%
    select(
      language, mental_state_level, n_years, n_chunks, slope_per_century,
      se_per_year, t_value, p_value, r_squared
    ),
  file.path(TABLE_DIR, "panel_c_weighted_linear_trend_results.csv")
)

make_semantic_panel <- function(language_name) {
  ggplot(
    semantic_data %>% filter(language == language_name),
    aes(
      x = publication_year,
      y = mean_z_balance,
      colour = mental_state_level,
      linetype = mental_state_level,
      group = mental_state_level
    )
  ) +
    annotate(
      "rect",
      xmin = -Inf,
      xmax = Inf,
      ymin = 0,
      ymax = Inf,
      fill = "#F6F2EC",
      alpha = 0.60
    ) +
    annotate(
      "rect",
      xmin = -Inf,
      xmax = Inf,
      ymin = -Inf,
      ymax = 0,
      fill = "#EEF0F1",
      alpha = 0.60
    ) +
    geom_point(aes(size = n_chunks), alpha = 0.48, stroke = 0) +
    geom_line(
      data = semantic_predictions %>% filter(language == language_name),
      aes(y = fitted_balance),
      key_glyph = "smooth",
      linewidth = 0.66
    ) +
    scale_colour_manual(
      values = LEVEL_COLORS,
      guide = guide_legend(
        title.position = "left",
        override.aes = list(
          alpha = 1,
          linewidth = 0.55,
          shape = NA,
          linetype = unname(LEVEL_LINETYPES)
        )
      )
    ) +
    scale_linetype_manual(values = LEVEL_LINETYPES) +
    scale_size_area(max_size = 2.10, guide = "none") +
    scale_x_continuous(
      breaks = function(panel_limits) {
        if (panel_limits[[1]] < 1000) {
          c(300, 600, 900, 1200, 1500, 1800)
        } else {
          c(1500, 1600, 1700, 1800, 1900)
        }
      }
    ) +
    scale_y_continuous(breaks = c(-0.5, 0, 0.5)) +
    coord_cartesian(ylim = c(-0.82, 0.82)) +
    labs(
      title = language_name,
      x = "Publication or composition year",
      y = "z(cooperation terms) − z(deception terms)",
      colour = "Mental-state level",
      linetype = "Mental-state level"
    ) +
    theme_social_context() +
    theme(
      plot.title = element_text(
        size = 7.5,
        face = "bold",
        colour = FIGURE_LANGUAGE_COLORS[[language_name]],
        hjust = 0.5
      ),
      legend.position = "top",
      legend.justification = "center",
      legend.title = element_text(
        size = 6.4,
        colour = "grey20",
        margin = margin(r = 4)
      ),
      legend.key.width = unit(2.20, "lines"),
      plot.margin = margin(2, 5, 3, 5)
    )
}

panel_a_core <- wrap_plots(
  A = guide_area(),
  B = make_semantic_panel("English"),
  C = make_semantic_panel("French"),
  D = make_semantic_panel("Chinese"),
  design = "
    AAA
    BCD
  ",
  guides = "collect",
  axis_titles = "collect",
  heights = c(0.12, 1)
)

panel_a_annotation_theme <- theme(
  plot.title = element_text(
    family = "Helvetica",
    size = 7.8,
    face = "bold",
    hjust = 0,
    margin = margin(l = 14)
  )
)

panel_a <- panel_a_core +
  plot_annotation(
    title = "c    Cooperation versus deception terms in mental-state contexts",
    theme = panel_a_annotation_theme
  ) &
  theme(legend.position = "top")

# The trajectory comparison uses the same four region assignments and
# complete-case window as the chapter-level model. Separate measure facets use
# interpretable units and free vertical scales so that regional trajectories can
# be compared within each measure without imposing a common standardized scale.
# The joint model retains pooled chapter-level standardization.
# Lines connect period means without fitting an additional temporal model.
macro_yearly <- read_csv(MACRO_YEAR_TABLE, show_col_types = FALSE) %>%
  transmute(
    macro_code,
    year_int = as.integer(year),
    gdp_pc = as.numeric(gdp_per_capita),
    urban_share = as.numeric(urban_population_share)
  )

macro_chapters <- read_csv(TOM_MACRO_TABLE, show_col_types = FALSE) %>%
  mutate(
    macro_code = case_when(
      language == "chinese" ~ "CHN",
      language == "french" ~ "FRA",
      language == "english" & source_collection == "earlyprint" ~ "GBR",
      language == "english" & source_collection == "gutenberg" & gutenberg_region == "USA" ~ "USA",
      language == "english" & source_collection == "gutenberg" & gutenberg_region == "GBR" ~ "GBR",
      TRUE ~ NA_character_
    ),
    year_int = as.integer(round(year)),
    language = recode(
      language,
      english = "English",
      french = "French",
      chinese = "Chinese"
    ),
    macro_region = recode(
      macro_code,
      GBR = "Britain\n(English)",
      USA = "United States\n(English)",
      FRA = "France\n(French)",
      CHN = "China\n(Chinese)"
    )
  ) %>%
  filter(
    year_int >= 1500,
    year_int <= 1950,
    !is.na(macro_code),
    is.finite(tom_level_chapter_max),
    is.finite(text_length)
  ) %>%
  left_join(macro_yearly, by = c("macro_code", "year_int")) %>%
  filter(
    is.finite(gdp_pc),
    is.finite(urban_share),
    gdp_pc > 0,
    urban_share > 0
  )

macro_annual <- macro_chapters %>%
  group_by(macro_region, macro_code, language, year_int) %>%
  summarise(
    mental_embeddedness_raw = mean(tom_level_chapter_max),
    urbanization_raw = mean(log10(urban_share)),
    gdp_per_capita_raw = mean(log10(gdp_pc)),
    n_chapters = n(),
    n_works = n_distinct(work_id),
    .groups = "drop"
  ) %>%
  mutate(
    language = factor(language, levels = LANGUAGE_LEVELS),
    macro_region = factor(macro_region, levels = MACRO_REGION_LEVELS)
  )

write_csv(
  macro_annual,
  file.path(TABLE_DIR, "panel_a_macro_annual_source_data.csv")
)

trajectory_period_counts <- macro_chapters %>%
  mutate(
    macro_region = factor(macro_region, levels = MACRO_REGION_LEVELS),
    period_start = pmin(floor(year_int / 50) * 50, 1900)
  ) %>%
  group_by(macro_region, period_start) %>%
  summarise(
    n_works = n_distinct(work_id),
    .groups = "drop"
  )

trajectory_period_data <- macro_annual %>%
  pivot_longer(
    cols = c(
      mental_embeddedness_raw,
      urbanization_raw,
      gdp_per_capita_raw
    ),
    names_to = "series",
    values_to = "period_value"
  ) %>%
  mutate(
    series = recode(
      series,
      mental_embeddedness_raw = "Mental\nembeddedness",
      urbanization_raw = "Urbanization\n(log10)",
      gdp_per_capita_raw = "GDP per capita\n(log10)"
    ),
    period_start = pmin(floor(year_int / 50) * 50, 1900),
    period_mid = period_start + 25
  ) %>%
  group_by(macro_region, series, period_start, period_mid) %>%
  summarise(
    period_value = weighted.mean(period_value, n_chapters),
    n_chapters = sum(n_chapters),
    .groups = "drop"
  ) %>%
  left_join(
    trajectory_period_counts,
    by = c("macro_region", "period_start")
  ) %>%
  mutate(
    series = factor(
      series,
      levels = c(
        "Urbanization\n(log10)",
        "GDP per capita\n(log10)",
        "Mental\nembeddedness"
      )
    )
  ) %>%
  arrange(macro_region, series, period_start)

write_csv(
  trajectory_period_data %>%
    select(
      macro_region, period_start, period_mid, series, period_value,
      n_chapters, n_works
    ),
  file.path(TABLE_DIR, "panel_a_50year_trajectory_source_data.csv")
)

joint_model_coefficients <- read_csv(
  CHAPTER_MACRO_COEFFICIENT_TABLE,
  show_col_types = FALSE
) %>%
  filter(
    comparison_set == "primary",
    model == "gdp_urbanization",
    term %in% c("year_z", "log_gdp_z", "log_urban_z")
  ) %>%
  mutate(
    predictor = recode(
      term,
      year_z = "Common year trend",
      log_gdp_z = "GDP per capita",
      log_urban_z = "Urbanization"
    ),
    predictor = factor(
      predictor,
      levels = c("Urbanization", "GDP per capita", "Common year trend")
    ),
    p_report = coalesce(p_value_fdr, p_value),
    significance = case_when(
      p_report < 0.001 ~ "***",
      p_report < 0.01 ~ "**",
      p_report < 0.05 ~ "*",
      TRUE ~ "ns"
    )
  ) %>%
  transmute(
    predictor,
    estimate,
    standard_error,
    ci_lower,
    ci_upper,
    p_value,
    p_value_fdr,
    significance,
    n_chapters,
    n_works
  )

write_csv(
  joint_model_coefficients,
  file.path(TABLE_DIR, "panel_b_joint_model_coefficients.csv")
)

panel_b_urbanization <- ggplot(
  trajectory_period_data %>%
    filter(series == "Urbanization\n(log10)"),
  aes(
    x = period_mid,
    y = period_value,
    colour = macro_region,
    shape = macro_region,
    group = macro_region
  )
) +
  geom_line(linewidth = 0.62, alpha = 0.90) +
  geom_point(size = 1.35, alpha = 0.95, stroke = 0.15) +
  scale_colour_manual(
    values = REGION_COLORS,
    labels = REGION_LABELS
  ) +
  scale_shape_manual(
    values = REGION_SHAPES,
    labels = REGION_LABELS
  ) +
  scale_x_continuous(
    breaks = c(1525, 1725, 1925),
    labels = c("1500", "1700", "1900"),
    limits = c(1500, 1950),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  scale_y_continuous(
    labels = scales::label_number(big.mark = ",")
  ) +
  labs(
    x = NULL,
    y = "Urban population share (log10)",
    colour = "Region",
    shape = "Region"
  ) +
  theme_social_context() +
  theme(
    legend.position = "top",
    legend.justification = "center",
    legend.box.margin = margin(0, 0, -2, 0),
    plot.margin = margin(2, 3, 3, 3)
  )

panel_b_gdp <- ggplot(
  trajectory_period_data %>%
    filter(series == "GDP per capita\n(log10)"),
  aes(
    x = period_mid,
    y = period_value,
    colour = macro_region,
    shape = macro_region,
    group = macro_region
  )
) +
  geom_line(linewidth = 0.62, alpha = 0.90) +
  geom_point(size = 1.35, alpha = 0.95, stroke = 0.15) +
  scale_colour_manual(values = REGION_COLORS, labels = REGION_LABELS) +
  scale_shape_manual(values = REGION_SHAPES, labels = REGION_LABELS) +
  scale_x_continuous(
    breaks = c(1525, 1725, 1925),
    labels = c("1500", "1700", "1900"),
    limits = c(1500, 1950),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  scale_y_continuous(labels = scales::label_number(big.mark = ",")) +
  labs(
    x = "Year",
    y = "GDP per capita (log10)",
    colour = "Region",
    shape = "Region"
  ) +
  theme_social_context() +
  theme(
    legend.position = "top",
    legend.justification = "center",
    legend.box.margin = margin(0, 0, -2, 0),
    plot.margin = margin(2, 3, 3, 3)
  )

panel_b_mental <- ggplot(
  trajectory_period_data %>%
    filter(series == "Mental\nembeddedness"),
  aes(
    x = period_mid,
    y = period_value,
    colour = macro_region,
    shape = macro_region,
    group = macro_region
  )
) +
  geom_line(linewidth = 0.62, alpha = 0.90) +
  geom_point(size = 1.35, alpha = 0.95, stroke = 0.15) +
  scale_colour_manual(values = REGION_COLORS, labels = REGION_LABELS) +
  scale_shape_manual(values = REGION_SHAPES, labels = REGION_LABELS) +
  scale_x_continuous(
    breaks = c(1525, 1725, 1925),
    labels = c("1500", "1700", "1900"),
    limits = c(1500, 1950),
    expand = expansion(mult = c(0.01, 0.01))
  ) +
  scale_y_continuous(labels = scales::label_number(big.mark = ",")) +
  labs(
    x = NULL,
    y = "Mental-state level",
    colour = "Region",
    shape = "Region"
  ) +
  theme_social_context() +
  theme(
    legend.position = "top",
    legend.justification = "center",
    legend.box.margin = margin(0, 0, -2, 0),
    plot.margin = margin(2, 3, 3, 3)
  )

panel_b <- (
  panel_b_urbanization |
    panel_b_gdp |
    panel_b_mental
) +
  plot_layout(guides = "collect") +
  plot_annotation(
    title = "a    Regional historical trajectories",
    theme = theme(
      plot.title = element_text(
        family = "Helvetica",
        size = 7.8,
        face = "bold",
        hjust = 0,
        margin = margin(l = 14)
      )
    )
  ) &
  theme(legend.position = "top")

panel_c <- ggplot(
  joint_model_coefficients,
  aes(x = predictor, y = estimate)
) +
  geom_hline(yintercept = 0, linewidth = 0.30, colour = "grey72") +
  geom_errorbar(
    aes(ymin = ci_lower, ymax = ci_upper),
    width = 0.15,
    linewidth = 0.50,
    colour = "#58727C",
    alpha = 1
  ) +
  geom_point(
    shape = 16,
    size = 2.05,
    colour = "#58727C"
  ) +
  geom_text(
    aes(y = ci_upper + 0.006, label = significance),
    vjust = 0,
    size = 6.2,
    size.unit = "pt",
    colour = "#202428",
    show.legend = FALSE
  ) +
  scale_x_discrete(
    labels = c(
      "Urbanization" = "Urbanization",
      "GDP per capita" = "GDP per capita",
      "Common year trend" = "Common year trend"
    )
  ) +
  scale_y_continuous(
    breaks = c(0, 0.05, 0.10),
    limits = c(-0.005, 0.125),
    expand = expansion(mult = c(0, 0))
  ) +
  labs(
    title = "b    Joint model predicting mental-state level",
    x = NULL,
    y = "Standardized coefficient (β)"
  ) +
  theme_social_context(base_size = 7.0) +
  theme(
    plot.title = element_text(size = 7.0, face = "bold", hjust = 0),
    plot.title.position = "plot",
    panel.grid = element_blank(),
    axis.line.x = element_blank(),
    axis.ticks.x = element_blank(),
    axis.text.x = element_text(
      size = 6.2,
      angle = 35,
      hjust = 1,
      vjust = 1
    ),
    axis.text.y = element_text(size = 6.4),
    axis.title.y = element_text(size = 6.4),
    plot.margin = margin(5, 7, 4, 8)
  )

save_manuscript_plot(
  panel_a,
  file.path(PANEL_DIR, "panel_c_semantic_context"),
  width_mm = 183,
  height_mm = 68,
  unicode_pdf = TRUE
)
save_manuscript_plot(
  panel_b,
  file.path(PANEL_DIR, "panel_a_macro_trajectories"),
  width_mm = 123,
  height_mm = 65,
  unicode_pdf = TRUE
)
save_manuscript_plot(
  panel_c,
  file.path(PANEL_DIR, "panel_b_macro_coefficients"),
  width_mm = 60,
  height_mm = 65,
  unicode_pdf = TRUE
)
