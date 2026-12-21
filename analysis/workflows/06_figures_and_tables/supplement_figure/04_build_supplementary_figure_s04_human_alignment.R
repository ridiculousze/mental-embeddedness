# Human–model calibration across historical time and sampling designs.
# 1. Read the original validation samples and their existing predictions.
# 2. Predict differences in the period-stratified Chinese sample.
# 3. Display the four samples with comparable difference scales.

library(groundhog)
groundhog.library(c("tidyverse", "lme4", "lmerTest", "emmeans",
                    "patchwork", "ragg", "svglite"), "2026-02-01")
groundhog::show_startup()
source("analysis/shared/R/themes.R")
ORIGINAL_DIR <- "analysis/results/01_measure_validation/02_historical_human_alignment"
PERIOD_DIR <- "analysis/results/01_measure_validation/06_chinese_period_validation"
FIGURE_DIR <- "analysis/results/06_figures_and_tables/supplement_figure/04_human_temporal_calibration"
SOURCE_DIR <- file.path(FIGURE_DIR, "source_data")
dir.create(SOURCE_DIR, recursive = TRUE, showWarnings = FALSE)

# 1. Retain the original samples and their adjusted predictions. -------------
original_items <- read_csv("data/validation/human_validation_items.csv",
                            show_col_types = FALSE) %>%
  transmute(language, sample = "Level-stratified", item = rater_item,
            publication_year, model_level = llm_tom_level,
            human_mean = mean_human_tom_level, difference = human_llm_difference)
original_predictions <- read_csv(file.path(ORIGINAL_DIR, "human_year_predictions.csv"),
                                  show_col_types = FALSE) %>%
  mutate(sample = "Level-stratified")

# 2. Use the existing fitted model without refitting or pooling samples. -----
period_items <- read_csv(file.path(PERIOD_DIR, "paired_ratings_with_differences.csv"),
                          show_col_types = FALSE)
period_long <- bind_rows(
  period_items %>% mutate(rater = "rater1", human_level = rater1),
  period_items %>% mutate(rater = "rater2", human_level = rater2)
) %>%
  mutate(difference = human_level - llm_level,
         difference_z = as.numeric(scale(difference)),
         year_z = as.numeric(scale(publication_year)),
         model_level = factor(llm_level), rater = factor(rater),
         passage = factor(rater_item_id))
frozen_models <- readRDS(file.path(PERIOD_DIR, "models.rds"))
period_fit <- frozen_models$human_discrepancy
period_frame <- model.frame(period_fit)
stopifnot(
  nrow(period_items) == 120, nrow(period_long) == 240,
  isTRUE(all.equal(period_frame$difference_z, period_long$difference_z)),
  isTRUE(all.equal(period_frame$year_z, period_long$year_z)),
  identical(as.character(period_frame$model_level), as.character(period_long$model_level)),
  identical(as.character(period_frame$rater), as.character(period_long$rater))
)
# Equal weighting matches the original display; only observed levels are used.
period_predictions <- emmeans::emmeans(
  period_fit, ~year_z,
  at = list(year_z = seq(min(period_long$year_z), max(period_long$year_z),
                         length.out = 100)),
  weights = "equal", lmer.df = "asymptotic"
) %>%
  as.data.frame() %>%
  transmute(
    language = "Chinese", sample = "Period-stratified",
    publication_year = year_z * sd(period_long$publication_year) +
      mean(period_long$publication_year),
    fitted_difference = emmean * sd(period_long$difference) +
      mean(period_long$difference),
    conf_low = (emmean - 1.96 * SE) * sd(period_long$difference) +
      mean(period_long$difference),
    conf_high = (emmean + 1.96 * SE) * sd(period_long$difference) +
      mean(period_long$difference)
  )
plot_items <- bind_rows(
  original_items,
  period_items %>% transmute(
    language = "Chinese", sample = "Period-stratified", item = rater_item_id,
    publication_year, model_level = llm_level,
    human_mean = mean_human, difference)
)
plot_predictions <- bind_rows(original_predictions, period_predictions)
write_csv(plot_items, file.path(SOURCE_DIR, "human_model_passage_differences.csv"))
write_csv(plot_predictions, file.path(SOURCE_DIR, "human_model_year_predictions.csv"))
write_csv(
  plot_items %>% group_by(language, sample) %>% summarise(
    n_passages = n(), year_min = min(publication_year),
    year_max = max(publication_year),
    n_before_1500 = sum(publication_year < 1500),
    model_level_min = min(model_level), model_level_max = max(model_level),
    .groups = "drop"),
  file.path(SOURCE_DIR, "sample_coverage.csv")
)

# 3. Share difference scales and distinguish the Chinese samples. ------------
# Source data and model coefficients use human minus model.
# Reverse signs only for display, exchanging the confidence bounds accordingly.
display_items <- plot_items %>% mutate(difference = -difference)
display_predictions <- plot_predictions %>%
  mutate(fitted_difference = -fitted_difference,
         lower_model_minus_human = -conf_high,
         upper_model_minus_human = -conf_low)
make_panel <- function(language_name, sample_name, tag,
                       show_y_title = FALSE, show_x_title = FALSE) {
  items <- display_items %>% filter(language == language_name, sample == sample_name)
  predictions <- display_predictions %>%
    filter(language == language_name, sample == sample_name)
  colour <- FIGURE_LANGUAGE_COLORS[[language_name]]
  date_limits <- c(1500, 1950)
  date_breaks <- c(1500, 1700, 1900)
  subtitle <- paste0(sample_name, " sample, n = ", nrow(items))
  ggplot() +
    geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.35,
               linetype = "dashed") +
    geom_ribbon(data = predictions,
                aes(x = publication_year, ymin = lower_model_minus_human,
                    ymax = upper_model_minus_human),
                fill = colour, alpha = 0.14, colour = NA) +
    geom_line(data = predictions,
              aes(x = publication_year, y = fitted_difference),
              colour = colour, linewidth = 0.65) +
    geom_point(data = items, aes(x = publication_year, y = difference),
               colour = colour, alpha = 0.5, size = 1.5,
               position = position_jitter(width = 3, height = 0.04, seed = 42)) +
    geom_rug(data = items, aes(x = publication_year), sides = "b",
             colour = colour, alpha = 0.25, linewidth = 0.25,
             length = unit(1.3, "mm")) +
    scale_x_continuous(breaks = date_breaks,
                        expand = expansion(mult = c(0.035, 0.035))) +
    scale_y_continuous(breaks = -2:4,
                        expand = expansion(mult = c(0.01, 0.025))) +
    coord_cartesian(xlim = date_limits, ylim = c(-2, 4)) +
    labs(title = language_name, subtitle = subtitle, tag = tag,
      x = if (show_x_title) "Publication or composition year" else NULL,
      y = if (show_y_title) "Model rating - human mean\n(mental-state levels)" else NULL) +
    theme_manuscript(base_size = 7.5) +
    theme(
      plot.title = element_text(colour = colour, size = 8.5, face = "bold",
                                margin = margin(b = 2)),
      plot.subtitle = element_text(size = 6.7, colour = "#545C62",
                                   margin = margin(b = 6)),
      plot.tag = element_text(size = 9, face = "bold"),
      axis.text = element_text(size = 7.1),
      axis.title = element_text(size = 7.6),
      plot.margin = margin(6, 8, 6, 6))
}
chinese_items <- display_items %>% filter(language == "Chinese") %>%
  mutate(sample = factor(sample, levels = c("Level-stratified", "Period-stratified")))
chinese_predictions <- display_predictions %>% filter(language == "Chinese") %>%
  mutate(sample = factor(sample, levels = c("Level-stratified", "Period-stratified")))
sample_labels <- c(
  "Level-stratified" = "Level-stratified (n = 60)",
  "Period-stratified" = "Period-stratified (n = 120)"
)
sample_colours <- c(
  "Level-stratified" = "#D6A28D",
  "Period-stratified" = FIGURE_LANGUAGE_COLORS[["Chinese"]]
)
chinese_panel <- ggplot() +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.35,
             linetype = "dashed") +
  geom_ribbon(data = chinese_predictions,
              aes(x = publication_year, ymin = lower_model_minus_human,
                  ymax = upper_model_minus_human,
                  fill = sample), alpha = 0.13, colour = NA) +
  geom_line(data = chinese_predictions,
            aes(x = publication_year, y = fitted_difference,
                colour = sample, linetype = sample), linewidth = 0.65) +
  geom_point(data = chinese_items,
             aes(x = publication_year, y = difference, colour = sample, shape = sample),
             alpha = 0.58, size = 1.5, stroke = 0.4,
             position = position_jitter(width = 3, height = 0.04, seed = 42)) +
  geom_rug(data = chinese_items,
           aes(x = publication_year, colour = sample), sides = "b",
           alpha = 0.22, linewidth = 0.25, length = unit(1.3, "mm"),
           show.legend = FALSE) +
  scale_colour_manual(values = sample_colours, labels = sample_labels, name = NULL) +
  scale_fill_manual(values = sample_colours, labels = sample_labels, guide = "none") +
  scale_shape_manual(values = c("Level-stratified" = 1, "Period-stratified" = 16),
                      labels = sample_labels, name = NULL) +
  scale_linetype_manual(values = c("Level-stratified" = "dashed",
                                   "Period-stratified" = "solid"),
                         labels = sample_labels, name = NULL) +
  scale_x_continuous(breaks = c(300, 800, 1300, 1800),
                      expand = expansion(mult = c(0.035, 0.035))) +
  scale_y_continuous(breaks = -2:4,
                      expand = expansion(mult = c(0.01, 0.025))) +
  coord_cartesian(xlim = c(300, 1950), ylim = c(-2, 4)) +
  labs(title = "Chinese",
        subtitle = "Level-stratified (n = 60)\nPeriod-stratified (n = 120)", tag = "c",
        x = "Publication or composition year", y = NULL) +
  theme_manuscript(base_size = 7.5) +
  theme(
    plot.title = element_text(colour = FIGURE_LANGUAGE_COLORS[["Chinese"]],
                              size = 8.5, face = "bold", margin = margin(b = 2)),
    plot.subtitle = element_text(size = 6.2, lineheight = 1.1,
                                 colour = "#545C62", margin = margin(b = 6)),
    plot.tag = element_text(size = 9, face = "bold"),
    axis.text = element_text(size = 7.1), axis.title = element_text(size = 7.6),
    legend.position = "none",
    plot.margin = margin(6, 8, 6, 6)
  )
figure <- wrap_plots(
  make_panel("English", "Level-stratified", "a",
              show_y_title = TRUE, show_x_title = TRUE),
  make_panel("French", "Level-stratified", "b", show_x_title = TRUE),
  chinese_panel, ncol = 3, guides = "keep", axis_titles = "collect_x"
) +
  plot_annotation(
    caption = "Above zero: model rated higher than humans. Below zero: model rated lower than humans.",
    theme = theme(plot.caption = element_text(
      family = "Helvetica", size = 6.5, colour = "#545C62", hjust = 0.5))
  )
# Measure the layout without opening a default graphics file.
grDevices::pdf(NULL)
figure_grob <- patchwork::patchworkGrob(figure)
grDevices::dev.off()
subtitle_slot <- which(figure_grob$layout$name == "subtitle-3")
key_labels <- grid::grobTree()
for (i in seq_along(sample_labels)) {
  key_y <- unit(1, "npc") - unit((i - 1) * 7.6 + 3.4, "pt")
  key_labels <- grid::addGrob(key_labels, grid::grobTree(
    grid::segmentsGrob(
      x0 = unit(0, "mm"), x1 = unit(6, "mm"), y0 = key_y, y1 = key_y,
      gp = grid::gpar(col = sample_colours[[i]], lwd = 1.6,
                      lty = if (i == 1) "dashed" else "solid")),
    grid::pointsGrob(
      x = unit(3, "mm"), y = key_y, pch = if (i == 1) 1 else 16,
      size = unit(1.5, "mm"),
      gp = grid::gpar(col = sample_colours[[i]], fill = "white", lwd = 0.8)),
    grid::textGrob(
      label = sample_labels[[i]], x = unit(7.5, "mm"), y = key_y,
      just = c("left", "centre"),
      gp = grid::gpar(fontfamily = "Helvetica", fontsize = 6.2, col = "#545C62"))
  ))
}
figure_grob$grobs[[subtitle_slot]] <- key_labels
figure_path <- file.path(FIGURE_DIR, "supp_figure_s04_human_temporal_calibration")
ggsave(paste0(figure_path, ".png"), figure_grob,
        width = 183, height = 82, units = "mm", dpi = 600,
        device = ragg::agg_png, bg = "white")
ggsave(paste0(figure_path, ".svg"), figure_grob,
        width = 183, height = 82, units = "mm", device = svglite::svglite,
        bg = "white")
ggsave(paste0(figure_path, ".pdf"), figure_grob,
        width = 183, height = 82, units = "mm", device = grDevices::pdf,
        family = "Helvetica", encoding = "WinAnsi.enc", useDingbats = FALSE,
        bg = "white")
ggsave(paste0(figure_path, ".tiff"), figure_grob,
        width = 183, height = 82, units = "mm", dpi = 600,
        device = ragg::agg_tiff, compression = "lzw", bg = "white")
ggsave(
  file.path(FIGURE_DIR, "supp_figure_s04_preview.png"), figure_grob,
  width = 183 / 25.4, height = 82 / 25.4, dpi = 240,
  device = ragg::agg_png, bg = "white")
message("Historical human–model calibration display complete.")
