# Shared plotting theme for manuscript-oriented figures.

FIGURE_LANGUAGE_COLORS <- c(
  English = "#3B6FB6",
  French = "#2A9D8F",
  Chinese = "#C85C3A"
)

FIGURE_DEPTH_COLORS <- c(
  "Level 0" = "#C6CCD1",
  "Level 1" = "#89969E",
  "Level 2" = "#4F7481",
  "Level 3" = "#365F6B",
  "Level 4" = "#264E5A",
  "Level 5+" = "#173F4C",
  "Level >=3" = "#173F4C"
)

FIGURE_GENRE_COLORS <- c(
  "Action/event-driven" = "#3F748E",
  "Social/psychological" = "#B85F4B"
)

FIGURE_VARIABLE_COLORS <- c(
  "Mental embeddedness" = "#545C62",
  Urbanization = "#6B9AA3",
  "GDP per capita" = "#BD9255"
)

FIGURE_MODEL_COLORS <- c(
  primary = "#304A57",
  secondary = "#7D898F",
  tertiary = "#AAB2B6",
  comparison = "#607D88",
  baseline = "#C8CDD1"
)

FIGURE_VALIDATION_MODEL_COLORS <- c(
  "DeepSeek-V4-Pro" = "#6F4C9B",
  "GPT-4.1" = "#34383C",
  "Claude Sonnet" = "#8A9095"
)

FIGURE_VALIDATION_HEATMAP <- c(
  low = "#FFF4F1",
  high = "#C63C32"
)

theme_manuscript <- function(base_size = 7.3, base_family = "Helvetica") {
  theme_classic(base_size = base_size, base_family = base_family) +
    theme(
      text = element_text(family = base_family, colour = "#202428"),
      axis.line = element_line(linewidth = 0.32, colour = "#202428"),
      axis.ticks = element_line(linewidth = 0.32, colour = "#202428"),
      axis.title = element_text(size = base_size),
      axis.text = element_text(size = base_size - 0.5),
      legend.title = element_text(size = base_size - 0.2),
      legend.text = element_text(size = base_size - 0.5),
      strip.background = element_blank(),
      strip.text = element_text(size = base_size, face = "bold", colour = "#202428"),
      plot.title = element_text(size = base_size + 0.5, face = "bold", hjust = 0),
      plot.subtitle = element_text(size = base_size - 0.3, colour = "#5F686E", hjust = 0),
      plot.tag = element_text(size = base_size + 1.7, face = "bold", colour = "#202428"),
      panel.grid = element_blank(),
      plot.margin = margin(4, 5, 4, 5)
    )
}

save_manuscript_plot <- function(
  plot, base_path, width_mm, height_mm, dpi = 600, unicode_pdf = FALSE
) {
  width_in <- width_mm / 25.4
  height_in <- height_mm / 25.4

  dir.create(dirname(base_path), recursive = TRUE, showWarnings = FALSE)
  ggsave(
    paste0(base_path, ".png"), plot,
    width = width_in, height = height_in, dpi = dpi,
    device = ragg::agg_png, background = "white"
  )
  svglite::svglite(paste0(base_path, ".svg"), width = width_in, height = height_in)
  print(plot)
  dev.off()
  pdf_path <- paste0(base_path, ".pdf")
  # Greek letters and mathematical symbols require a Unicode font device.
  if (unicode_pdf && capabilities("aqua")) {
    grDevices::quartz(
      type = "pdf", file = pdf_path, width = width_in, height = height_in,
      family = "Helvetica"
    )
  } else if (unicode_pdf) {
    grDevices::cairo_pdf(
      pdf_path, width = width_in, height = height_in, family = "sans"
    )
  } else {
    grDevices::pdf(
      pdf_path, width = width_in, height = height_in,
      family = "Helvetica", encoding = "WinAnsi.enc", useDingbats = FALSE
    )
  }
  print(plot)
  dev.off()
  ragg::agg_tiff(
    paste0(base_path, ".tiff"), width = width_in, height = height_in,
    units = "in", res = dpi, compression = "lzw", background = "white"
  )
  print(plot)
  dev.off()
}
