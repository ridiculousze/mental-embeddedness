# Period-level corpus coverage for the primary historical analysis sample.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library("tidyverse", GROUNDHOG_DATE)
groundhog::show_startup()


INPUT_PATH <- file.path("data", "chapters.csv")
OUTPUT_DIR <- file.path("analysis", "results",
  "06_figures_and_tables", "supplement_table", "01_historical_coverage"
)
SOURCE_DIR <- OUTPUT_DIR
dir.create(SOURCE_DIR, recursive = TRUE, showWarnings = FALSE)
LANGUAGE_LEVELS <- c("English", "French", "Chinese")
LANGUAGE_LABELS <- c(english = "English", french = "French", chinese = "Chinese")
FINAL_BIN_START <- 1900

chapter_data <- read_csv(INPUT_PATH, show_col_types = FALSE) %>%
  transmute(
    language = recode(language, !!!LANGUAGE_LABELS),
    work_id = as.character(work_id),
    year = as.numeric(year)
  ) %>%
  filter(
    language %in% LANGUAGE_LEVELS,
    !is.na(work_id),
    is.finite(year),
    year >= 200,
    year <= 1950
  ) %>%
  mutate(
    language = factor(language, levels = LANGUAGE_LEVELS),
    bin_width = if_else(language == "Chinese", 100, 50),
    period_start = pmin(floor(year / bin_width) * bin_width, FINAL_BIN_START)
  )

period_counts <- chapter_data %>%
  group_by(language, bin_width, period_start) %>%
  summarise(
    n_works = n_distinct(work_id),
    n_chapters = n(),
    .groups = "drop"
  ) %>%
  group_by(language, bin_width) %>%
  group_modify(
    ~complete(
      .x,
      period_start = seq(
        min(.x$period_start),
        max(.x$period_start),
        by = .y$bin_width
      ),
      fill = list(n_works = 0L, n_chapters = 0L)
    )
  ) %>%
  mutate(
    period_end = if_else(
      period_start == FINAL_BIN_START,
      1950,
      period_start + bin_width - 1
    ),
    period = paste0(period_start, "-", period_end),
    row_type = "period"
  ) %>%
  ungroup() %>%
  arrange(language, period_start)

language_totals <- chapter_data %>%
  group_by(language) %>%
  summarise(
    period_start = Inf,
    period_end = Inf,
    bin_width = first(bin_width),
    period = "Total",
    n_works = n_distinct(work_id),
    n_chapters = n(),
    row_type = "total",
    .groups = "drop"
  )

table_data <- bind_rows(period_counts, language_totals) %>%
  mutate(language = factor(language, levels = LANGUAGE_LEVELS)) %>%
  arrange(language, period_start) %>%
  select(language, period, bin_width, n_works, n_chapters, row_type)

write_csv(
  table_data,
  file.path(SOURCE_DIR, "supp_table_s01_period_counts.csv")
)
write_csv(
  language_totals %>%
    select(language, n_works, n_chapters),
  file.path(SOURCE_DIR, "supp_table_s01_language_totals.csv")
)

message("Supplementary Table S1 period counts complete.")
