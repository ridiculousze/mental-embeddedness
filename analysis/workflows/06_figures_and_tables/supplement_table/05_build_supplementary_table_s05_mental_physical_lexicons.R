# Assemble the BGE anchors and reviewed frequency dictionaries reported together.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library("tidyverse", GROUNDHOG_DATE)
groundhog::show_startup()

SEED_PATH <- file.path("data", "lexicons", "mental_physical_seed_terms.csv")
DICTIONARY_PATH <- file.path(
  "data", "lexicons", "mental_physical_final_terms.csv"
)
OUTPUT_DIR <- file.path(
  "analysis", "results", "06_figures_and_tables", "supplement_table",
  "05_mental_physical_lexicons"
)
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

bge_anchors <- read_csv(SEED_PATH, show_col_types = FALSE) %>%
  rename(term = seed_term) %>%
  group_by(language, semantic_field) %>%
  mutate(
    entry_order = row_number(),
    duplicate_within_field = duplicated(term) | duplicated(term, fromLast = TRUE)
  ) %>%
  ungroup() %>%
  transmute(
    resource_type = "bge_m3_anchor",
    resource_version = "shared-theory-seeds-v1",
    language,
    semantic_field,
    entry_order,
    term,
    duplicate_within_field
  )

frequency_dictionary <- read_csv(DICTIONARY_PATH, show_col_types = FALSE) %>%
  group_by(language, semantic_field) %>%
  mutate(
    entry_order = row_number(),
    duplicate_within_field = duplicated(term) | duplicated(term, fromLast = TRUE)
  ) %>%
  ungroup() %>%
  transmute(
    resource_type = "frequency_dictionary",
    resource_version = "mental-physical-expanded-fasttext-final",
    language,
    semantic_field,
    entry_order,
    term,
    duplicate_within_field
  )

lexical_resources <- bind_rows(bge_anchors, frequency_dictionary) %>%
  arrange(resource_type, language, semantic_field, entry_order) %>%
  mutate(
    duplicate_within_field = str_to_lower(as.character(duplicate_within_field))
  )

write_excel_csv(
  lexical_resources,
  file.path(
    OUTPUT_DIR,
    "supp_table_s05_mental_physical_lexicons.csv"
  )
)

message("Supplementary Table S5 lexical resources complete.")
