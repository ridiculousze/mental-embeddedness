# List the annotation and metadata-classification prompts.

library(groundhog)

GROUNDHOG_DATE <- "2026-02-01"

groundhog.library("tidyverse", GROUNDHOG_DATE)
groundhog::show_startup()

OUTPUT_DIR <- file.path(
  "analysis", "results", "06_figures_and_tables", "supplement_table",
  "02_prompt_sources"
)
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

# Each row links to the prompt text used for that task and language.
prompt_sources <- tribble(
  ~task, ~language, ~prompt_scope, ~prompt_version, ~source_file,
  "Mental-state attribution", "English", "Historical chunks; all detected attributions", "tom_prompt_entext_en_v1", "annotation/prompts/tom_prompt_entext_en_v1.txt",
  "Mental-state attribution", "French", "Historical chunks and translated benchmark; all detected attributions", "tom_prompt_frtext_en_v1", "annotation/prompts/tom_prompt_frtext_en_v1.txt",
  "Mental-state attribution", "Chinese", "Historical chunks and translated benchmark; all detected attributions", "tom_prompt_zhtext_en_v1", "annotation/prompts/tom_prompt_zhtext_en_v1.txt",
  "Benchmark mental-state attribution", "English", "Original Whalen vignettes; all detected attributions", "tom_prompt_en_v1", "annotation/prompts/tom_prompt_en_v1.txt",
  "Social-interaction annotation", "English", "Chunk score averaged within chapter", "social_interaction_entext_en_v1", "annotation/prompts/social_interaction_entext_en_v1.txt",
  "Social-interaction annotation", "French", "Chunk score averaged within chapter", "social_interaction_frtext_en_v1", "annotation/prompts/social_interaction_frtext_en_v1.txt",
  "Social-interaction annotation", "Chinese", "Chunk score averaged within chapter", "social_interaction_zhtext_en_v1", "annotation/prompts/social_interaction_zhtext_en_v1.txt",
  "Deepest-only sensitivity annotation", "English", "Deepest attribution per chunk", "tom_prompt_entext_en_deepest_v1", "annotation/prompts/tom_prompt_entext_en_deepest_v1.txt",
  "Deepest-only sensitivity annotation", "French", "Deepest attribution per chunk", "tom_prompt_frtext_en_deepest_v1", "annotation/prompts/tom_prompt_frtext_en_deepest_v1.txt",
  "Deepest-only sensitivity annotation", "Chinese", "Deepest attribution per chunk", "tom_prompt_zhtext_en_deepest_v1", "annotation/prompts/tom_prompt_zhtext_en_deepest_v1.txt",
  "Metadata-only genre classification", "English", "Title, author, and publication year; EarlyPrint", "metadata_genre_title_author_year_gpt41_v1", "annotation/prompts/metadata_genre_title_author_year_gpt41_v1_english.txt",
  "Metadata-only genre classification", "French", "Title, author, and publication year", "metadata_genre_title_author_year_gpt41_v1", "annotation/prompts/metadata_genre_title_author_year_gpt41_v1_french.txt"
)

stopifnot(all(file.exists(prompt_sources$source_file)))

write_csv(
  prompt_sources,
  file.path(OUTPUT_DIR, "supp_table_s02_prompt_sources.csv")
)

message("Supplementary Table S2 prompt-source inventory complete.")
