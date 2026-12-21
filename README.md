# Mental Embeddedness Across Literary History

Data and code for the analyses of mental embeddedness in English, French, and
Chinese narrative fiction. The package contains 106,545 chapters from 3,698
works, the annotation prompts, validation ratings, and figure source data.
Statistical reproduction starts from the supplied annotation results.

## Run the analyses

Use Python 3.10 or later, R, and the R package `groundhog`. The analyses were
tested with R 4.5.2 and package versions from 2026-02-01.

```bash
Rscript -e 'install.packages("groundhog", repos="https://cloud.r-project.org")'

python3 scripts/run_reproduction.py \
  --mode all-runnable \
  --workspace ../mental-embeddedness-reproduction
```

Run this command from the repository root. It copies the package to the chosen
workspace, refits the models, rebuilds the R figures and tables, and compares
the results with the reference statistics. Groundhog downloads the dated R
packages on first use. The chunk-level ordinal models take longer to fit than
the linear models.

Use a new workspace path for a fresh run. To continue an existing run, add
`--resume-workspace`. Individual stages can be run with `--mode core-models`,
`--mode contextual-models`, or `--mode displays`. With no workspace argument,
the runner creates a temporary directory and prints its location.

To check an existing reproduction:

```bash
python3 scripts/check_reproduction.py --workspace ../mental-embeddedness-reproduction
```

## Analyses and outputs

Scripts are listed in run order, with paths relative to `analysis/`.

| Analysis | Script | Supplementary Text |
| --- | --- | --- |
| Whalen benchmark | `workflows/01_measure_validation/01_run_whalen_benchmark.R` | S3.1 |
| Original human validation, 60 passages per language | `workflows/01_measure_validation/02_run_historical_human_alignment.R` | S3.2 |
| Additional Chinese validation, 120 passages | `workflows/01_measure_validation/03_run_chinese_period_validation.R` | S3.2 |
| Dictionary and embedding convergence | `workflows/01_measure_validation/04_run_lexical_semantic_validation.R` | S3.3 |
| Narrative-orientation contrasts and historical associations | `workflows/01_measure_validation/05_run_genre_validation.R` | S3.4, S4.4 |
| Primary historical trends | `workflows/02_historical_change/01_run_primary_year_trends.R` | S4.1 |
| Social-interaction and syntax controls | `workflows/02_historical_change/02_run_controlled_models.R` | S4.3 |
| Chinese register and pre-1900 checks | `workflows/02_historical_change/03_run_chinese_register_period_checks.R` | S4.1 |
| Chapter mean and work-level aggregation | `workflows/03_robustness/01_run_outcome_aggregation.R` | S4.5 |
| Chunk-size and prompt sensitivity | `workflows/03_robustness/02_run_chunk_prompt_sensitivity.R` | S4.5 |
| Chunk-level ordinal models | `workflows/03_robustness/03_run_chunk_ordinal_year_trends.R` | S4.5 |
| Exploratory eleven-category and shiqing-exclusion models | `workflows/03_robustness/04_run_chinese_portal_exploratory.R` | S4.4, S7 |
| Chapter-level macro-social models | `workflows/04_macro_social_context/01_run_chapter_level_macro_models.R` | S5 |
| Annual macro-social models with AR(1) correlation | `workflows/04_macro_social_context/02_run_language_year_macro_models.R` | S5 |
| Annual cooperation/deception lexical trends | `workflows/05_semantic_context/01_run_cooperation_deception_context.R` | S6 |

The three primary historical models were preregistered. Registration updates,
adjustments, and additional analyses are described in Supplementary Text S7.

Model results are written under `analysis/results/`. Figure and table scripts
are under `analysis/workflows/06_figures_and_tables/` and export the plotted
source data. The [display index](analysis/results/06_figures_and_tables/display_index.csv)
maps scripts and output files to Figures 1–5, Supplementary Figures S1–S9,
and Supplementary Tables S1–S13. The Figure 1 script produces the scatter
panel. The explanatory artwork was assembled manually.

## Data and measurement

- `data/chapters.csv` contains chapter outcomes and covariates. Join work
  titles, authors, dates, and collections from `data/works.csv` using `work_id`.
- `data/validation/` contains the benchmark scores, human ratings, linguistic
  measures, narrative-orientation samples, Chinese register labels, and the
  eleven-category portal sample.
- `data/robustness/` contains the chapter outcomes from alternative chunk sizes
  and prompts. Chunk records in `data/semantic_context/` link to the chapter
  table through `language`, `batch_id`, and `sample_id`.
- `data/macro_social/` contains GDP and urbanization source series, national
  assignments, and annual inputs. `data/lexicons/` contains seed terms, spelling
  variants, candidate screening, and the final dictionaries.

The primary outcome, `tom_level_chapter_max`, is the highest annotated
mental-state level in each chapter. `tom_level_chapter_instance_mean` is the
mean mental-state level across all valid annotation outputs within a chapter.

## Annotation and measurement code

`annotation/` contains the annotation pipeline, prompts, configuration files,
examples, and metadata-based narrative-orientation classifier.
`analysis/shared/python/` contains tools for historical fastText training,
dictionary construction, and lexical scoring.

The Whalen annotation scripts use `data/whalen_benchmark.csv`. Re-annotating
historical texts requires the source texts. Python dependencies for these tools
are listed in `requirements.txt`, including `FlagEmbedding` for BGE-M3.
Statistical reproduction uses the supplied scores and requires no API calls.

## Sources

The Whalen materials are from [Whalen, Zunshine, and Holquist (2015)](https://doi.org/10.3389/fpsyg.2015.01778),
published under CC BY. The French and Chinese translations were prepared for this study.

The historical series come from Our World in Data's editions of the
[Maddison Project Database for GDP per capita](https://ourworldindata.org/grapher/gdp-per-capita-maddison-project-database)
and [HYDE for the urban population share](https://ourworldindata.org/grapher/long-term-urban-population-region).
The original terms of use apply to both datasets.
