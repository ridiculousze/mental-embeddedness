import csv
from pathlib import Path

from tom_llm_annotation.metrics.mental_physical_seeds import THEORY_SEEDS
from tom_llm_annotation.metrics.psychophysical_bge import (
    LEXICON_VERSION,
    THEORY_SEED_LEXICONS,
)


def test_bge_shared_lexicon_uses_frequency_theory_seeds():
    for language, fields in THEORY_SEEDS.items():
        bge_fields = THEORY_SEED_LEXICONS[language]
        assert bge_fields["mental_verbs"] == fields["mental"]
        assert bge_fields["physical_verbs"] == fields["physical_action"]
        assert bge_fields["physical_descriptors"] == fields["physical_description"]
    assert LEXICON_VERSION == "shared-theory-seeds-v1"


def test_frequency_seed_table_matches_shared_theory_seeds_exactly():
    project_root = Path(__file__).resolve().parents[2]
    seed_path = project_root / "data" / "lexicons" / "mental_physical_seed_terms.csv"

    observed = {
        language: {field: [] for field in fields}
        for language, fields in THEORY_SEEDS.items()
    }
    with seed_path.open(encoding="utf-8-sig", newline="") as source:
        for row in csv.DictReader(source):
            observed[row["language"]][row["semantic_field"]].append(row["seed_term"])

    assert observed == THEORY_SEEDS
