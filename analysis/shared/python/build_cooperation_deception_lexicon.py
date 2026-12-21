#!/usr/bin/env python3
"""Build reviewed cooperation and deception dictionaries.

1. Prepare theory seeds and reviewed variants.
2. Retrieve or reuse semantic-neighbour candidates.
3. Apply screening decisions and write final dictionaries.

FastText neighbours enter the final dictionary only when retained in the
manual screening recorded in CURATED_EMBEDDING_INCLUSIONS.
"""

from __future__ import annotations

import argparse
import re
import unicodedata
from collections import Counter
from pathlib import Path

import pandas as pd

PROJECT_ROOT = Path(__file__).resolve().parents[3]


LEXICON_DIR = PROJECT_ROOT / "data" / "lexicons"

LANGUAGES = ("chinese", "english", "french")

SEEDS: dict[str, dict[str, list[str]]] = {
    "english": {
        "cooperation": [
            "cooperate",
            "help",
            "aid",
            "support",
            "protect",
            "rescue",
            "ally",
            "friend",
            "together",
            "promise",
            "agree",
            "counsel",
        ],
        "deception": [
            "deceive",
            "lie",
            "false",
            "pretend",
            "feign",
            "disguise",
            "conceal",
            "trick",
            "cheat",
            "betray",
            "plot",
            "trap",
            "ruse",
        ],
    },
    "french": {
        "cooperation": [
            "coopérer",
            "aide",
            "assistance",
            "soutien",
            "protéger",
            "sauver",
            "allié",
            "ami",
            "ensemble",
            "promesse",
            "accord",
            "conseil",
        ],
        "deception": [
            "tromper",
            "mensonge",
            "faux",
            "prétendre",
            "feindre",
            "déguiser",
            "cacher",
            "ruse",
            "fraude",
            "trahir",
            "complot",
            "piège",
            "prétexte",
        ],
    },
    "chinese": {
        "cooperation": [
            "合作",
            "帮助",
            "援助",
            "支持",
            "保护",
            "搭救",
            "结盟",
            "朋友",
            "一起",
            "承诺",
            "约定",
            "商议",
        ],
        "deception": [
            "欺骗",
            "说谎",
            "虚假",
            "假装",
            "佯装",
            "伪装",
            "隐瞒",
            "诡计",
            "诈骗",
            "背叛",
            "阴谋",
            "陷阱",
            "诱骗",
        ],
    },
}

# Expand the theory seeds with inflectional, historical-spelling, and
# language-specific variants for semantic screening.
VARIANTS: dict[str, dict[str, dict[str, list[str]]]] = {
    "english": {
        "cooperation": {
            "cooperate": ["cooperation", "collaborate", "collaboration"],
            "help": ["helped", "helping", "assist", "assistance"],
            "aid": ["aided"],
            "support": ["supported"],
            "protect": ["protection", "defend", "defence", "defense"],
            "rescue": ["rescued", "save", "saved", "succour", "succor"],
            "ally": [
                "alliance",
                "allies",
                "allied",
                "league",
                "confederacy",
                "confederate",
                "unite",
                "united",
                "union",
            ],
            "friend": ["friends", "friendship", "companion", "comrade", "partner", "partnership"],
            "together": ["join", "joined", "joining"],
            "promise": ["promised", "consent"],
            "agree": ["agreed", "agreement"],
            "counsel": ["advise", "advice"],
        },
        "deception": {
            "deceive": ["deceived", "deceit", "deceitful", "deception"],
            "lie": ["lied", "liar", "falsehood"],
            "false": [],
            "pretend": ["pretended"],
            "feign": ["feigned"],
            "disguise": ["disguised", "counterfeit", "impostor", "imposture"],
            "conceal": ["concealed", "hide", "hidden"],
            "trick": ["tricked", "stratagem", "swindle", "swindler", "knavery"],
            "cheat": ["cheated", "fraud", "fraudulent", "guile", "cunning"],
            "betray": [
                "betrayed",
                "betrayal",
                "treachery",
                "treacherous",
                "perfidy",
                "perfidious",
                "dissemble",
                "dissimulation",
            ],
            "plot": ["plotted"],
            "trap": [],
            "ruse": [],
        },
    },
    "french": {
        "cooperation": {
            "coopérer": ["coopération", "collaboration", "collaborer"],
            "aide": ["aider", "aidé", "aidée"],
            "assistance": ["assister"],
            "soutien": ["soutenir"],
            "protéger": ["protégé", "protection", "défendre", "défense"],
            "sauver": ["sauvé", "sauvée", "secours", "secourir"],
            "allié": [
                "alliés",
                "alliée",
                "alliées",
                "alliance",
                "ligue",
                "union",
                "unir",
                "uni",
                "unis",
                "unie",
            ],
            "ami": ["amis", "amie", "amies", "amitié", "compagnon", "compagnons", "camarade"],
            "ensemble": ["joindre", "rejoindre"],
            "promesse": ["promettre"],
            "accord": [],
            "conseil": ["conseiller"],
        },
        "deception": {
            "tromper": [
                "trompe",
                "trompes",
                "trompent",
                "trompa",
                "trompai",
                "trompait",
                "trompoit",
                "trompé",
                "trompée",
                "trompés",
                "trompées",
                "tromperie",
                "tromperies",
                "trompeur",
                "trompeurs",
                "decevoir",
                "décevoir",
                "decu",
                "deçû",
                "déçu",
                "deçue",
                "déçue",
                "deception",
                "déception",
            ],
            "mensonge": [
                "mensonges",
                "mensonger",
                "mensongère",
                "mentir",
                "ment",
                "menti",
                "mentit",
                "mentait",
                "mentoit",
                "menteur",
                "menteurs",
                "menteuse",
                "menteuses",
            ],
            "faux": [
                "faulx",
                "fausse",
                "faulsse",
                "fausses",
                "fausseté",
                "faussetés",
                "faulseté",
                "fraudeur",
            ],
            "prétendre": [
                "pretendre",
                "prétexte",
                "pretexte",
                "prétextes",
                "pretextes",
                "pretexta",
                "prétexta",
            ],
            "feindre": ["feint", "feinte", "feintes", "feignit", "feignait", "feignoit"],
            "déguiser": [
                "deguiser",
                "déguisé",
                "deguise",
                "déguisée",
                "déguisement",
                "deguisement",
                "déguisements",
                "contrefaire",
                "contrefait",
                "contrefaite",
                "contrefaits",
                "contrefaites",
                "contrefaçon",
            ],
            "cacher": [
                "cache",
                "caché",
                "cachée",
                "cachés",
                "cachées",
                "cacha",
                "cachait",
                "cachoit",
                "dissimuler",
                "dissimule",
                "dissimulé",
                "dissimulée",
                "dissimula",
                "dissimulait",
                "dissimuloit",
                "dissimulation",
            ],
            "ruse": [
                "ruses",
                "rusé",
                "rusée",
                "rusés",
                "rusées",
                "stratagème",
                "stratageme",
                "stratagèmes",
                "stratagemes",
                "artifice",
                "artifices",
                "simulation",
                "simuler",
                "simulé",
                "simulée",
            ],
            "fraude": [
                "fraudes",
                "frauduleux",
                "fourbe",
                "fourbes",
                "fourberie",
                "fourberies",
                "abus",
                "abuser",
                "abusé",
                "abusée",
                "abusa",
                "abusait",
                "abusoit",
                "duper",
                "dupe",
                "dupé",
                "dupée",
                "dupes",
            ],
            "trahir": [
                "trahit",
                "trahi",
                "trahie",
                "trahison",
                "trahisons",
                "perfidie",
                "perfidies",
                "perfide",
                "perfides",
                "imposteur",
                "imposteurs",
                "imposture",
                "impostures",
                "hypocrisie",
                "hypocrite",
                "hypocrites",
            ],
            "complot": ["complots", "machination", "machinations"],
            "piège": [
                "piege",
                "pièges",
                "pieges",
                "piéger",
                "pieger",
                "embûche",
                "embuche",
                "embûches",
                "embuches",
            ],
            "prétexte": [],
        },
    },
    "chinese": {
        "cooperation": {
            "合作": ["协作", "协力", "合力"],
            "帮助": ["相助", "帮忙", "劝助", "接应", "救援", "协同"],
            "援助": ["支援", "救助"],
            "支持": ["扶持", "辅佐"],
            "保护": ["护送", "照应", "照顾", "庇护"],
            "搭救": ["相救", "营救"],
            "结盟": ["联合", "联手", "同盟", "联盟", "盟约"],
            "朋友": ["友谊", "交好", "和好", "同伴", "伙伴"],
            "一起": ["一同", "同行", "同去", "同心", "齐心"],
            "承诺": ["答应"],
            "约定": ["计议"],
            "商议": [],
        },
        "deception": {
            "欺骗": ["骗取", "哄骗", "蒙骗", "诓骗", "骗术", "谋害", "假话", "奸诈", "图谋"],
            "说谎": ["谎言", "撒谎"],
            "虚假": [],
            "假装": ["诈称", "诈降", "诈死", "冒充"],
            "佯装": [],
            "伪装": [],
            "隐瞒": ["欺瞒", "瞒哄"],
            "诡计": ["奸计", "圈套", "暗算", "诬陷", "诡诈", "诡谋", "心计"],
            "诈骗": [],
            "背叛": ["出卖", "叛变"],
            "阴谋": ["密谋"],
            "陷阱": [],
            "诱骗": [],
        },
    },
}

HISTORICAL_TERMS = {
    "english": {"succour", "defence", "perfidy", "perfidious"},
    "french": {
        "trompoit",
        "mentoit",
        "faulx",
        "faulsse",
        "faulseté",
        "feignoit",
        "cachoit",
        "dissimuloit",
        "abusoit",
        "decu",
        "deçû",
        "deguise",
        "deguiser",
        "deguisement",
        "piege",
        "pieges",
        "stratageme",
        "stratagemes",
    },
    "chinese": set(),
}


# Semantic neighbours retained after manual screening of the top 50
# candidates for each seed in the historical fastText models.
CURATED_EMBEDDING_INCLUSIONS: dict[str, dict[str, dict[str, list[str]]]] = {
    "chinese": {
        "cooperation": {
            "一起": ["一齐", "一块"],
            "保护": ["守护", "保全", "护卫", "护持"],
            "商议": ["商量", "商酌", "共议", "议事", "相商"],
            "帮助": ["协助", "扶助", "帮手", "救护", "出力"],
            "搭救": ["解救", "救出", "救活", "救回"],
            "朋友": ["好友", "结交", "交情", "世交"],
            "约定": ["议定", "相约", "说定"],
        },
        "deception": {
            "假装": ["装作", "假作", "装做", "假做", "假扮", "假意", "故作", "装出", "扮作"],
            "欺骗": ["骗人", "引诱", "蛊惑", "诬告", "陷害"],
            "诡计": ["毒计", "奸谋", "用计", "计谋", "伎俩", "机谋", "诱敌", "设计"],
            "说谎": ["胡说", "妄言", "大话", "鬼话"],
            "阴谋": ["离间", "谗言", "不轨"],
            "隐瞒": ["隐匿", "隐情", "抵赖"],
        },
    },
    "english": {
        "cooperation": {
            "support": ["supports", "supporting", "supporter", "supporters", "sustain", "uphold"],
            "counsel": [
                "counsell",
                "counsels",
                "counsellor",
                "counsellors",
                "counseller",
                "counsellour",
                "counsellours",
                "counselled",
                "counselling",
                "counsells",
                "councell",
                "counsell'd",
            ],
            "agree": ["agrees", "agreeth"],
            "promise": ["promises", "pledge", "vow", "promisse", "promis", "promist"],
            "protect": ["protects", "protected", "protecting", "preserve"],
            "rescue": ["rescuer", "rescuing"],
            "aid": ["assisting", "succouring", "succours", "aide", "furtherance"],
            "friend": ["friende", "frend", "helpmate"],
            "together": ["togeather"],
        },
        "deception": {
            "deceive": ["delude", "mislead", "deceives", "deceiving", "deceiver", "deceivers"],
            "lie": ["lye"],
            "false": ["untrue", "falsity", "falsest"],
            "feign": ["feigne", "feign'd", "feigning"],
            "pretend": ["pretends", "pretender"],
            "disguise": ["disguises", "disguising", "disguize", "disguis'd"],
            "conceal": ["conceals", "conceale", "concealing", "concealment", "conceal'd"],
            "trick": ["tricks", "tricke", "trickery", "knavish", "knave"],
            "cheat": ["cheating", "cheats", "cheaters"],
            "betray": ["betrays", "betrayer", "betraid", "betraying"],
            "plot": ["conspiracy", "plots", "scheme", "conspiracie", "intrigue"],
            "trap": ["snare", "traps"],
        },
    },
    "french": {
        "cooperation": {
            "soutien": ["soutient", "soutiens", "soutiennent", "appui", "sauvegarde"],
            "protéger": [
                "protegera",
                "préserver",
                "preserver",
                "protégez",
                "protegez",
                "protègent",
                "protegent",
                "protégés",
                "proteges",
                "abriter",
                "sauvegarder",
            ],
            "sauver": ["délivrer", "delivrer", "sauverait", "sauverai", "sauvant", "fauver"],
            "allié": ["allier"],
            "ensemble": ["ensemblement"],
            "promesse": ["promis", "serment"],
            "conseil": ["conseillere", "conseillère"],
        },
        "deception": {
            "tromper": ["trompera", "égarer", "egarer"],
            "faux": [],
            "prétendre": ["pretende", "prétende"],
            "déguiser": [
                "masquer",
                "voiler",
                "desguiser",
                "deguisa",
                "déguisant",
                "deguisant",
                "deguisez",
                "déguisez",
            ],
            "cacher": ["cachant", "dérober", "derober"],
            "ruse": ["supercherie"],
        },
    },
}


def strip_accents(text: str) -> str:
    return "".join(
        ch
        for ch in unicodedata.normalize("NFKD", text)
        if not unicodedata.combining(ch)
    )


def normalize_latin(text: str) -> str:
    text = str(text).lower()
    text = strip_accents(text)
    text = re.sub(r"[’']", "'", text)
    return text


def normalize_term(language: str, term: str) -> str:
    return term if language == "chinese" else normalize_latin(term)


def seed_rows() -> pd.DataFrame:
    rows = []
    for language, by_field in SEEDS.items():
        for semantic_field, seeds in by_field.items():
            for seed_term in seeds:
                rows.append({
                    "language": language,
                    "semantic_field": semantic_field,
                    "seed_term": seed_term,
                })
    return pd.DataFrame(rows)


def variant_rows() -> pd.DataFrame:
    rows = []
    for language, by_field in VARIANTS.items():
        for semantic_field, by_seed in by_field.items():
            for seed_term, terms in by_seed.items():
                for term in terms:
                    rows.append({
                        "language": language,
                        "semantic_field": semantic_field,
                        "seed_term": seed_term,
                        "candidate_term": term,
                        "expansion_source": (
                            "historical_or_inflectional_variant"
                            if term in HISTORICAL_TERMS.get(language, set())
                            else "manual_variant_or_translation_alignment"
                        ),
                    })
    return pd.DataFrame(rows)


def model_token_counts(model) -> Counter[str]:
    counts: Counter[str] = Counter()
    for word in model.wv.key_to_index:
        try:
            counts[word] = int(model.wv.get_vecattr(word, "count"))
        except KeyError:
            counts[word] = 0
    return counts


def merge_embedding_candidates(
    existing_df: pd.DataFrame,
    new_df: pd.DataFrame,
    replaced_languages: set[str],
) -> pd.DataFrame:
    pieces = []
    if not existing_df.empty:
        pieces.append(existing_df[~existing_df["language"].isin(replaced_languages)].copy())
    if not new_df.empty:
        pieces.append(new_df.copy())
    if not pieces:
        return pd.DataFrame()
    merged = pd.concat(pieces, ignore_index=True)
    dedupe_cols = [
        c
        for c in [
            "language",
            "semantic_field",
            "seed_term",
            "candidate_term",
            "expansion_source",
        ]
        if c in merged.columns
    ]
    if dedupe_cols:
        merged = merged.drop_duplicates(dedupe_cols, keep="last")
    return merged


def embedding_candidate_rows(
    language: str,
    model,
    counts: Counter[str],
    top_n: int,
) -> pd.DataFrame:
    rows = []
    vocab = set(model.wv.key_to_index)
    for semantic_field, seeds in SEEDS[language].items():
        for seed_term in seeds:
            seed_norm = normalize_term(language, seed_term)
            if seed_norm not in vocab:
                rows.append({
                    "language": language,
                    "semantic_field": semantic_field,
                    "seed_term": seed_term,
                    "candidate_term": "",
                    "expansion_source": "corpus_fasttext_neighbor",
                    "similarity": pd.NA,
                    "corpus_count": int(counts.get(seed_norm, 0)),
                    "candidate_rank": pd.NA,
                    "candidate_status": "seed_not_attested_or_below_min_count",
                })
                continue

            rank = 0
            for candidate, similarity in model.wv.most_similar(seed_norm, topn=top_n + 25):
                if candidate == seed_norm:
                    continue
                rank += 1
                rows.append({
                    "language": language,
                    "semantic_field": semantic_field,
                    "seed_term": seed_term,
                    "candidate_term": candidate,
                    "expansion_source": "corpus_fasttext_neighbor",
                    "similarity": float(similarity),
                    "corpus_count": int(counts.get(candidate, 0)),
                    "candidate_rank": rank,
                    "candidate_status": "generated_for_manual_screening",
                })
                if rank >= top_n:
                    break
    return pd.DataFrame(rows)


def curated_embedding_terms() -> set[tuple[str, str, str]]:
    terms: set[tuple[str, str, str]] = set()
    for language, by_field in CURATED_EMBEDDING_INCLUSIONS.items():
        for semantic_field, by_seed in by_field.items():
            for candidates in by_seed.values():
                for term in candidates:
                    terms.add((language, semantic_field, normalize_term(language, term)))
    return terms


def add_candidate(
    candidates: dict[tuple[str, str, str], dict],
    language: str,
    semantic_field: str,
    term: str,
    source_seed: str,
    generation_source: str,
    similarity=pd.NA,
    corpus_count=pd.NA,
    candidate_rank=pd.NA,
) -> None:
    if not isinstance(term, str) or not term.strip():
        return
    term = term.strip()
    normalized = normalize_term(language, term)
    key = (language, semantic_field, normalized)
    row = candidates.setdefault(
        key,
        {
            "language": language,
            "semantic_field": semantic_field,
            "term": term,
            "normalized_term": normalized,
            "source_seed": source_seed,
            "generation_sources": [],
            "max_similarity": pd.NA,
            "max_corpus_count": pd.NA,
            "best_candidate_rank": pd.NA,
        },
    )
    row["generation_sources"].append(generation_source)
    if source_seed and not row.get("source_seed"):
        row["source_seed"] = source_seed
    if pd.notna(similarity):
        row["max_similarity"] = (
            max(float(similarity), float(row["max_similarity"]))
            if pd.notna(row["max_similarity"])
            else float(similarity)
        )
    if pd.notna(corpus_count):
        row["max_corpus_count"] = (
            max(int(corpus_count), int(row["max_corpus_count"]))
            if pd.notna(row["max_corpus_count"])
            else int(corpus_count)
        )
    if pd.notna(candidate_rank):
        row["best_candidate_rank"] = (
            min(int(candidate_rank), int(row["best_candidate_rank"]))
            if pd.notna(row["best_candidate_rank"])
            else int(candidate_rank)
        )


def build_screened_candidates(
    seed_df: pd.DataFrame,
    variant_df: pd.DataFrame,
    embedding_df: pd.DataFrame | None,
) -> pd.DataFrame:
    candidates: dict[tuple[str, str, str], dict] = {}
    for row in seed_df.itertuples(index=False):
        add_candidate(
            candidates,
            row.language,
            row.semantic_field,
            row.seed_term,
            row.seed_term,
            "theory_seed",
        )
    for row in variant_df.itertuples(index=False):
        add_candidate(
            candidates,
            row.language,
            row.semantic_field,
            row.candidate_term,
            row.seed_term,
            row.expansion_source,
        )
    if embedding_df is not None and not embedding_df.empty:
        for row in embedding_df.itertuples(index=False):
            term = getattr(row, "candidate_term", "")
            if not isinstance(term, str) or not term.strip():
                continue
            add_candidate(
                candidates,
                row.language,
                row.semantic_field,
                term,
                row.seed_term,
                row.expansion_source,
                getattr(row, "similarity", pd.NA),
                getattr(row, "corpus_count", pd.NA),
                getattr(row, "candidate_rank", pd.NA),
            )

    curated_embedding = curated_embedding_terms()
    rows = []
    for key, row in sorted(candidates.items()):
        language, semantic_field, normalized = key
        sources = sorted(set(row["generation_sources"]))
        source_set = set(sources)
        if source_set & {
            "theory_seed",
            "manual_variant_or_translation_alignment",
            "historical_or_inflectional_variant",
        }:
            decision = "include_final"
            notes = (
                "Included as theory seed or manually specified "
                "historical/inflectional/translation-aligned variant."
            )
        elif key in curated_embedding:
            decision = "include_final"
            notes = "Included after manual screening of corpus-trained fastText neighbours."
        else:
            decision = "exclude"
            notes = (
                "Generated as a corpus-trained fastText neighbour but not retained "
                "in the reviewed final lexicon."
            )
        rows.append({
            **row,
            "generation_sources": ";".join(sources),
            "screening_decision": decision,
            "screening_notes": notes,
        })
    return pd.DataFrame(rows)


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--lexicon-dir", type=Path, default=LEXICON_DIR)
    parser.add_argument("--languages", nargs="+", choices=LANGUAGES, default=list(LANGUAGES))
    parser.add_argument("--top-n", type=int, default=50)
    parser.add_argument(
        "--skip-embeddings",
        action="store_true",
        help="Reuse the existing candidate table without loading fastText models.",
    )
    return parser.parse_args()


def main() -> None:
    args = parse_args()
    lexicon_dir = args.lexicon_dir
    candidate_path = lexicon_dir / "cooperation_deception_embedding_candidates.csv"
    if args.skip_embeddings and not candidate_path.is_file():
        raise FileNotFoundError(
            f"--skip-embeddings requires the existing candidate table: {candidate_path}"
        )
    lexicon_dir.mkdir(parents=True, exist_ok=True)

    # 1. Prepare theory seeds and reviewed variants.
    seed_df = seed_rows()
    variant_df = variant_rows()
    seed_df.to_csv(lexicon_dir / "cooperation_deception_seed_terms.csv", index=False)
    variant_df.to_csv(lexicon_dir / "cooperation_deception_historical_variants.csv", index=False)

    # 2. Retrieve or reuse semantic-neighbour candidates.
    if not candidate_path.exists() or candidate_path.stat().st_size == 0:
        existing_embedding_df = pd.DataFrame()
    else:
        existing_embedding_df = pd.read_csv(candidate_path)
        if "language" not in existing_embedding_df.columns:
            existing_embedding_df = pd.DataFrame()
    embedding_tables = []
    if not args.skip_embeddings:
        for language in args.languages:
            model_path = lexicon_dir / f"{language}_historical_fasttext.model"
            if not model_path.exists():
                raise FileNotFoundError(
                    f"Missing historical fastText model for {language}: {model_path}. "
                    "Train it first with "
                    "analysis/shared/python/train_historical_fasttext_models.py, "
                    "or run this builder with --skip-embeddings."
                )
            from gensim.models import FastText

            print(f"Loading historical fastText model for {language}: {model_path}", flush=True)
            model = FastText.load(str(model_path))
            counts = model_token_counts(model)
            embedding_tables.append(
                embedding_candidate_rows(language, model, counts, top_n=args.top_n),
            )

    new_embedding_df = (
        pd.concat(embedding_tables, ignore_index=True)
        if embedding_tables
        else pd.DataFrame()
    )
    embedding_df = (
        merge_embedding_candidates(existing_embedding_df, new_embedding_df, set(args.languages))
        if not args.skip_embeddings
        else existing_embedding_df
    )
    if not embedding_df.empty:
        embedding_df.to_csv(
            lexicon_dir / "cooperation_deception_embedding_candidates.csv",
            index=False,
        )
    else:
        (lexicon_dir / "cooperation_deception_embedding_candidates.csv").write_text(
            "language,semantic_field,seed_term,candidate_term,expansion_source,"
            "similarity,corpus_count,candidate_rank,candidate_status\n",
            encoding="utf-8",
        )

    # 3. Apply screening decisions and write final dictionaries.
    screened_df = build_screened_candidates(seed_df, variant_df, embedding_df)
    final_df = screened_df[screened_df["screening_decision"].eq("include_final")].copy()
    screened_df.to_csv(lexicon_dir / "cooperation_deception_screened_candidates.csv", index=False)
    final_df[[
        "language",
        "semantic_field",
        "term",
    ]].to_csv(lexicon_dir / "cooperation_deception_final_terms.csv", index=False)

    print(f"Seed terms: {len(seed_df)}")
    print(f"Variant candidates: {len(variant_df)}")
    print(f"Embedding candidates: {len(embedding_df)}")
    print(f"Final retained terms: {len(final_df)}")


if __name__ == "__main__":
    main()
