#!/usr/bin/env python3
"""Build reviewed mental-state, physical-action, and physical-description dictionaries.

1. Prepare theory seeds and reviewed variants.
2. Retrieve or reuse semantic-neighbour candidates.
3. Apply screening decisions and write final dictionaries.

FastText neighbours enter the final dictionary only when retained in the
manual screening recorded in CURATED_EMBEDDING_INCLUSIONS.
"""

from __future__ import annotations

import argparse
import re
import sys
import unicodedata
from collections import Counter
from pathlib import Path

import pandas as pd

PROJECT_ROOT = Path(__file__).resolve().parents[3]
ANNOTATION_SRC = PROJECT_ROOT / "annotation" / "src"
if str(ANNOTATION_SRC) not in sys.path:
    sys.path.insert(0, str(ANNOTATION_SRC))

from tom_llm_annotation.metrics.mental_physical_seeds import THEORY_SEEDS

LEXICON_DIR = PROJECT_ROOT / "data" / "lexicons"

LANGUAGES = ("chinese", "english", "french")


VARIANTS: dict[str, dict[str, dict[str, list[str]]]] = {
    "english": {
        "mental": {
            "think": ["thinks", "thinking", "thought", "thoughts", "bethink"],
            "believe": ["believes", "believed", "belief", "beleive", "beleef"],
            "know": ["knows", "knew", "known", "knowledge"],
            "understand": ["understands", "understood", "understanding"],
            "remember": ["remembers", "remembered", "remembrance", "recollect", "recall"],
            "forget": ["forgot", "forgotten", "forgets"],
            "suppose": ["supposes", "supposed", "imagine", "imagined", "assume", "guess"],
            "wonder": ["wonders", "wondered", "doubt", "doubted", "suspect", "suspected"],
            "want": ["wants", "wanted", "need", "needed"],
            "wish": ["wishes", "wished", "desire", "desired"],
            "hope": ["hopes", "hoped"],
            "fear": ["fears", "feared", "afraid", "dread", "dreaded"],
            "love": ["loves", "loved", "like", "liked"],
            "intend": ["intends", "intended", "intention", "purpose", "resolve", "resolved"],
            "pretend": ["pretends", "pretended", "feign", "feigned"],
        },
        "physical_action": {
            "walk": ["walks", "walked", "walking"],
            "run": ["runs", "ran", "running"],
            "come": ["comes", "came", "coming"],
            "go": ["goes", "went", "going"],
            "sit": ["sits", "sat", "sitting"],
            "stand": ["stands", "stood", "standing"],
            "take": ["takes", "took", "taken"],
            "hold": ["holds", "held", "holding"],
            "carry": ["carries", "carried", "carrying"],
            "throw": ["throws", "threw", "thrown"],
            "eat": ["eats", "ate", "eating"],
            "drink": ["drinks", "drank", "drinking"],
            "sleep": ["sleeps", "slept", "sleeping"],
        },
        "physical_description": {
            "large": ["big", "huge"],
            "small": ["tiny"],
            "bright": ["shining", "brilliant"],
            "dark": ["darkness"],
            "hard": ["solid"],
            "soft": ["smooth"],
            "hot": ["warm", "burning"],
            "cold": ["cool", "freezing"],
            "heavy": ["weighty"],
            "light": ["lightweight"],
            "deep": ["shallow", "wide", "narrow"],
        },
    },
    "french": {
        "mental": {
            "penser": ["pense", "pensait", "pensoit", "pensé", "pensée", "pensées", "pensant"],
            "croire": ["croit", "croyoit", "croyait", "crut", "cru", "croyance"],
            "savoir": ["sait", "sçait", "savoit", "savait", "su"],
            "comprendre": ["comprend", "comprit", "compris", "comprenoit", "comprenait"],
            "souvenir": ["souvenir", "souvenait", "souvenoit", "rappeler", "rappelait"],
            "oublier": ["oublie", "oublia", "oublié", "oubli"],
            "supposer": ["suppose", "supposa", "supposait", "supposoit", "imaginer", "imagina"],
            "demander": ["douter", "doute", "doutait", "soupçonner", "soupçon"],
            "vouloir": ["veut", "voulait", "vouloit", "voulut"],
            "souhaiter": ["souhaite", "souhaita", "désirer", "desirer", "désir", "desir"],
            "espérer": ["esperer", "espère", "espérait", "esperoit", "espoir"],
            "craindre": ["craint", "craignait", "craignoit", "peur", "frayeur"],
            "aimer": ["aime", "aimait", "aimoit", "amour"],
            "intention": ["dessein", "projet", "résolution", "resolution"],
            "prétendre": [
                "pretendre",
                "prétend",
                "pretend",
                "prétexte",
                "pretexte",
                "feindre",
                "feint",
            ],
        },
        "physical_action": {
            "marcher": ["marche", "marcha", "marchait", "marchoit"],
            "courir": ["court", "courut", "courait", "couroit"],
            "venir": ["vient", "vint", "venu", "venoit"],
            "aller": ["va", "alla", "allait", "alloit"],
            "asseoir": ["assis", "assise", "asseoir"],
            "tenir": ["tient", "tenait", "tenoit", "tenu"],
            "prendre": ["prend", "prit", "pris", "prenoit"],
            "porter": ["porte", "porta", "portait", "portoit"],
            "jeter": ["jette", "jeta", "jetait", "jettoit"],
            "manger": ["mange", "mangea", "mangeait"],
            "boire": ["boit", "bu", "buvait"],
            "dormir": ["dort", "dormit", "dormait", "dormoit"],
        },
        "physical_description": {
            "clair": ["claire", "clarté", "clarte"],
            "sombre": ["obscur", "obscure"],
            "grand": ["grande", "grands", "grandes"],
            "petit": ["petite", "petits", "petites"],
            "dur": ["dure", "solide"],
            "doux": ["douce", "lisse"],
            "chaud": ["chaude", "brûlant", "brulant"],
            "froid": ["froide", "glacé", "glace"],
            "lourd": ["lourde"],
            "léger": ["leger", "légère", "legere"],
            "profond": ["profonde", "large", "étroit", "etroit"],
        },
    },
    "chinese": {
        "mental": {
            "认为": ["以为", "觉得", "认作"],
            "相信": ["信以为真", "确信"],
            "知道": ["晓得", "得知", "知晓", "明知"],
            "明白": ["懂得", "领会"],
            "理解": ["领悟", "会意"],
            "记得": ["记住", "忆起", "回忆"],
            "忘记": ["忘却", "遗忘"],
            "猜想": ["猜测", "料想", "推想", "揣度"],
            "疑惑": ["怀疑", "疑心", "疑虑"],
            "想要": ["欲要", "意欲"],
            "希望": ["盼望", "期望"],
            "害怕": ["恐惧", "畏惧", "担心"],
            "喜欢": ["喜爱", "爱慕"],
            "打算": ["计划", "决意", "立意"],
            "假装": ["佯装", "伪装", "装作"],
        },
        "physical_action": {
            "行走": ["走路", "步行"],
            "奔跑": ["跑去", "跑来"],
            "前来": ["来到"],
            "离开": ["走开", "离去"],
            "坐下": ["坐着", "坐定"],
            "站立": ["站住", "立着"],
            "拿起": ["拿着"],
            "握住": ["抓住", "捉住"],
            "携带": ["带着", "背负"],
            "抛掷": ["扔出", "投掷"],
            "吃饭": ["吃食", "进食"],
            "饮酒": ["喝酒", "饮茶"],
            "睡觉": ["睡眠", "安睡"],
        },
        "physical_description": {
            "红色": ["赤色"],
            "黑色": ["乌黑"],
            "白色": ["雪白"],
            "明亮": ["光明", "光亮"],
            "昏暗": ["黑暗"],
            "巨大": ["庞大", "硕大"],
            "细小": ["微小"],
            "圆形": ["圆满"],
            "坚硬": ["硬实"],
            "柔软": [],
            "炎热": ["温暖"],
            "寒冷": ["冰冷"],
            "沉重": ["厚重"],
            "轻盈": ["轻快"],
            "深远": ["深厚", "宽阔"],
        },
    },
}


CURATED_EMBEDDING_INCLUSIONS: dict[str, dict[str, dict[str, list[str]]]] = {
    "english": {
        "mental": {
            "understand": ["comprehend", "misunderstand"],
            "wonder": ["wondering", "wonderment", "marvel"],
            "fear": ["feare", "apprehension"],
            "believe": ["disbelieve"],
            "suppose": ["presume"],
            "love": ["affection", "loving", "hate"],
            "pretend": ["profess"],
            "hope": ["distrust"],
        },
        "physical_action": {
            "throw": ["fling", "cast"],
            "walk": ["stroll"],
            "run": ["runne", "jump"],
            "sleep": ["slumber", "sleepe"],
            "eat": ["eate", "eaten"],
            "sit": ["sitte"],
            "hold": ["grasp"],
            "carry": ["drag"],
            "go": ["ride", "leave"],
            "take": ["taking"],
        },
        "physical_description": {
            "black": ["yellow", "blue", "gray"],
            "white": ["pink", "colored", "coloured"],
            "bright": ["brightly"],
            "light": ["gaslight", "lamplight", "starlight", "glimmer", "glimmering"],
            "cold": ["chill", "chilly"],
            "hard": ["rough", "harder", "hardest"],
            "deep": ["deepest", "profound"],
            "dark": ["misty", "somber"],
            "heavy": ["leaden"],
        },
    },
    "french": {
        "mental": {
            "craindre": ["redouter", "apprehender"],
            "savoir": ["deviner", "meconnaitre"],
            "croire": ["presumer"],
            "supposer": ["admettre", "affirmer"],
            "penser": ["songer"],
            "comprendre": ["concevoir"],
            "aimer": ["hair", "cherir", "l'aimer", "m'aimer", "d'aimer"],
            "souvenir": ["souvenirs"],
            "souhaiter": ["souhaitter", "l'esperer", "d'esperer"],
            "oublier": ["l'oublier", "m'oublier", "s'oublier", "d'oublier"],
            "intention": ["l'intention"],
        },
        "physical_action": {
            "aller": ["retourner", "partir"],
            "venir": ["emmener", "accourir"],
            "dormir": ["endormir", "s'endormir", "coucher"],
            "asseoir": ["rasseoir", "s'asseoir", "m'asseoir", "seoir"],
            "jeter": ["rejeter", "renverser", "jetter"],
            "marcher": ["descendre", "avancer", "monter", "ramper"],
            "courir": ["fuir", "galoper", "sauter"],
            "porter": ["aporter", "emporter"],
            "boire": ["boir"],
        },
        "physical_description": {
            "rouge": ["jaune", "bleue", "ecarlate", "cramoisi", "violet"],
            "noir": ["gris", "vert", "brun", "bleu"],
            "sombre": ["sombres", "assombri"],
            "froid": ["glacial", "tiede", "humide"],
            "clair": ["luisant", "brillant", "clairs"],
            "lourd": ["lourds", "pesant"],
            "dur": ["rude", "durs"],
            "profond": ["profonds"],
            "petit": ["gros"],
        },
    },
    "chinese": {
        "mental": {
            "害怕": ["惊慌", "惧怕", "胆怯", "心惊", "胆战"],
            "疑惑": ["猜疑"],
            "忘记": ["忘怀"],
            "假装": ["假作", "装做", "假做", "故意"],
            "希望": ["考虑"],
            "打算": ["打主意"],
        },
        "physical_action": {
            "站立": ["侍立", "站定", "站在", "站着"],
            "拿起": ["举起", "手拿"],
            "睡觉": ["睡着", "睡去"],
            "饮酒": ["畅饮", "吃酒"],
            "吃饭": ["吃茶"],
            "行走": ["前行", "行路"],
            "携带": ["随行", "带去", "带走"],
        },
        "physical_description": {
            "红色": ["绿色", "青色", "紫色", "黄色", "金色", "五彩"],
            "白色": ["青白"],
            "昏暗": ["昏黑", "阴云"],
            "明亮": ["微明", "天光", "灯火"],
            "寒冷": ["寒气", "寒风", "风雪"],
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
    return term.strip() if language == "chinese" else normalize_latin(term).strip()


def seed_rows() -> pd.DataFrame:
    rows = []
    for language, by_field in THEORY_SEEDS.items():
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
                        "expansion_source": "manual_historical_or_inflectional_variant",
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
    for semantic_field, seeds in THEORY_SEEDS[language].items():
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


def add_candidate(
    candidates: dict[tuple[str, str, str], dict],
    language: str,
    semantic_field: str,
    term: str,
    source_seed: str,
    source: str,
    similarity=pd.NA,
    corpus_count=pd.NA,
    candidate_rank=pd.NA,
) -> None:
    if not isinstance(term, str) or not term.strip():
        return
    normalized = normalize_term(language, term)
    key = (language, semantic_field, normalized)
    row = candidates.setdefault(key, {
        "language": language,
        "semantic_field": semantic_field,
        "term": term.strip(),
        "normalized_term": normalized,
        "source_seed": source_seed,
        "generation_sources": [],
        "max_similarity": pd.NA,
        "max_corpus_count": pd.NA,
        "best_candidate_rank": pd.NA,
    })
    row["generation_sources"].append(source)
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


def curated_embedding_terms() -> set[tuple[str, str, str]]:
    out = set()
    for language, by_field in CURATED_EMBEDDING_INCLUSIONS.items():
        for semantic_field, by_seed in by_field.items():
            for terms in by_seed.values():
                for term in terms:
                    out.add((language, semantic_field, normalize_term(language, term)))
    return out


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

    curated = curated_embedding_terms()
    rows = []
    for key, row in sorted(candidates.items()):
        language, semantic_field, normalized = key
        sources = sorted(set(row["generation_sources"]))
        source_set = set(sources)
        if source_set & {"theory_seed", "manual_historical_or_inflectional_variant"}:
            decision = "include_final"
            notes = (
                "Included as theory seed or manually specified "
                "historical/inflectional/translation-aligned variant."
            )
        elif key in curated:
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
    candidate_path = lexicon_dir / "mental_physical_embedding_candidates.csv"
    if args.skip_embeddings and not candidate_path.is_file():
        raise FileNotFoundError(
            f"--skip-embeddings requires the existing candidate table: {candidate_path}"
        )
    lexicon_dir.mkdir(parents=True, exist_ok=True)

    # 1. Prepare theory seeds and reviewed variants.
    seed_df = seed_rows()
    variant_df = variant_rows()
    seed_df.to_csv(lexicon_dir / "mental_physical_seed_terms.csv", index=False)
    variant_df.to_csv(lexicon_dir / "mental_physical_historical_variants.csv", index=False)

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
            from gensim.models import FastText

            model_path = lexicon_dir / f"{language}_historical_fasttext.model"
            if not model_path.exists():
                raise FileNotFoundError(
                    f"Missing historical fastText model for {language}: {model_path}. "
                    "Train it first with "
                    "analysis/shared/python/train_historical_fasttext_models.py, "
                    "or run this builder with --skip-embeddings."
                )
            print(f"Loading historical fastText model for {language}: {model_path}", flush=True)
            model = FastText.load(str(model_path))
            counts = model_token_counts(model)
            embedding_tables.append(embedding_candidate_rows(language, model, counts, args.top_n))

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
        embedding_df.to_csv(lexicon_dir / "mental_physical_embedding_candidates.csv", index=False)
    else:
        (lexicon_dir / "mental_physical_embedding_candidates.csv").write_text(
            "language,semantic_field,seed_term,candidate_term,expansion_source,"
            "similarity,corpus_count,candidate_rank,candidate_status\n",
            encoding="utf-8",
        )

    # 3. Apply screening decisions and write final dictionaries.
    screened_df = build_screened_candidates(seed_df, variant_df, embedding_df)
    final_df = screened_df[screened_df["screening_decision"].eq("include_final")].copy()
    screened_df.to_csv(lexicon_dir / "mental_physical_screened_candidates.csv", index=False)
    final_df[[
        "language",
        "semantic_field",
        "term",
    ]].to_csv(lexicon_dir / "mental_physical_final_terms.csv", index=False)

    print(f"Seed terms: {len(seed_df)}")
    print(f"Variant candidates: {len(variant_df)}")
    print(f"Embedding candidates: {len(embedding_df)}")
    print(f"Final retained terms: {len(final_df)}")
    print(final_df.groupby(["language", "semantic_field"]).size().to_string())


if __name__ == "__main__":
    main()
