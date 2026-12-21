import random
from pathlib import Path

import pandas as pd


def scan_text_files(raw_sources: list[str]) -> pd.DataFrame:
    rows = []
    for source in raw_sources:
        source_path = Path(source)
        for path in sorted(source_path.glob("*.txt")):
            rows.append(
                {
                    "source": source_path.name,
                    "file_name": path.name,
                    "relative_path": str(path),
                    "sample_id": path.stem,
                }
            )
    return pd.DataFrame(rows)


def sample_chapters(files: pd.DataFrame, n: int, seed: int) -> pd.DataFrame:
    if len(files) <= n:
        return files.copy()
    rng = random.Random(seed)
    selected = rng.sample(list(files.index), n)
    return files.loc[selected].reset_index(drop=True)
