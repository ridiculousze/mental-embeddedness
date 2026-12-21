#!/usr/bin/env python3
"""Compare regenerated manuscript statistics with fixed reference values."""

from __future__ import annotations

import argparse
import csv
import json
import math
from pathlib import Path


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--workspace", type=Path, required=True)
    parser.add_argument("--report", type=Path)
    args = parser.parse_args()
    root = args.workspace.resolve()
    reference = Path(__file__).resolve().parents[1] / "analysis/reference_statistics.csv"
    with reference.open(encoding="utf-8", newline="") as handle:
        specifications = list(csv.DictReader(handle))
    cache: dict[str, list[dict[str, str]]] = {}
    results = []
    for spec in specifications:
        path = spec["result"]
        if path not in cache:
            target = root / path
            if target.is_file():
                with target.open(encoding="utf-8-sig", newline="") as handle:
                    cache[path] = list(csv.DictReader(handle))
            else:
                cache[path] = []
        selector = json.loads(spec["key"])
        matches = [row for row in cache[path] if all(row.get(k) == v for k, v in selector.items())]
        actual = math.nan
        if len(matches) == 1:
            try:
                actual = float(matches[0][spec["column"]])
            except (KeyError, ValueError):
                pass
        expected = float(spec["expected"])
        passed = len(matches) == 1 and math.isfinite(actual) and math.isclose(
            actual, expected, abs_tol=float(spec["absolute_tolerance"]),
            rel_tol=float(spec["relative_tolerance"]),
        )
        results.append({**spec, "actual": actual, "matching_rows": len(matches), "passed": passed})
    failures = [row for row in results if not row["passed"]]
    if args.report:
        args.report.parent.mkdir(parents=True, exist_ok=True)
        with args.report.open("w", encoding="utf-8", newline="") as handle:
            writer = csv.DictWriter(handle, fieldnames=list(results[0]))
            writer.writeheader()
            writer.writerows(results)
    print(f"Passed {len(results) - len(failures)}/{len(results)} reference checks across {len(cache)} result files.")
    for row in failures[:25]:
        print(f"FAIL {row['result']} {row['key']} {row['column']}: expected {row['expected']}; actual {row['actual']}; rows={row['matching_rows']}")
    if failures:
        raise SystemExit(1)


if __name__ == "__main__":
    main()
