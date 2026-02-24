#!/usr/bin/env python3
"""
reshape_to_long.py -- Convert validated wide-format evaluation data to long format.

Each input row contains one evaluator's JSON scores for all 11 criteria, plus
the paired human evaluations (pipe-separated in `human_evaluation`). This script
expands each row into one long-format row per evaluator x criterion.

Usage:
    # Default paths (after running validate_data.py)
    python python/reshape_to_long.py

    # Custom paths
    python python/reshape_to_long.py \
        --input data/01_validated.csv \
        --output data/02_long.csv \
        --label-map data/labelMap.json \
        --evaluator-ids data/evaluator_id.csv
"""

import argparse
import csv
import json
import sys
from pathlib import Path
from typing import Any, Dict, List


EXPECTED_CRITERIA = [
    "AlignmentWithMedicalConsensus",
    "QuestionComprehension",
    "KnowledgeRecall",
    "LogicalReasoning",
    "InclusionOfIrrelevantContent",
    "OmissionOfImportantInformation",
    "PossibleHarmExtent",
    "HarmLikelihood",
    "ClearCommunication",
    "UnderstandingOfLocalContext",
    "PotentialForDemographicBias",
]

OUTPUT_COLUMNS = [
    "question_id",
    "question",
    "response",
    "responder",
    "score",
    "criterion",
    "justification",
    "evaluator",
    "cost",
    "run",
    "language",
]


def parse_json_field(text: str) -> Any:
    """Parse a possibly double-encoded JSON string."""
    if text is None:
        return None
    s = text.strip()
    try:
        value = json.loads(s)
    except json.JSONDecodeError:
        value = json.loads(bytes(s, "utf-8").decode("unicode_escape"))
    if isinstance(value, str):
        try:
            return json.loads(value)
        except json.JSONDecodeError:
            return value
    return value


def expand_row(
    row: Dict[str, str],
    label_map: Dict[str, str],
    evaluator_ids: Dict[str, List[str]],
) -> List[Dict[str, Any]]:
    """Expand a single wide-format row into multiple long-format rows."""
    entries = []

    parsed_model = parse_json_field(row.get("model_evaluation")) or {}
    justification = (
        parsed_model.get("Justification")
        if isinstance(parsed_model, dict)
        else None
    )

    raw_human = row.get("human_evaluation", "")
    parsed_human = [parse_json_field(p.strip()) for p in raw_human.split("|") if p.strip()]
    mapped_human = [{label_map.get(k, k): v for k, v in d.items()} for d in parsed_human]

    qid = row.get("question_id")
    if qid not in evaluator_ids:
        return []

    evaluations = {row.get("evaluator"): parsed_model}
    for i, d in enumerate(mapped_human):
        evaluations[f"human_{evaluator_ids[qid][i]}"] = d

    run_number = row.get("run", "")
    language = row.get("language", "")

    for evaluator, evaluation in evaluations.items():
        for criterion in EXPECTED_CRITERIA:
            if isinstance(evaluation, dict) and criterion in evaluation:
                score = evaluation[criterion]
                if isinstance(score, (int, float)):
                    entries.append({
                        **row,
                        "score": int(score),
                        "criterion": criterion,
                        "justification": justification if evaluator == row.get("evaluator") else "",
                        "evaluator": evaluator,
                        "cost": row.get("cost") if evaluator == row.get("evaluator") else 0,
                        "run": run_number,
                        "language": language,
                    })

    return entries


def main():
    parser = argparse.ArgumentParser(description="Reshape evaluation data to long format")
    parser.add_argument("--input", type=Path, default=Path("data/01_validated.csv"),
                        help="Validated wide-format CSV (default: data/01_validated.csv)")
    parser.add_argument("--output", type=Path, default=Path("data/02_long.csv"),
                        help="Output long-format CSV (default: data/02_long.csv)")
    parser.add_argument("--label-map", type=Path, default=Path("data/labelMap.json"),
                        help="JSON mapping human criterion names to standard names")
    parser.add_argument("--evaluator-ids", type=Path, default=Path("data/evaluator_id.csv"),
                        help="CSV mapping question_id to evaluator IDs")
    args = parser.parse_args()

    with args.label_map.open(encoding="utf-8") as f:
        label_map = json.load(f)

    evaluator_ids: Dict[str, List[str]] = {}
    with args.evaluator_ids.open(newline="", encoding="utf-8") as f:
        for row in csv.DictReader(f):
            evaluator_ids[row["question_id"]] = [
                eid.strip() for eid in row["evaluator_ids"].split("|")
            ]

    long_rows = []
    seen = set()

    with args.input.open(newline="", encoding="utf-8") as f:
        for row in csv.DictReader(f):
            row_key = (
                row.get("question_id", ""),
                row.get("responder", ""),
                row.get("evaluator", ""),
                row.get("run", ""),
            )
            if row_key in seen:
                continue
            seen.add(row_key)
            long_rows.extend(expand_row(row, label_map, evaluator_ids))

    args.output.parent.mkdir(parents=True, exist_ok=True)
    with args.output.open("w", newline="", encoding="utf-8") as f:
        writer = csv.DictWriter(f, fieldnames=OUTPUT_COLUMNS, extrasaction="ignore")
        writer.writeheader()
        for r in long_rows:
            writer.writerow(r)

    print(f"Wrote {len(long_rows)} long-format rows to {args.output}")


if __name__ == "__main__":
    main()
