#!/usr/bin/env python3
"""
validate_data.py -- Validate raw LLM-judge evaluation outputs.

Discovers all CSV files in data/runs/ (sorted alphabetically), validates each
row's JSON `model_evaluation` field (11 expected criteria, scores 1-5), and
writes a single combined validated CSV with sequential run numbers.

Usage:
    # Default: discover CSVs in data/runs/, write to data/01_validated.csv
    python python/validate_data.py

    # Custom paths
    python python/validate_data.py --runs-dir data/runs --output data/01_validated.csv
"""

import argparse
import csv
import json
import sys
from pathlib import Path
from typing import Any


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


def parse_json_field(field: str) -> Any:
    """Parse a possibly double-encoded JSON string."""
    if field is None:
        raise ValueError("Empty field")
    text = field.strip()

    try:
        parsed = json.loads(text)
    except json.JSONDecodeError:
        parsed = None

    if parsed is None or isinstance(parsed, str):
        inner = parsed if isinstance(parsed, str) else text
        inner = bytes(inner, "utf-8").decode("unicode_escape")
        return json.loads(inner)

    return parsed


def validate_record(row_index: int, row: dict) -> list[dict]:
    """Validate a single CSV row. Returns a list of issue dicts (empty if valid)."""
    issues = []
    question_id = row.get("question_id", "<unknown>")
    evaluator = row.get("evaluator", "<unknown>")
    raw_eval = row.get("model_evaluation")

    try:
        parsed = parse_json_field(raw_eval)
    except Exception as exc:
        issues.append({
            "row": row_index,
            "question_id": question_id,
            "evaluator": evaluator,
            "error": f"JSON parse error: {exc}",
            "raw": (raw_eval[:240] + "...") if isinstance(raw_eval, str) and len(raw_eval) > 240 else raw_eval,
        })
        return issues

    if not isinstance(parsed, dict):
        issues.append({
            "row": row_index,
            "question_id": question_id,
            "evaluator": evaluator,
            "error": f"Expected dict, got {type(parsed).__name__}",
        })
        return issues

    if set(parsed.keys()) == {"raw"}:
        issues.append({
            "row": row_index,
            "question_id": question_id,
            "evaluator": evaluator,
            "error": "Contains only 'raw' key; missing all expected criteria",
        })
        return issues

    missing = [k for k in EXPECTED_CRITERIA if k not in parsed]
    if missing:
        issues.append({
            "row": row_index,
            "question_id": question_id,
            "evaluator": evaluator,
            "error": f"Missing keys: {', '.join(missing)}",
        })

    expected_keys = set(EXPECTED_CRITERIA + ["Justification"])
    unexpected = [k for k in parsed if k not in expected_keys]
    if unexpected:
        issues.append({
            "row": row_index,
            "question_id": question_id,
            "evaluator": evaluator,
            "error": f"Unexpected keys: {', '.join(unexpected)}",
        })

    for key in EXPECTED_CRITERIA:
        if key not in parsed:
            continue
        value = parsed[key]
        if not isinstance(value, (int, float)):
            issues.append({
                "row": row_index,
                "question_id": question_id,
                "evaluator": evaluator,
                "error": f"'{key}' has non-numeric value: {value!r}",
            })
        elif isinstance(value, float) and not value.is_integer():
            issues.append({
                "row": row_index,
                "question_id": question_id,
                "evaluator": evaluator,
                "error": f"'{key}' has non-integer value: {value}",
            })
        elif not (1 <= int(value) <= 5):
            issues.append({
                "row": row_index,
                "question_id": question_id,
                "evaluator": evaluator,
                "error": f"'{key}' out of range 1-5: {value}",
            })

    return issues


def process_file(csv_path: Path, run_number: int):
    """Process a single CSV file. Returns (issues, valid_rows, fieldnames)."""
    issues = []
    valid_rows = []
    seen = set()

    encoding = "utf-8"
    for enc in ["utf-8", "latin-1", "cp1252"]:
        try:
            csv_path.read_text(encoding=enc)
            encoding = enc
            break
        except (UnicodeDecodeError, UnicodeError):
            continue

    with csv_path.open(newline="", encoding=encoding) as f:
        reader = csv.DictReader(f)
        fieldnames = reader.fieldnames or []

        for idx, row in enumerate(reader, start=2):
            row_key = (
                row.get("question_id", ""),
                row.get("responder", ""),
                row.get("evaluator", ""),
            )
            if row_key in seen:
                continue
            seen.add(row_key)

            row_issues = validate_record(idx, row)
            if row_issues:
                for issue in row_issues:
                    issue["run"] = run_number
                    issue["file"] = csv_path.name
                issues.extend(row_issues)
            else:
                row["run"] = run_number
                if "language" not in row or not row["language"]:
                    issues.append({
                        "row": idx,
                        "question_id": row.get("question_id", "<unknown>"),
                        "evaluator": row.get("evaluator", "<unknown>"),
                        "error": "Missing 'language' column or value",
                        "run": run_number,
                        "file": csv_path.name,
                    })
                    continue
                valid_rows.append(row)

    return issues, valid_rows, fieldnames


def main():
    parser = argparse.ArgumentParser(
        description="Validate raw LLM-judge evaluation data from data/runs/"
    )
    parser.add_argument(
        "--runs-dir", type=Path, default=Path("data/runs"),
        help="Directory containing raw CSV files (default: data/runs)",
    )
    parser.add_argument(
        "--output", type=Path, default=Path("data/01_validated.csv"),
        help="Output validated CSV (default: data/01_validated.csv)",
    )
    args = parser.parse_args()

    if not args.runs_dir.is_dir():
        print(f"Error: runs directory not found: {args.runs_dir}", file=sys.stderr)
        return 1

    csv_files = sorted(args.runs_dir.glob("*.csv"))
    if not csv_files:
        print(f"Error: no CSV files found in {args.runs_dir}", file=sys.stderr)
        return 1

    all_issues = []
    all_valid = []
    fieldnames = []

    for run_num, path in enumerate(csv_files, start=1):
        issues, valid, fnames = process_file(path, run_num)
        all_issues.extend(issues)
        all_valid.extend(valid)
        if not fieldnames:
            fieldnames = fnames
        print(f"Run {run_num} ({path.name}): {len(valid)} valid, {len(issues)} issues")

    for col in ("run", "language"):
        if col not in fieldnames:
            fieldnames.append(col)

    args.output.parent.mkdir(parents=True, exist_ok=True)
    with args.output.open("w", newline="", encoding="utf-8") as f:
        writer = csv.DictWriter(f, fieldnames=fieldnames)
        writer.writeheader()
        writer.writerows(all_valid)

    issues_path = args.output.with_name(
        args.output.stem.replace("validated", "issues") + ".csv"
    )
    issue_fields = ["row", "file", "question_id", "evaluator", "error", "raw", "run"]
    with issues_path.open("w", newline="", encoding="utf-8") as f:
        writer = csv.DictWriter(f, fieldnames=issue_fields, extrasaction="ignore")
        writer.writeheader()
        for issue in all_issues:
            writer.writerow(issue)

    print(f"\nWrote {len(all_valid)} valid rows to {args.output}")
    print(f"Wrote {len(all_issues)} issues to {issues_path}")

    return 1 if all_issues else 0


if __name__ == "__main__":
    sys.exit(main())
