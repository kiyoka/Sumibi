#!/usr/bin/env python3
"""Export a complete Issue #223 MLX 4-bit run to the legacy plotting format."""
import argparse
import json
from pathlib import Path

from run_qwen38_romaji import DATASET_HASH, MODE_SUFFIXES, metrics, prepare

RESULT_FIELDS = ("surrounding_text", "henkan_text", "expect", "result", "cer", "at1", "elapsed_sec")


def export_rows(source, mode):
    records = [json.loads(line) for line in source.read_text(encoding="utf-8").splitlines()]
    jobs, _ = prepare(mode)
    kinds = ["metadata", "warmup", "warmup"] + ["result"] * len(jobs) + ["summary"]
    if [row.get("kind") for row in records] != kinds:
        raise ValueError("Expected one complete run with exactly 200 results")
    metadata, summary = records[0], records[-1]
    expected = {"mode": mode, "dataset_sha256": DATASET_HASH, "model": "qwen3.5-9b-mlx",
                "quantization": "MLX 4bit", "template": "qwen3.5 text-only, enable_thinking=false"}
    if any(metadata.get(key) != value for key, value in expected.items()):
        raise ValueError("Unexpected measurement settings or input mode")
    rows = records[3:-1]
    for position, (row, job) in enumerate(zip(rows, jobs), start=1):
        if row["position"] != position or any(row[key] != value for key, value in job.items()):
            raise ValueError(f"Input or case order mismatch at row {position}")
    if not summary.get("complete_dataset") or any(summary.get(k) != v for k, v in metrics(rows).items()):
        raise ValueError("Recorded summary does not match the observations")
    return [{key: row[key] for key in RESULT_FIELDS} for row in rows]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path)
    parser.add_argument("output", type=Path)
    parser.add_argument("--mode", choices=MODE_SUFFIXES, required=True)
    args = parser.parse_args()
    try:
        rows = export_rows(args.source, args.mode)
    except (OSError, ValueError, KeyError) as exc:
        parser.error(str(exc))
    args.output.write_text(json.dumps(rows, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")


if __name__ == "__main__":
    main()
