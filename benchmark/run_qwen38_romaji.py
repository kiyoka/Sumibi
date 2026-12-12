#!/usr/bin/env python3
"""Issue #223: compare local Qwen models with saved Gemma runs on JWTD_v2/v1."""

import argparse
from datetime import datetime, timezone
import hashlib
from http.client import HTTPConnection, HTTPException
import json
from pathlib import Path
import platform
import time

from aggregate_results import summarize
from run_plamo_local import DATASET, DATASET_HASH
from sumibi_bench import KatakanaToHiraganaConverter, KatakanaToRomajiConverter, ajimee_utils
from sumibi_typical_convert_client import conversion_messages, remove_reasoning_tags

BASELINES = ("gemma-4-26b-a4b", "gemma-4-26b-a4b-it-mlx")
MODEL = "qwen/qwen3.8-27b"
MAX_TOKENS = 256
TEMPERATURE = 0
NO_THINK = "<think>\n\n</think>\n\n"
MODE_SUFFIXES = {"romaji_direct_input": "", "hiragana_input": "_hiragana",
                 "katakana_input": "_katakana"}


def prepare(mode="romaji_direct_input"):
    data = DATASET.read_bytes()
    if hashlib.sha256(data).hexdigest() != DATASET_HASH:
        raise ValueError("Expected the pinned JWTD_v2/v1 dataset")
    romaji = KatakanaToRomajiConverter().convert
    convert = {"romaji_direct_input": romaji,
               "hiragana_input": KatakanaToHiraganaConverter().convert,
               "katakana_input": lambda text: text}[mode]
    jobs = []
    baseline_jobs = []
    for entry in json.loads(data):
        text = convert(entry["input"])
        legacy_text = text if mode == "romaji_direct_input" else romaji(entry["input"])
        if any(ch.isspace() for ch in legacy_text):
            raise ValueError("Expected romaji without spaces")
        context, refs = entry["context_text"], entry["expected_output"]
        jobs.append({"henkan_text": text, "surrounding_text": context + text, "expect": refs})
        # The old runner logged the romaji fields even when it sent kana to the model.
        baseline_jobs.append({"henkan_text": legacy_text, "surrounding_text": context + legacy_text,
                              "expect": refs})
    if len(jobs) != 200:
        raise ValueError("Expected 200 evaluation items")
    baselines = {}
    for model in BASELINES:
        path = Path(__file__).resolve().parent / "result_ver2.4.0" / f"{model}{MODE_SUFFIXES[mode]}.json"
        rows = json.loads(path.read_bytes())
        if len(rows) != len(jobs) or any(
            any(row[key] != value for key, value in job.items()) for row, job in zip(rows, baseline_jobs)
        ):
            raise ValueError(f"Input, context or references differ from {model}")
        baselines[model] = metrics(rows)
    return jobs, baselines


def metrics(rows):
    cer, at1, _, _, median, p95, mean_p95 = summarize(rows)
    return {"count": len(rows), "mean_cer_capped": cer, "accuracy_at_1": at1,
            "median_seconds": median, "p95_seconds": p95, "mean_seconds_at_or_below_p95": mean_p95}


def render_prompt(job, template="qwen3.8"):
    # Qwen3.5 omits thinking blocks on earlier assistant turns; Qwen3.8 keeps them.
    messages = conversion_messages(job["surrounding_text"], job["henkan_text"])
    return "".join(
        f"<|im_start|>{m['role']}\n"
        + (NO_THINK if m["role"] == "assistant" and template == "qwen3.8" else "")
        + m["content"].strip() + "<|im_end|>\n"
        for m in messages
    ) + "<|im_start|>assistant\n" + NO_THINK


def request(connection, path, payload=None):
    if payload is None:
        connection.request("GET", path)
    else:
        connection.request("POST", path, json.dumps(payload).encode(),
                           {"Content-Type": "application/json"})
    response = connection.getresponse()
    data = response.read()
    if response.status != 200:
        try:
            error = json.loads(data).get("error", "")
            detail = error.get("message", "") if isinstance(error, dict) else error
        except (ValueError, AttributeError):
            detail = ""
        raise ValueError(f"LM Studio {path}: HTTP {response.status}: {str(detail)[:300]}")
    return json.loads(data)


def completion(connection, model, job, template="qwen3.8"):
    start = time.perf_counter()
    data = request(connection, "/v1/completions", {
        "model": model, "prompt": render_prompt(job, template), "temperature": TEMPERATURE,
        "stream": False, "max_tokens": MAX_TOKENS, "stop": ["<|im_end|>", "<|endoftext|>"],
    })
    elapsed = time.perf_counter() - start
    if data["model"] != model:
        raise ValueError("Response model differs from requested model")
    choice = data["choices"][0]
    raw = choice["text"]
    if "<think>" in raw or "</think>" in raw or "<reasoning>" in raw:
        raise ValueError("Unexpected thinking tokens; verify the loaded model and runtime")
    result = remove_reasoning_tags(raw)
    refs = job["expect"]
    return {**job, "raw_output": raw, "result": result, "elapsed_sec": elapsed,
            "finish_reason": choice["finish_reason"], "usage": data.get("usage"),
            "cer": ajimee_utils.calculate_MinCER(refs, result),
            "at1": ajimee_utils.calculate_accuracy_at1(refs, result)}


def run(args, jobs, baselines):
    connection = HTTPConnection("127.0.0.1", args.port, timeout=120)
    try:
        models = request(connection, "/v1/models")["data"]
        if args.model not in {m["id"] for m in models}:
            raise ValueError("Requested model not found; load it and check /v1/models")
        args.output.parent.mkdir(parents=True, exist_ok=True)
        with args.output.open("x", encoding="utf-8") as stream:
            def write(kind, fields):
                print(json.dumps({"kind": kind, **fields}, ensure_ascii=False, allow_nan=False),
                      file=stream, flush=True)

            write("metadata", {"model": args.model, "revision": args.revision,
                               "quantization": "MLX 4bit", "lm_studio_version": args.lm_studio_version,
                               "started_at": datetime.now(timezone.utc).isoformat(),
                               "platform": platform.platform(), "dataset_sha256": DATASET_HASH,
                               "mode": args.mode, "limit": args.limit, "warmups": 2,
                               "template": f"{args.template} text-only, enable_thinking=false",
                               "temperature": TEMPERATURE, "max_tokens": MAX_TOKENS,
                               "endpoint": f"http://127.0.0.1:{args.port}/v1/completions"})
            rows = []
            for position, job in enumerate([jobs[0]] * 2 + jobs[:args.limit], start=-1):
                try:
                    row = completion(connection, args.model, job, args.template)
                except (OSError, HTTPException, ValueError, IndexError, KeyError, TypeError) as exc:
                    write("error", {"position": position, "error_class": type(exc).__name__})
                    raise
                write("warmup" if position <= 0 else "result", {"position": position, **row})
                if position > 0:
                    rows.append(row)
                    if position == 1 or position % 20 == 0 or position == args.limit:
                        print(f"{position}/{args.limit}", flush=True)
            summary = {**metrics(rows), "complete_dataset": len(rows) == len(jobs),
                       "empty_outputs": sum(not row["result"] for row in rows),
                       "truncated_outputs": sum(row["finish_reason"] == "length" for row in rows)}
            if summary["complete_dataset"]:
                summary["baselines"] = baselines
            write("summary", summary)
            print(json.dumps(summary, ensure_ascii=False, indent=2))
    finally:
        connection.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--dry-run", action="store_true", help="Validate all inputs and saved baselines offline")
    parser.add_argument("--model", default=MODEL)
    parser.add_argument("--template", choices=("qwen3.8", "qwen3.5"), default="qwen3.8")
    parser.add_argument("--mode", choices=MODE_SUFFIXES, default="romaji_direct_input")
    parser.add_argument("--port", type=int, default=1234)
    parser.add_argument("--limit", type=int, choices=range(1, 201), default=200, metavar="1..200")
    parser.add_argument("--lm-studio-version")
    parser.add_argument("--revision")
    parser.add_argument("--output", type=Path)
    args = parser.parse_args()
    if not args.dry_run and not (args.output and args.lm_studio_version and args.revision):
        parser.error("--output, --lm-studio-version and --revision are required for measurement")
    try:
        jobs, baselines = prepare(args.mode)
        if args.dry_run:
            print(json.dumps({"mode": args.mode, "matching_items": len(jobs), "baselines": baselines}, indent=2))
        else:
            run(args, jobs, baselines)
    except ConnectionRefusedError:
        parser.exit(1, f"LM Studio server is not listening on 127.0.0.1:{args.port}.\n")
    except (OSError, HTTPException, ValueError, IndexError, KeyError, TypeError) as exc:
        parser.exit(1, f"Benchmark stopped: {exc}\n")


if __name__ == "__main__":
    main()
