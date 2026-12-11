#!/usr/bin/env python3
"""Issue #219: loopback-only UnimeType short-v3 measurements, no cloud fallback."""
import argparse
from datetime import datetime, timezone
import hashlib
from http.client import HTTPConnection, HTTPException
import json
import math
from pathlib import Path
import platform
import statistics
import time

from import_pcc_ios import edit_distance
from jwtd_v2 import load_dataset, IDENTITY
from katakana_to_romaji_converter import KatakanaToRomajiConverter
from katakana_to_hiragana_converter import KatakanaToHiraganaConverter

PROTOCOL = "unimetype-convert-short-v3"
PROTOCOL_REVISION = "901a3f580fe7a76e4e7f6dfbce62e61bf6b186dc"
PROBES = [
    {"index": "thanks", "input": "arigatou gozaimasu.", "expected_output": ["ありがとうございます。"]},
    {"index": "bridge", "input": "hashi wo watarimashita.", "context_text": "川の向こうへ行きます。",
     "expected_output": ["橋を渡りました。"]},
    {"index": "chopsticks", "input": "hashi wo tsukaimasu.", "context_text": "ご飯を食べます。",
     "expected_output": ["箸を使います。"]},
    {"index": "markdown", "input": "**README.md** wo koushin shimasu.",
     "expected_output": ["**README.md**を更新します。"], "protected": ["**README.md**"]},
    {"index": "english", "input": "GitHub Actions de test wo jikkou shimasu.",
     "expected_output": ["GitHub Actionsでtestを実行します。", "GitHub Actionsでテストを実行します。"],
     "protected": ["GitHub Actions"]},
    {"index": "url", "input": "https://example.com wo hirakimasu.",
     "expected_output": ["https://example.comを開きます。"], "protected": ["https://example.com"]},
]


def payload(model, text, context=""):
    state = {"operation": "convert", "input": text, "enabled_languages": ["english", "japanese"],
             "primary_language": "japanese", "japanese_output_style": "natural"}
    if context:
        state["context"] = context
    content = json.dumps(state, ensure_ascii=False, separators=(",", ":")).replace("<", "\\u003c")
    return {"model": model, "messages": [{"role": "user", "content": content}],
            "temperature": 0, "max_tokens": 256, "stream": False,
            "stop": ["<|im_end|>", "<|endoftext|>"]}


def evaluate(output, references):
    # No postprocessing of commentary, whitespace, or reasoning: preserve errors.
    raw = min(edit_distance(ref, output) / len(ref) for ref in references)
    return {"min_cer": raw, "cer_capped": min(1.0, raw), "accuracy_at_1": output in references}


def summary(rows):
    times = sorted(r["elapsed_seconds"] for r in rows)
    p95 = times[-(-95 * len(times) // 100) - 1]
    return {"count": len(rows), "mean_min_cer": statistics.mean(r["min_cer"] for r in rows),
            "mean_cer_capped": statistics.mean(r["cer_capped"] for r in rows),
            "accuracy_at_1": statistics.mean(r["accuracy_at_1"] for r in rows),
            "mean_seconds": statistics.mean(times), "median_seconds": statistics.median(times),
            "p95_seconds": p95, "max_seconds": times[-1],
            "truncated": sum(r["finish_reason"] == "length" for r in rows),
            "empty": sum(not r["output"] for r in rows),
            "protected_cases": sum(bool(r["protected"]) for r in rows),
            "protected_passes": sum(bool(r["protected"]) and r["protected_preserved"] for r in rows)}


def jobs(dataset, mode, limit):
    if dataset == "probes":
        if mode != "romaji":
            raise ValueError("Probes are romanized input only")
        return PROBES[:limit]
    entries, _ = load_dataset()
    if dataset == "v1":
        entries = [e for e in entries if e["source"] == "v1"]
    convert = {"romaji": KatakanaToRomajiConverter().convert,
               "hiragana": KatakanaToHiraganaConverter().convert, "katakana": lambda s: s}[mode]
    return [{**e, "input": convert(e["input"])} for e in entries[:limit]]


def run(args):
    entries = jobs(args.dataset, args.mode, args.limit)
    settings = {"model": args.model, "revision": args.revision, "quantization": args.quantization,
                "runtime": args.runtime, "dataset": args.dataset, "mode": args.mode,
                "with_context": not args.without_context, "limit": len(entries),
                "dataset_identity": IDENTITY if args.dataset != "probes" else None,
                "observations_sha256": hashlib.sha256(
                    json.dumps(entries, sort_keys=True, ensure_ascii=False).encode()).hexdigest(),
                "protocol": PROTOCOL, "protocol_revision": PROTOCOL_REVISION,
                "endpoint": f"http://127.0.0.1:{args.port}/v1/chat/completions",
                "temperature": 0, "max_tokens": 256, "warmup_calls": 2,
                "started_at": datetime.now(timezone.utc).isoformat(),
                "platform": platform.platform(), "python": platform.python_version(),
                "memory_measurement": "not measured; collect inference-server memory separately"}
    connection = HTTPConnection("127.0.0.1", args.port, timeout=args.timeout)
    results = []
    args.output.parent.mkdir(parents=True, exist_ok=True)
    try:
        with args.output.open("x", encoding="utf-8") as stream:
            def save(kind, item):
                stream.write(json.dumps({"kind": kind, **item}, ensure_ascii=False, allow_nan=False) + "\n")
                stream.flush()
            save("metadata", settings)
            for position, entry in enumerate([entries[0]] * 2 + entries, start=-1):
                context = "" if args.without_context else entry.get("context_text", "")
                started = time.perf_counter()
                try:
                    connection.request("POST", "/v1/chat/completions",
                                       json.dumps(payload(args.model, entry["input"], context)).encode(),
                                       {"Content-Type": "application/json"})
                    response = connection.getresponse()
                    body = response.read()
                    if response.status != 200:
                        raise ValueError(f"HTTP {response.status}")
                    data = json.loads(body)
                    if data.get("model") != args.model:
                        raise ValueError("Returned model differs; check server model identifier")
                    choice = data["choices"][0]
                    output = choice["message"]["content"]
                    if not isinstance(output, str) or not choice.get("finish_reason"):
                        raise ValueError("Missing output/finish reason")
                except (OSError, HTTPException, ValueError, KeyError, IndexError, TypeError) as exc:
                    save("error", {"position": position, "error_class": type(exc).__name__})
                    raise RuntimeError("Local request failed; checkpoint saved; no retry") from None
                row = {"position": position, "index": entry["index"], "input": entry["input"],
                       "context": context, "output": output, "expected": entry["expected_output"],
                       "elapsed_seconds": time.perf_counter() - started,
                       "finish_reason": choice["finish_reason"], "usage": data.get("usage"),
                       "returned_model": data["model"], "protected": entry.get("protected", [])}
                row["protected_preserved"] = all(s in output for s in row["protected"])
                row.update(evaluate(output, row["expected"]))
                save("warmup" if position <= 0 else "result", row)
                if position > 0:
                    results.append(row)
                    if position % 20 == 0 or position == len(entries):
                        print(f"{position}/{len(entries)}", flush=True)
            stats = summary(results)
            save("summary", stats)
            return stats
    finally:
        connection.close()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--model", required=True, help="Exact local server model identifier")
    parser.add_argument("--revision", required=True, help="Downloaded checkpoint revision / fixed tag")
    parser.add_argument("--quantization", required=True, help="e.g. MLX-6bit or GGUF-Q4_K_M")
    parser.add_argument("--runtime", required=True, help="Runtime and version, e.g. LMStudio-x.y.z")
    parser.add_argument("--port", type=int, default=1234)
    parser.add_argument("--timeout", type=float, default=120)
    parser.add_argument("--dataset", choices=("v1", "v2", "probes"), default="v2")
    parser.add_argument("--mode", choices=("romaji", "hiragana", "katakana"), default="romaji")
    parser.add_argument("--limit", type=int, default=628)
    parser.add_argument("--without-context", action="store_true")
    parser.add_argument("--output", type=Path, required=True)
    args = parser.parse_args()
    if args.limit < 1 or not 1 <= args.port <= 65535 or not math.isfinite(args.timeout) or args.timeout <= 0:
        parser.error("Positive limit/timeout and a valid port are required")
    try:
        print(json.dumps(run(args), ensure_ascii=False))
    except (OSError, ValueError, RuntimeError) as exc:
        parser.exit(1, f"{type(exc).__name__}: local benchmark failed; check server/settings/output\n")


if __name__ == "__main__":
    main()
