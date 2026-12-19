#!/usr/bin/env python3
"""Issue #225 Phase 2: benchmark candidate MoE models via OpenAI-compatible server."""
import argparse
from datetime import datetime, timezone
import hashlib
from http.client import HTTPConnection
from importlib.machinery import SourceFileLoader
import json
import os
from pathlib import Path
import platform
from statistics import mean
import sys
import time

SUMIBI_BENCH = Path.home() / "work" / "Sumibi" / "benchmark"
sys.path.insert(0, str(SUMIBI_BENCH))

from katakana_to_hiragana_converter import KatakanaToHiraganaConverter
from sumibi_typical_convert_client import conversion_messages, remove_reasoning_tags

ajimee_utils = SourceFileLoader("ajimee_utils", str(SUMIBI_BENCH / "AJIMEE-Bench" / "utils.py")).load_module()
DATASET = SUMIBI_BENCH / "AJIMEE-Bench" / "JWTD_v2" / "v1" / "evaluation_items.json"
DATASET_HASH = "e9eb668fd6aa14b1e26436f429b5550108af0a1dfd443b8cea0bcb3ab3028fca"
THINK_MARKERS = ("<think>", "</think>", "<reasoning>", "</reasoning>")


def load_hiragana_jobs():
    raw = DATASET.read_bytes()
    if hashlib.sha256(raw).hexdigest() != DATASET_HASH:
        raise ValueError("Dataset SHA-256 mismatch")
    conv = KatakanaToHiraganaConverter().convert
    jobs = []
    for item in json.loads(raw):
        hira = conv(item["input"])
        jobs.append({"henkan_text": hira, "surrounding_text": item["context_text"] + hira, "expect": item["expected_output"]})
    if len(jobs) != 200:
        raise ValueError(f"Expected 200 items, got {len(jobs)}")
    return jobs


def api_req(conn, path, payload=None):
    if payload is None:
        conn.request("GET", path)
    else:
        conn.request("POST", path, json.dumps(payload, ensure_ascii=False).encode("utf-8"), {"Content-Type": "application/json"})
    resp = conn.getresponse()
    body = resp.read()
    if resp.status != 200:
        raise ValueError(f"HTTP {resp.status} on {path}: {body.decode('utf-8', 'replace')[:400]}")
    return json.loads(body)


def main():
    p = argparse.ArgumentParser()
    p.add_argument("--dry-run", action="store_true")
    p.add_argument("--name", default="model")
    p.add_argument("--repo", default="")
    p.add_argument("--gguf", default="")
    p.add_argument("--port", type=int, default=8080)
    p.add_argument("--limit", type=int, default=5)
    p.add_argument("--max-tokens", type=int, default=256)
    p.add_argument("--reasoning-effort", default="off")
    p.add_argument("--allow-reasoning-leak", action="store_true")
    p.add_argument("--runtime", default="llama-server b13520 CUDA (EC2 g6.2xlarge L4)")
    p.add_argument("--output", type=Path)
    args = p.parse_args()

    jobs = load_hiragana_jobs()
    if args.dry_run:
        print(f"DRY-RUN OK: {len(jobs)} items verified ({DATASET_HASH[:16]}...)")
        return
    if not args.output:
        p.error("--output is required")

    conn = HTTPConnection("127.0.0.1", args.port, timeout=300)
    models = api_req(conn, "/v1/models").get("data", [])
    if not models:
        raise ValueError("No models returned by /v1/models")
    server_model = models[0]["id"]

    args.output.parent.mkdir(parents=True, exist_ok=True)
    with args.output.open("w", encoding="utf-8") as f:
        def save(kind, **fields):
            f.write(json.dumps({"kind": kind, **fields}, ensure_ascii=False) + "\n")
            f.flush()
            os.fsync(f.fileno())

        save("metadata", model=args.name, server_model=server_model, source_repo=args.repo, gguf_file=args.gguf,
             runtime=args.runtime, thinking=False,
             reasoning_effort=args.reasoning_effort, warmups=2, limit=args.limit,
             dataset_sha256=DATASET_HASH, input_mode="hiragana_input", experts_masked=0,
             temperature=0, max_tokens=args.max_tokens, platform=platform.platform(),
             started_at=datetime.now(timezone.utc).isoformat())

        rows = []
        for pos, job in [(-1, jobs[0]), (0, jobs[0])] + list(enumerate(jobs[:args.limit], 1)):
            payload = {
                "model": server_model,
                "messages": conversion_messages(job["surrounding_text"], job["henkan_text"]),
                "temperature": 0, "max_tokens": args.max_tokens, "stream": False, "n": 1,
            }
            if args.reasoning_effort and args.reasoning_effort != "omit":
                payload["reasoning_effort"] = args.reasoning_effort
            t0 = time.perf_counter()
            data = api_req(conn, "/v1/chat/completions", payload)
            elapsed = time.perf_counter() - t0
            ch = data["choices"][0]
            msg = ch["message"]
            raw = msg.get("content") or ""
            reason_out = msg.get("reasoning_content") or msg.get("reasoning") or ""
            has_reason = bool(reason_out.strip()) or any(m in raw for m in THINK_MARKERS)
            ans = remove_reasoning_tags(raw)
            cer = ajimee_utils.calculate_MinCER(job["expect"], ans)
            at1 = ajimee_utils.calculate_accuracy_at1(job["expect"], ans)
            row = {"position": pos, **job, "raw_output": raw, "reasoning_output": reason_out,
                   "has_reasoning": has_reason, "result": ans, "elapsed_sec": elapsed,
                   "finish_reason": ch.get("finish_reason"), "usage": data.get("usage"), "cer": cer, "at1": at1}
            save("result" if pos > 0 else "warmup", **row)
            tag = "WARMUP" if pos <= 0 else f"{pos}/{args.limit}"
            print(f"[{tag}] {elapsed:.2f}s cer={cer*100:.2f}% at1={at1} fin={ch.get('finish_reason')} think={has_reason} out={ans!r}", flush=True)
            if has_reason and not args.allow_reasoning_leak:
                raise ValueError(f"Thinking leaked at pos={pos}")
            if pos > 0:
                rows.append(row)

        summary = {
            "n": len(rows),
            "min_cer_capped": mean(min(1.0, r["cer"]) for r in rows),
            "min_cer_uncapped": mean(r["cer"] for r in rows),
            "exact": sum(r["at1"] for r in rows),
            "mean_s": mean(r["elapsed_sec"] for r in rows),
            "truncated": sum(r["finish_reason"] == "length" for r in rows),
            "empty": sum(not r["result"] for r in rows),
            "reasoning_leaks": sum(r["has_reasoning"] for r in rows),
        }
        save("summary", **summary)
        print("SUMMARY:", json.dumps(summary, ensure_ascii=False, indent=2), flush=True)


if __name__ == "__main__":
    main()
