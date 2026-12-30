#!/usr/bin/env python3
"""Benchmark a local LM Studio model using the exact Sumibi-mac PR #83 2-message JSON prompt (#225)."""
from __future__ import annotations

import argparse
from importlib.machinery import SourceFileLoader
import json
from pathlib import Path
import re
from statistics import mean, median
import subprocess
import sys
import time
import urllib.request

BENCH_DIR = Path(__file__).resolve().parent
sys.path.insert(0, str(BENCH_DIR))

from jwtd_v2 import DATA_HASH, load_dataset
from gemma4_validation import validation_set
from katakana_to_hiragana_converter import KatakanaToHiraganaConverter
from katakana_to_romaji_converter import KatakanaToRomajiConverter

ajimee_utils = SourceFileLoader(
    "ajimee_utils", str(BENCH_DIR / "AJIMEE-Bench" / "utils.py")
).load_module()

# Exact Sumibi-mac PR #83 PromptBuilder (.first)
MAC_FIRST_SYSTEM = (
    "あなたはひらがな・ローマ字と英語を、通常は自然な日本語へ変換するIMEです。"
    "ユーザーによる追加の変換指示で出力言語が指定された場合は、その言語へ翻訳してください。\n"
    "Markdown記法、URL、固有名詞は可能な限り維持してください。\n"
    "入力にない情報は追加しないでください。\n"
    "ユーザー辞書は登録されていません。\n"
    "ユーザーによる追加の変換指示はありません。\n"
    'ユーザーによる追加の変換指示がある場合はそれを反映し、ない場合は文脈に最も自然な日本語変換を1件だけ作ってください。'
    '{"candidates":["候補1"]}というJSONだけを返してください。\n'
    "JSON以外の説明やMarkdownのコードフェンスは返さないでください。"
)


def mac_user_message(source: str, left_ctx: str = "") -> str:
    ctx_block = f"周辺文脈：\n{left_ctx}\n\n" if left_ctx else "周辺文脈：\n\n\n"
    return f"{ctx_block}現在の変換結果：\nなし\n\n変換対象：\n{source}"


def decode_candidates(content: str) -> tuple[list[str], bool]:
    """Decode Sumibi-mac JSON response; returns (candidates, strict_json_ok)."""
    trimmed = (content or "").strip()
    if not trimmed:
        return [], False
    try:
        obj = json.loads(trimmed)
        if isinstance(obj, dict) and isinstance(obj.get("candidates"), list) and obj["candidates"]:
            return [str(x).strip() for x in obj["candidates"] if str(x).strip()], True
    except Exception:
        pass
    # Fallback matching Conversion.swift CandidateDecoder
    if "{" in trimmed and "}" in trimmed:
        sub = trimmed[trimmed.index("{") : trimmed.rindex("}") + 1]
        try:
            obj = json.loads(sub)
            if isinstance(obj, dict) and isinstance(obj.get("candidates"), list) and obj["candidates"]:
                return [str(x).strip() for x in obj["candidates"] if str(x).strip()], False
        except Exception:
            pass
    return [trimmed], False


def swap_pages() -> tuple[int, int]:
    text = subprocess.check_output(["/usr/bin/vm_stat"], text=True)
    return tuple(
        int(re.search(r"^" + k + r":\s+(\d+)", text, re.M)[1])
        for k in ("Swapins", "Swapouts")
    )


def call_local(
    base_url: str,
    model: str,
    messages: list[dict],
    temperature: float,
    timeout: float = 180.0,
    max_tokens: int = 256,
):
    payload = json.dumps({
        "model": model,
        "temperature": temperature,
        "max_tokens": max_tokens,
        "n": 1,
        "messages": messages,
    }).encode("utf-8")
    req = urllib.request.Request(
        f"{base_url.rstrip('/')}/chat/completions",
        data=payload,
        headers={"Content-Type": "application/json", "Authorization": "Bearer local-only"},
    )
    t0 = time.perf_counter()
    with urllib.request.urlopen(req, timeout=timeout) as resp:
        data = json.loads(resp.read().decode("utf-8"))
    dt = time.perf_counter() - t0
    choice = data["choices"][0]
    return choice["message"].get("content", ""), choice.get("finish_reason"), dt


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("output", type=Path)
    parser.add_argument("--model", required=True)
    parser.add_argument("--base-url", default="http://127.0.0.1:1234/v1")
    parser.add_argument("--dataset", choices=("v2-all628", "v2-final", "v2-validation24"), default="v2-all628")
    parser.add_argument("--mode", choices=("hiragana_input", "romaji_direct_input", "katakana_input"), default="hiragana_input")
    parser.add_argument("--temperature", type=float, default=0.0)
    parser.add_argument("--max-tokens", type=int, default=256)
    parser.add_argument("--timeout", type=float, default=180.0)
    parser.add_argument("--resume", action="store_true", help="Resume from existing JSONL log in output directory")
    args = parser.parse_args()

    entries, _ = load_dataset()
    if args.dataset == "v2-all628":
        cases = entries
    else:
        cases = validation_set(entries, final=(args.dataset == "v2-final"))
    case_ids = [str(e["index"]) for e in cases]

    # Verify model is loaded
    with urllib.request.urlopen(f"{args.base_url.rstrip('/')}/models", timeout=10) as resp:
        models = [m["id"] for m in json.loads(resp.read().decode("utf-8"))["data"]]
    if args.model not in models:
        raise ValueError(f"Model {args.model!r} not loaded. Available: {models}")

    args.output.mkdir(parents=True, exist_ok=True)
    to_hira = KatakanaToHiraganaConverter().convert
    to_roma = KatakanaToRomajiConverter().convert

    def prepare_input(kata: str) -> str:
        if args.mode == "hiragana_input":
            return to_hira(kata)
        if args.mode == "romaji_direct_input":
            return to_roma(kata)
        return kata

    # Warmup (2 runs, not saved)
    first_src = prepare_input(cases[0]["input"])
    first_msgs = [
        {"role": "system", "content": MAC_FIRST_SYSTEM},
        {"role": "user", "content": mac_user_message(first_src, cases[0].get("context_text", ""))},
    ]
    for w in range(2):
        raw, fr, dt = call_local(
            args.base_url, args.model, first_msgs, args.temperature, timeout=args.timeout, max_tokens=args.max_tokens
        )
        print(f"Warmup {w+1}/2 ({dt:.2f}s): {raw!r}", flush=True)

    jsonl_path = args.output / f"{args.mode}.jsonl"
    rows = []
    if args.resume and jsonl_path.exists():
        rows = [json.loads(line) for line in jsonl_path.read_text(encoding="utf-8").splitlines() if line.strip()]
        if len(rows) > len(cases):
            raise ValueError(f"Existing JSONL has {len(rows)} rows > {len(cases)}")
        for i, r in enumerate(rows):
            if r["henkan_text"] != prepare_input(cases[i]["input"]):
                raise ValueError(f"Resume mismatch at index {i}")
        sw_start = tuple(rows[0]["swap_before"]) if rows else swap_pages()
        print(f"Resuming from {len(rows)}/{len(cases)} existing rows.", flush=True)
        open_mode = "a"
    else:
        sw_start = swap_pages()
        open_mode = "w"

    with jsonl_path.open(open_mode, encoding="utf-8") as logf:
        for i in range(len(rows), len(cases)):
            e = cases[i]
            kata = e["input"]
            ctx = e.get("context_text", "")
            src = prepare_input(kata)
            msgs = [
                {"role": "system", "content": MAC_FIRST_SYSTEM},
                {"role": "user", "content": mac_user_message(src, ctx)},
            ]
            sw_b = swap_pages()
            raw, fr, dt = call_local(
                args.base_url, args.model, msgs, args.temperature, timeout=args.timeout, max_tokens=args.max_tokens
            )
            sw_a = swap_pages()
            cands, json_ok = decode_candidates(raw)
            pred = cands[0] if cands else ""
            expect = e["expected_output"]
            cer = ajimee_utils.calculate_MinCER(expect, pred)
            at1 = ajimee_utils.calculate_accuracy_at1(expect, pred)
            row = {
                "surrounding_text": ctx + src,
                "henkan_text": src,
                "expect": expect,
                "result": pred,
                "raw_content": raw,
                "json_ok": json_ok,
                "cer": cer,
                "at1": at1,
                "elapsed_sec": dt,
                "swap_before": list(sw_b),
                "swap_after": list(sw_a),
                "finish_reason": fr,
            }
            rows.append(row)
            logf.write(json.dumps(row, ensure_ascii=False) + "\n")
            if (i + 1) % 50 == 0 or i + 1 == len(cases):
                cur_cer = mean(r["cer"] for r in rows) * 100
                cur_ex = sum(r["at1"] for r in rows)
                cur_j = sum(r["json_ok"] for r in rows)
                print(
                    f"[{i+1:3d}/{len(cases)}] cer={cur_cer:.2f}% exact={cur_ex}/{i+1} "
                    f"json={cur_j}/{i+1} med={median(r['elapsed_sec'] for r in rows):.2f}s",
                    flush=True,
                )

    sw_end = swap_pages()
    (args.output / f"{args.mode}.json").write_text(
        json.dumps(rows, ensure_ascii=False, indent=2) + "\n", encoding="utf-8"
    )
    summary = {
        "model": args.model,
        "prompt_format": "sumibi-mac-pr83-first-json",
        "dataset": args.dataset,
        "dataset_sha256": DATA_HASH,
        "allow_swap": True,
        "temperature": args.temperature,
        "max_tokens": args.max_tokens,
        "results": {
            args.mode: {
                "n": len(rows),
                "swap_start": list(sw_start),
                "swap_end": list(sw_end),
                "excluded": 0,
                "min_cer": mean(r["cer"] for r in rows),
                "min_cer_capped": mean(min(1.0, r["cer"]) for r in rows),
                "exact": sum(r["at1"] for r in rows),
                "json_ok": sum(r["json_ok"] for r in rows),
                "mean_s": mean(r["elapsed_sec"] for r in rows),
                "median_s": median(r["elapsed_sec"] for r in rows),
                "truncated": sum(r["finish_reason"] == "length" for r in rows),
            }
        },
        "case_ids": case_ids,
    }
    (args.output / "summary.json").write_text(
        json.dumps(summary, ensure_ascii=False, indent=2) + "\n", encoding="utf-8"
    )
    res = summary["results"][args.mode]
    print(
        f"\nDONE! uncap={res['min_cer']*100:.2f}% cap={res['min_cer_capped']*100:.2f}% "
        f"exact={res['exact']}/{res['n']} json={res['json_ok']}/{res['n']} "
        f"mean={res['mean_s']:.2f}s med={res['median_s']:.2f}s "
        f"swapouts+={sw_end[1]-sw_start[1]}",
        flush=True,
    )


if __name__ == "__main__":
    main()
