#!/usr/bin/env python3
"""Build a zero-leakage Japanese IME LoRA dataset for Sumibi Gemma 4 (#225)."""
import argparse
from collections import Counter
import json
import random
import re
import sys
import unicodedata
from pathlib import Path

import pyarrow.parquet as pq
from sudachipy import Dictionary, SplitMode

REPO_BENCH = Path(__file__).resolve().parent
sys.path.insert(0, str(REPO_BENCH))

from katakana_to_hiragana_converter import KatakanaToHiraganaConverter
from katakana_to_romaji_converter import KatakanaToRomajiConverter

DEFAULT_JWTD_V2_JSON = REPO_BENCH / "JWTD_v2/upstream/JWTD_v2/v2/evaluation_items.json"

KANJI_RE = re.compile(r"[\u4E00-\u9FFF々]")
KATA_READING_RE = re.compile(r"^[ァ-ヶー]+$")
ALLOWED_SURFACE_RE = re.compile(r"^[ぁ-んァ-ヶー\u4E00-\u9FFF々、。・「」『』（）？！，．]+$")
PUNCT_PASS_RE = re.compile(r"^[ぁ-んァ-ヶー、。・「」『』（）？！，．]+$")
SENT_SPLIT_RE = re.compile(r"(?<=。)")
NOISY_LINE_RE = re.compile(r"[=|\[\]{}<>*/\\@#%&_]|https?://|出典|脚注|参考文献|外部リンク|関連項目")

# Curated retention examples (Markdown preservation + EN->JA translation + business/colloquial/tech)
RETENTION_EXAMPLES = [
    # Markdown preservation
    ("# ぷろじぇくとのがいよう", "# ぷろじぇくとのがいよう", "# プロジェクトの概要", "hiragana_input"),
    ("## いんすとーるてじゅん", "## いんすとーるてじゅん", "## インストール手順", "hiragana_input"),
    ("### せっていのへんこうほうほう", "### せっていのへんこうほうほう", "### 設定の変更方法", "hiragana_input"),
    ("詳細は[こうしきどきゅめんと](https://example.com/docs)を参照してください。", "[こうしきどきゅめんと](https://example.com/docs)", "[公式ドキュメント](https://example.com/docs)", "hiragana_input"),
    ("詳細は[さいしんりりーす](https://github.com/example/repo)をご確認ください。", "[さいしんりりーす](https://github.com/example/repo)", "[最新リリース](https://github.com/example/repo)", "hiragana_input"),
    ("## jissouhoushinnnomemo", "## jissouhoushinnnomemo", "## 実装方針のメモ", "romaji_direct_input"),
    # EN -> JA translation
    ("Please review this pull request when you have time.", "Please review this pull request when you have time.", "お時間のあるときにこのプルリクエストをレビューしてください。", "hiragana_input"),
    ("The server failed to start due to a missing configuration file.", "The server failed to start due to a missing configuration file.", "設定ファイルが見つからないため、サーバーの起動に失敗しました。", "hiragana_input"),
    ("We plan to release the next version early next week.", "We plan to release the next version early next week.", "来週初めに次のバージョンをリリースする予定です。", "hiragana_input"),
    ("Thank you for your quick response and helpful feedback.", "Thank you for your quick response and helpful feedback.", "迅速なご返信と有益なフィードバックをありがとうございます。", "hiragana_input"),
    ("Memory usage dropped significantly after removing unused experts.", "Memory usage dropped significantly after removing unused experts.", "未使用のエキスパートを削除した後、メモリ使用量が大幅に減少しました。", "hiragana_input"),
    ("Let me check the logs and get back to you shortly.", "Let me check the logs and get back to you shortly.", "ログを確認して、すぐにご連絡いたします。", "hiragana_input"),
    # Business / Tech / Colloquial / Homophone contrast (completely original, disjoint from JWTD_v2)
    ("ほんじつのかいぎは", "ほんじつのかいぎは", "本日の会議は", "hiragana_input"),
    ("先ほどの打ち合わせでけっていしたないようをきょうゆうします。", "けっていしたないようをきょうゆうします。", "決定した内容を共有します。", "hiragana_input"),
    ("稟議書のしょうにんがおりしだい、てつづきをすすめます。", "しょうにんがおりしだい、てつづきをすすめます。", "承認が下り次第、手続きを進めます。", "hiragana_input"),
    ("請求書のけっさいがかんりょうしました。", "けっさいがかんりょうしました。", "決済が完了しました。", "hiragana_input"),
    ("役員会のけっさいをうけてからけいやくをむすぶ。", "けっさいをうけてからけいやくをむすぶ。", "決裁を受けてから契約を結ぶ。", "hiragana_input"),
    ("工場の生産こうていをみなおしてひんしつをかいぜんする。", "こうていをみなおしてひんしつをかいぜんする。", "工程を見直して品質を改善する。", "hiragana_input"),
    ("昼休みに児童たちがこうていでさっかーをしていた。", "こうていでさっかーをしていた。", "校庭でサッカーをしていた。", "hiragana_input"),
    ("その意見に強くこうていてきなたいどをしめした。", "こうていてきなたいどをしめした。", "肯定的な態度を示した。", "hiragana_input"),
    ("テスト環境でさいげんてじゅんをかくにんしてからしゅうせいする。", "さいげんてじゅんをかくにんしてからしゅうせいする。", "再現手順を確認してから修正する。", "hiragana_input"),
    ("ビルド時間が長いのできゃっしゅをゆうこうにしてこうそくかした。", "きゃっしゅをゆうこうにしてこうそくかした。", "キャッシュを有効にして高速化した。", "hiragana_input"),
    ("さっきコンビニであたらしいべんとうをかってきたんだけど、けっこうおいしかったよ。", "あたらしいべんとうをかってきたんだけど、けっこうおいしかったよ。", "新しい弁当を買ってきたんだけど、結構おいしかったよ。", "hiragana_input"),
    ("明日は朝から雨らしいからおりたたみがさをもっていったほうがよさそう。", "おりたたみがさをもっていったほうがよさそう。", "折りたたみ傘を持って行った方がよさそう。", "hiragana_input"),
    ("週末に友達とおんせんりょこうにいくよていをたてている。", "おんせんりょこうにいくよていをたてている。", "温泉旅行に行く予定を立てている。", "hiragana_input"),
    ("設定ファイルをへんしゅうしたあとにさーばーをさいきどうする。", "へんしゅうしたあとにさーばーをさいきどうする。", "編集した後にサーバーを再起動する。", "hiragana_input"),
    ("本番データベースへのせつぞくけんげんをさいしょうげんにしぼる。", "せつぞくけんげんをさいしょうげんにしぼる。", "接続権限を最小限に絞る。", "hiragana_input"),
    ("このライブラリはいぞんかんけいがすくなくどうにゅうしやすい。", "いぞんかんけいがすくなくどうにゅうしやすい。", "依存関係が少なく導入しやすい。", "hiragana_input"),
    ("新商品の発表会できしゃからのしつもんにていねいにこたえた。", "きしゃからのしつもんにていねいにこたえた。", "記者からの質問に丁寧に答えた。", "hiragana_input"),
    ("駅前の再開発でしょうぎょうしせつがあたらしくおーぷんした。", "しょうぎょうしせつがあたらしくおーぷんした。", "商業施設が新しくオープンした。", "hiragana_input"),
    ("図書館で借りた本をへんきゃくきげんまでによみおわった。", "へんきゃくきげんまでによみおわった。", "返却期限までに読み終わった。", "hiragana_input"),
    ("台風の影響でしんかんせんのうんてんがいちじみあわせになった。", "しんかんせんのうんてんがいちじみあわせになった。", "新幹線の運転が一時見合わせになった。", "hiragana_input"),
]


def norm(s: str) -> str:
    return unicodedata.normalize("NFKC", s).casefold().strip()


def build_blocked_shingles(jwtd_v2_json: Path) -> tuple[set[str], set[str]]:
    entries = json.loads(jwtd_v2_json.read_text(encoding="utf-8"))
    if len(entries) != 628:
        raise ValueError(f"Expected 628 JWTD_v2 entries, got {len(entries)}")
    exact_set = set()
    shingles = set()
    for e in entries:
        texts = [e.get("original_text", ""), e.get("context_text", ""), e.get("input", "")]
        texts.extend(e.get("expected_output", []))
        for t in texts:
            nt = norm(t)
            if not nt:
                continue
            exact_set.add(nt)
            if len(nt) >= 8:
                for i in range(len(nt) - 7):
                    shingles.add(nt[i : i + 8])
    return exact_set, shingles


def is_leaked(text: str, exact_set: set[str], shingles: set[str]) -> bool:
    nt = norm(text)
    if nt in exact_set:
        return True
    if len(nt) >= 8:
        for i in range(len(nt) - 7):
            if nt[i : i + 8] in shingles:
                return True
    return False


def span_to_katakana(morphemes) -> str | None:
    parts = []
    kanji_count = 0
    for m in morphemes:
        surf = m.surface()
        if not ALLOWED_SURFACE_RE.match(surf):
            return None
        if KANJI_RE.search(surf):
            kanji_count += len(KANJI_RE.findall(surf))
            if m.is_oov():
                return None
            r = m.reading_form()
            if not r or not KATA_READING_RE.match(r):
                return None
            if len(r) > len(surf) * 4 + 2:
                return None
            parts.append(r)
        else:
            if not PUNCT_PASS_RE.match(surf):
                return None
            k = "".join(chr(ord(c) + 0x60) if "ぁ" <= c <= "ん" else c for c in surf)
            parts.append(k)
    if kanji_count < 2:
        return None
    out = "".join(parts)
    if KANJI_RE.search(out):
        return None
    return out


def extract_spans_from_sentence(sent: str, tok, rng: random.Random):
    if "（" in sent or "）" in sent or "(" in sent or ")" in sent:
        return None
    if len(sent) < 18 or len(sent) > 120:
        return None
    if not ALLOWED_SURFACE_RE.match(sent):
        return None

    ms = list(tok.tokenize(sent, SplitMode.C))
    if len(ms) < 5:
        return None

    mid_sentence = rng.random() < 0.55
    n = len(ms)
    if mid_sentence:
        start = rng.randint(0, max(0, n // 2))
        end = rng.randint(min(n - 1, start + 3), max(min(n - 1, start + 3), n - 1))
        while end > start + 2 and ms[end - 1].surface() == "。":
            end -= 1
    else:
        start = 0 if rng.random() < 0.45 else rng.randint(1, max(1, n // 2))
        end = n

    if end - start < 3:
        return None

    target_ms = ms[start:end]
    target = "".join(m.surface() for m in target_ms)
    if len(target) < 8 or len(target) > 42:
        return None
    if target[0] in "、。）」』？！・":
        return None

    kata = span_to_katakana(target_ms)
    if not kata:
        return None

    if start > 0 and rng.random() < 0.70:
        left_full = "".join(m.surface() for m in ms[:start])
        left_ctx = left_full[-35:] if len(left_full) > 35 else left_full
    else:
        left_ctx = ""

    return left_ctx, target, kata


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--parquet", type=Path, required=True, help="Wikimedia Japanese Wikipedia parquet shard")
    parser.add_argument("--out-dir", type=Path, required=True, help="Output directory for train.jsonl / valid.jsonl")
    parser.add_argument("--jwtd-v2", type=Path, default=DEFAULT_JWTD_V2_JSON)
    parser.add_argument("--train-size", type=int, default=8000)
    parser.add_argument("--valid-size", type=int, default=400)
    parser.add_argument("--seed", type=int, default=2252026)
    args = parser.parse_args()

    rng = random.Random(args.seed)
    args.out_dir.mkdir(parents=True, exist_ok=True)

    print("Loading JWTD_v2 leakage filter...", flush=True)
    exact_set, shingles = build_blocked_shingles(args.jwtd_v2)
    print(f"Blocked {len(exact_set)} exact strings and {len(shingles)} 8-char shingles.", flush=True)

    tok = Dictionary(dict="core").create()
    to_hira = KatakanaToHiraganaConverter().convert
    to_roma = KatakanaToRomajiConverter().convert

    table = pq.read_table(args.parquet, columns=["id", "title", "text"])
    n_articles = table.num_rows
    print(f"Loaded {n_articles} Wikipedia articles from {args.parquet.name}", flush=True)

    article_indices = list(range(n_articles))
    rng.shuffle(article_indices)

    total_needed = args.train_size + args.valid_size
    records = []
    seen_targets = set()
    leaked_skipped = 0
    articles_used = 0

    for idx in article_indices:
        if len(records) >= total_needed:
            break
        text = table["text"][idx].as_py() or ""
        if is_leaked(text[:200], exact_set, shingles):
            leaked_skipped += 1
            continue
        articles_used += 1
        got_from_article = 0
        lines = [ln.strip() for ln in text.splitlines() if ln.strip() and not NOISY_LINE_RE.search(ln)]
        rng.shuffle(lines)
        for ln in lines[:8]:
            if got_from_article >= 2 or len(records) >= total_needed:
                break
            sents = [s.strip() for s in SENT_SPLIT_RE.split(ln) if s.strip()]
            rng.shuffle(sents)
            for s in sents[:3]:
                if got_from_article >= 2 or len(records) >= total_needed:
                    break
                if is_leaked(s, exact_set, shingles):
                    leaked_skipped += 1
                    continue
                extracted = extract_spans_from_sentence(s, tok, rng)
                if not extracted:
                    continue
                left_ctx, target, kata = extracted
                nt = norm(target)
                if nt in seen_targets or is_leaked(left_ctx + target, exact_set, shingles):
                    continue

                r = rng.random()
                if r < 0.70:
                    mode = "hiragana_input"
                    henkan = to_hira(kata)
                elif r < 0.90:
                    mode = "romaji_direct_input"
                    henkan = to_roma(kata)
                    if not henkan or any(c.isspace() for c in henkan):
                        continue
                else:
                    mode = "katakana_input"
                    henkan = kata

                if is_leaked(left_ctx + henkan, exact_set, shingles):
                    leaked_skipped += 1
                    continue

                seen_targets.add(nt)
                records.append({
                    "article_idx": idx,
                    "mode": mode,
                    "surrounding_text": left_ctx + henkan,
                    "henkan_text": henkan,
                    "target": target,
                    "source": "jawiki",
                })
                got_from_article += 1

    valid_records = records[: args.valid_size]
    train_records = records[args.valid_size :]

    clean_retention = [
        item for item in RETENTION_EXAMPLES
        if not is_leaked(item[2], exact_set, shingles) and not is_leaked(item[0], exact_set, shingles)
    ]
    for _ in range(8):
        for surr, henk, targ, mode in clean_retention:
            train_records.append({
                "article_idx": -1,
                "mode": mode,
                "surrounding_text": surr,
                "henkan_text": henk,
                "target": targ,
                "source": "retention",
            })

    rng.shuffle(train_records)

    for split_name, split_data in (("train", train_records), ("valid", valid_records)):
        for rec in split_data:
            assert not is_leaked(rec["target"], exact_set, shingles), f"Leak in {split_name}: {rec}"
            assert not is_leaked(rec["surrounding_text"], exact_set, shingles), f"Leak in {split_name}: {rec}"

    train_arts = {r["article_idx"] for r in train_records if r["article_idx"] >= 0}
    valid_arts = {r["article_idx"] for r in valid_records if r["article_idx"] >= 0}
    overlap = train_arts & valid_arts
    if overlap:
        valid_records = [r for r in valid_records if r["article_idx"] not in overlap]

    for name, data in (("train.jsonl", train_records), ("valid.jsonl", valid_records)):
        with (args.out_dir / name).open("w", encoding="utf-8") as f:
            for rec in data:
                f.write(json.dumps(rec, ensure_ascii=False) + "\n")

    modes = Counter(r["mode"] for r in train_records)
    mid = sum(1 for r in train_records if not r["target"].endswith("。"))
    has_ctx = sum(1 for r in train_records if r["surrounding_text"] != r["henkan_text"])
    print(
        f"DONE! train={len(train_records)}, valid={len(valid_records)}, "
        f"articles_used={articles_used}, leaked_skipped={leaked_skipped}"
    )
    print(
        f"Train modes: {dict(modes)} | mid_sentence={mid}/{len(train_records)} ({mid/len(train_records):.1%}) "
        f"| with_context={has_ctx}/{len(train_records)} ({has_ctx/len(train_records):.1%})"
    )


if __name__ == "__main__":
    main()
