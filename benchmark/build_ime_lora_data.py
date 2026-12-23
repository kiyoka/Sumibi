#!/usr/bin/env python3
"""Build a zero-leakage Japanese IME LoRA dataset (v2: multi-domain, digits/units/ASCII enabled).

Uses Wikimedia Japanese Wikipedia parquet (required) plus optional multi-domain Japanese corpora
(`llm-jp/oasst1-21k-ja` JSONL and `kunishou/databricks-dolly-15k-ja` JSON) with SudachiPy
(`SplitMode.C`) readings, rule-based Japanese number/counter/ASCII readings, and curated
retention/homophone-contrast examples.

Strictly excludes any text overlapping an 8-character NFKC shingle of `JWTD_v2` (all 628 entries)
and asserts document-disjoint train/valid splits.
"""
from __future__ import annotations

import argparse
from collections import Counter
import json
from pathlib import Path
import random
import re
import sys
import unicodedata

import pyarrow.parquet as pq
from sudachipy import Dictionary, SplitMode

REPO_BENCH = Path(__file__).resolve().parent
sys.path.insert(0, str(REPO_BENCH))

from katakana_to_hiragana_converter import KatakanaToHiraganaConverter
from katakana_to_romaji_converter import KatakanaToRomajiConverter

DEFAULT_JWTD = REPO_BENCH / "JWTD_v2/upstream/JWTD_v2/v2/evaluation_items.json"

KANJI_RE = re.compile(r"[\u4E00-\u9FFF々]")
KATA_READING_RE = re.compile(r"^[ァ-ヶー]+$")
DIGITS_RE = re.compile(r"^[0-9]+$")
DECIMAL_RE = re.compile(r"^([0-9]+)\.([0-9]{1,3})$")
ALLOWED_SURFACE_RE = re.compile(
    r"^[ぁ-んァ-ヶー\u4E00-\u9FFF々0-9A-Za-z%、。・「」『』（）？！，．℃\-]+$"
)
PURE_KANA_PUNCT_RE = re.compile(r"^[ぁ-んァ-ヶー、。・「」『』（）？！，．]+$")
SENT_SPLIT_RE = re.compile(r"(?<=[。！？])")
NOISY_LINE_RE = re.compile(
    r"[=|\[\]{}<>*/\\@#&_`]|https?://|出典|脚注|参考文献|外部リンク|関連項目|```|\*\*|^\s*[-*0-9]+\.\s"
)

ASCII_READINGS: dict[str, str | list[str]] = {
    # Single letters (uppercase)
    "A": "エー", "B": "ビー", "C": "シー", "D": "ディー", "E": "イー",
    "F": "エフ", "G": "ジー", "H": "エイチ", "I": "アイ", "J": "ジェイ",
    "K": "ケー", "L": "エル", "M": "エム", "N": "エヌ", "O": "オー",
    "P": "ピー", "Q": "キュー", "R": "アール", "S": "エス", "T": "ティー",
    "U": "ユー", "V": "ブイ", "W": "ダブリュー", "X": "エックス", "Y": "ワイ", "Z": "ゼット",
    # Units
    "cm": ["センチメートル", "センチ"],
    "km": ["キロメートル", "キロ"],
    "mm": ["ミリメートル", "ミリ"],
    "kg": ["キログラム", "キロ"],
    "m": "メートル",
    "g": "グラム",
    "ml": "ミリリットル",
    "cc": "シーシー",
    "GB": "ギガバイト",
    "MB": "メガバイト",
    "KB": "キロバイト",
    "TB": "テラバイト",
    "GHz": "ギガヘルツ",
    "MHz": "メガヘルツ",
    "Hz": "ヘルツ",
    "%": "パーセント",
    "℃": "ド",
    # Tech / everyday acronyms & terms
    "PC": "ピーシー", "AI": "エーアイ", "API": "エーピーアイ", "URL": "ユーアールエル",
    "OS": "オーエス", "UI": "ユーアイ", "UX": "ユーエックス", "IT": "アイティー",
    "DX": "ディーエックス", "SNS": "エスエヌエス", "CPU": "シーピーユー", "GPU": "ジーピーユー",
    "RAM": "ラム", "SSD": "エスエスディー", "HDD": "エイチディーディー", "USB": "ユーエスビー",
    "HTML": "エイチティーエムエル", "CSS": "シーエスエス", "SQL": "エスキューエル",
    "HTTP": "エイチティーティーピー", "HTTPS": "エイチティーティーピーエス",
    "JSON": "ジェイソン", "XML": "エックスエムエル", "CSV": "シーエスブイ",
    "PDF": "ピーディーエフ", "PNG": "ピング", "JPEG": "ジェイペグ", "GIF": "ギフ",
    "PR": "ピーアール", "CI": "シーアイ", "CD": "シーディー", "ID": "アイディー",
    "IP": "アイピー", "QR": "キューアール", "TV": "テレビ", "JR": "ジェイアール",
    "IC": "アイシー", "SA": "エスエー", "PA": "ピーエー", "ATM": "エーティーエム",
    "LED": "エルイーディー", "DVD": "ディーブイディー", "BGM": "ビージーエム",
    "RPG": "アールピージー", "FPS": "エフピーエス", "VR": "ブイアール", "AR": "エーアール",
    "IoT": "アイオーティー", "LLM": "エルエルエム", "AWS": "エーダブリューエス",
    "GCP": "ジーシーピー", "SDK": "エスディーケー", "CLI": "シーエルアイ",
    "GUI": "ジーユーアイ", "VPN": "ブイピーエヌ", "DNS": "ディーエヌエス",
    "SSH": "エスエスエイチ", "NoSQL": "ノーエスキューエル",
    "Wi-Fi": "ワイファイ", "Web": "ウェブ", "WEB": "ウェブ",
    "Python": "パイソン", "Java": "ジャバ", "Ruby": "ルビー", "Rust": "ラスト",
    "Linux": "リナックス", "Windows": "ウィンドウズ", "Mac": "マック",
    "iPhone": "アイフォン", "Android": "アンドロイド", "GitHub": "ギットハブ",
    "Google": "グーグル", "Apple": "アップル", "Amazon": "アマゾン",
    "Docker": "ドッカー", "React": "リアクト", "Git": "ギット",
}

DIGIT_KATA = ["ゼロ", "イチ", "ニ", "サン", "ヨン", "ゴ", "ロク", "ナナ", "ハチ", "キュウ"]
MONTH_KATA = {
    1: "イチガツ", 2: "ニガツ", 3: "サンガツ", 4: "シガツ", 5: "ゴガツ", 6: "ロクガツ",
    7: "シチガツ", 8: "ハチガツ", 9: "クガツ", 10: "ジュウガツ", 11: "ジュウイチガツ", 12: "ジュウニガツ",
}
DAY_KATA = {
    1: "ツイタチ", 2: "フツカ", 3: "ミッカ", 4: "ヨッカ", 5: "イツカ", 6: "ムイカ",
    7: "ナノカ", 8: "ヨウカ", 9: "ココノカ", 10: "トオカ", 14: "ジュウヨッカ",
    20: "ハツカ", 24: "ニジュウヨッカ",
}
HOUR_KATA = {4: "ヨジ", 7: "シチジ", 9: "クジ"}
PERSON_KATA = {1: "ヒトリ", 2: "フタリ", 4: "ヨニン"}

SOKUON_K_COUNTERS = {
    "回": "カイ", "個": "コ", "件": "ケン", "階": "カイ", "校": "コウ",
    "巻": "カン", "曲": "キョク", "軒": "ケン", "脚": "キャク", "箇所": "カショ",
}
SOKUON_S_COUNTERS = {
    "歳": "サイ", "才": "サイ", "冊": "サツ", "隻": "セキ", "戦": "セン",
    "席": "セキ", "勝": "ショウ", "週": "シュウ", "種": "シュ", "章": "ショウ", "色": "ショク",
}
SOKUON_T_COUNTERS = {"点": "テン", "頭": "トウ", "着": "チャク", "台": "ダイ", "度": "ド", "段": "ダン"}
P_COUNTERS = {
    "本": ("ホン", "ボン", "ポン"),
    "分": ("フン", "プン", "プン"),
    "杯": ("ハイ", "バイ", "パイ"),
    "匹": ("ヒキ", "ビキ", "ピキ"),
    "泊": ("ハク", "ハク", "パク"),
    "発": ("ハツ", "ハツ", "パツ"),
    "編": ("ヘン", "ペン", "ペン"),
}


def int_to_kata(n: int) -> str | None:
    if n < 0 or n > 99_999_999:
        return None
    if n == 0:
        return "ゼロ"
    parts = []
    if n >= 10_000:
        man = n // 10_000
        m_str = int_to_kata(man)
        if not m_str:
            return None
        parts.append(m_str + "マン")
        n %= 10_000
    if n >= 1000:
        d = n // 1000
        if d == 1:
            parts.append("セン")
        elif d == 3:
            parts.append("サンゼン")
        elif d == 8:
            parts.append("ハッセン")
        else:
            parts.append(DIGIT_KATA[d] + "セン")
        n %= 1000
    if n >= 100:
        d = n // 100
        if d == 1:
            parts.append("ヒャク")
        elif d == 3:
            parts.append("サンビャク")
        elif d == 6:
            parts.append("ロッピャク")
        elif d == 8:
            parts.append("ハッピャク")
        else:
            parts.append(DIGIT_KATA[d] + "ヒャク")
        n %= 100
    if n >= 10:
        d = n // 10
        parts.append("ジュウ" if d == 1 else DIGIT_KATA[d] + "ジュウ")
        n %= 10
    if n > 0:
        parts.append(DIGIT_KATA[n])
    return "".join(parts)


def num_with_counter_to_kata(n: int, counter_surf: str, prev_surf: str) -> str | None:
    """Return combined katakana reading for (number, counter) when irregular/euphonic."""
    if counter_surf == "月" and 1 <= n <= 12:
        return MONTH_KATA[n]
    if counter_surf == "日" and 1 <= n <= 31:
        if n == 1:
            return "ツイタチ" if prev_surf == "月" else "イチニチ"
        if n in DAY_KATA:
            return DAY_KATA[n]
        base = int_to_kata(n)
        return (base + "ニチ") if base else None
    if counter_surf == "年":
        if n == 4:
            return "ヨネン"
        base = int_to_kata(n)
        return (base + "ネン") if base else None
    if counter_surf == "時" and n in HOUR_KATA:
        return HOUR_KATA[n]
    if counter_surf == "人" and n in PERSON_KATA:
        return PERSON_KATA[n]
    if counter_surf == "つ" and 1 <= n <= 9:
        return ["ヒトツ", "フタツ", "ミッツ", "ヨッツ", "イツツ", "ムッツ", "ナナツ", "ヤッツ", "ココノツ"][n - 1]

    if 1 <= n <= 9999:
        last = n % 10
        prefix = int_to_kata(n - last) if n >= 10 and last != 0 else ""
        if counter_surf in SOKUON_K_COUNTERS:
            cr = SOKUON_K_COUNTERS[counter_surf]
            if last == 1:
                return prefix + "イッ" + cr
            if last == 6:
                return prefix + "ロッ" + cr
            if last == 8:
                return prefix + "ハッ" + cr
            if n % 100 == 10:
                p2 = int_to_kata(n - 10) if n > 10 else ""
                return p2 + "ジュッ" + cr
        if counter_surf in SOKUON_S_COUNTERS:
            cr = SOKUON_S_COUNTERS[counter_surf]
            if last == 1:
                return prefix + "イッ" + cr
            if last == 8:
                return prefix + "ハッ" + cr
            if n % 100 == 10:
                p2 = int_to_kata(n - 10) if n > 10 else ""
                return p2 + "ジュッ" + cr
        if counter_surf in SOKUON_T_COUNTERS:
            cr = SOKUON_T_COUNTERS[counter_surf]
            if last == 1 and counter_surf in ("点", "頭", "着"):
                return prefix + "イッ" + cr
            if n % 100 == 10 and counter_surf in ("点", "頭", "着"):
                p2 = int_to_kata(n - 10) if n > 10 else ""
                return p2 + "ジュッ" + cr
        if counter_surf in P_COUNTERS:
            h_r, b_r, p_r = P_COUNTERS[counter_surf]
            if last == 1:
                return prefix + "イッ" + p_r
            if last == 3:
                return prefix + "サン" + b_r
            if last == 6:
                return prefix + "ロッ" + p_r
            if last == 8:
                return prefix + "ハッ" + p_r
            if n % 100 == 10:
                p2 = int_to_kata(n - 10) if n > 10 else ""
                return p2 + "ジュッ" + p_r
            base = int_to_kata(n)
            return (base + h_r) if base else None
    return None


# Curated retention + context-dependent homophone contrast + tech/colloquial examples (original)
RETENTION_EXAMPLES = [
    # Markdown preservation
    ("# ぷろじぇくとのがいよう", "# ぷろじぇくとのがいよう", "# プロジェクトの概要", "hiragana_input"),
    ("## いんすとーるてじゅん", "## いんすとーるてじゅん", "## インストール手順", "hiragana_input"),
    ("### せっていのへんこうほうほう", "### せっていのへんこうほうほう", "### 設定の変更方法", "hiragana_input"),
    ("#### よくあるしつもん", "#### よくあるしつもん", "#### よくある質問", "hiragana_input"),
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
    # Tech / Web / Numbers / Acronyms with rich context
    ("新しいPCを購入して", "かいはつかんきょうをせっとあっぷした。", "開発環境をセットアップした。", "hiragana_input"),
    ("スマホの画面に表示された", "きゅーあーるこーどをよみとってろぐいんする。", "QRコードを読み取ってログインする。", "hiragana_input"),
    ("サーバーの応答速度を計測したところ", "へいきんごじゅうみりびょうまでかいぜんした。", "平均50ミリ秒まで改善した。", "hiragana_input"),
    ("外部サービスの", "えーぴーあいをよびだすしょりにたいむあうとをついかした。", "APIを呼び出す処理にタイムアウトを追加した。", "hiragana_input"),
    ("関数の戻り値として", "せいすうがたのあたいがもどってくるしようになっている。", "整数型の値が戻ってくる仕様になっている。", "hiragana_input"),
    ("このライブラリの", "しようしょどおりにせっていしてもえらーがはっせいする。", "仕様書通りに設定してもエラーが発生する。", "hiragana_input"),
    ("ストレージの空き容量が", "にじゅうぎがばいとをきったのでふようなふぁいるをさくじょした。", "20GBを切ったので不要なファイルを削除した。", "hiragana_input"),
    ("ビルド時間が長いので", "きゃっしゅをゆうこうにしてこうそくかした。", "キャッシュを有効にして高速化した。", "hiragana_input"),
    ("本番データベースへの", "せつぞくけんげんをさいしょうげんにしぼる。", "接続権限を最小限に絞る。", "hiragana_input"),
    ("テスト環境で", "さいげんてじゅんをかくにんしてからしゅうせいする。", "再現手順を確認してから修正する。", "hiragana_input"),
    ("設定ファイルを", "へんしゅうしたあとにさーばーをさいきどうする。", "編集した後にサーバーを再起動する。", "hiragana_input"),
    ("高速道路の", "すまーとあいしーからおりてえすえーできゅうけいした。", "スマートICから降りてSAで休憩した。", "hiragana_input"),
    ("身長が", "ひゃくはちじゅうせんちめーとるをこえるせんしゅがおおい。", "180cmを超える選手が多い。", "hiragana_input"),
    # Context-dependent homophone contrasts
    ("請求書の", "けっさいがかんりょうしました。", "決済が完了しました。", "hiragana_input"),
    ("役員会の", "けっさいをうけてからけいやくをむすぶ。", "決裁を受けてから契約を結ぶ。", "hiragana_input"),
    ("工場の生産", "こうていをみなおしてひんしつをかいぜんする。", "工程を見直して品質を改善する。", "hiragana_input"),
    ("昼休みに児童たちが", "こうていでさっかーをしていた。", "校庭でサッカーをしていた。", "hiragana_input"),
    ("開会式では生徒たちが", "こうていをいちれつになってこうしんした。", "校庭を一列になって行進した。", "hiragana_input"),
    ("ソフトウェアを最新版に", "こうしんしてからさいきどうしてください。", "更新してから再起動してください。", "hiragana_input"),
    ("その意見に強く", "こうていてきなたいどをしめした。", "肯定的な態度を示した。", "hiragana_input"),
    ("昨日の学会で聞いた", "こうえんのないようをあとでまとめなおした。", "講演の内容を後でまとめ直した。", "hiragana_input"),
    ("休日は近所の", "こうえんをさんぽしてりふれっしゅしている。", "公園を散歩してリフレッシュしている。", "hiragana_input"),
    ("次回の出張スケジュールは", "まだみていのままなのできまりしだいれんらくします。", "まだ未定のままなので決まり次第連絡します。", "hiragana_input"),
    ("昨日届いたメールを", "まだみていないのであとでかくにんします。", "まだ見ていないので後で確認します。", "hiragana_input"),
    ("稟議書の", "しょうにんがおりしだい、てつづきをすすめます。", "承認が下り次第、手続きを進めます。", "hiragana_input"),
    ("先ほどの打ち合わせで", "けっていしたないようをきょうゆうします。", "決定した内容を共有します。", "hiragana_input"),
    ("昼休みに学校の", "こうばいぶでぱんとぎゅうにゅうをかった。", "購買部でパンと牛乳を買った。", "hiragana_input"),
    ("人気チケットの抽選は", "こうばいりつだったのであたらなかった。", "高倍率だったので当たらなかった。", "hiragana_input"),
    # Colloquial / everyday chat & speech
    ("さっきコンビニで", "あたらしいべんとうをかってきたんだけど、けっこうおいしかったよ。", "新しい弁当を買ってきたんだけど、結構おいしかったよ。", "hiragana_input"),
    ("明日は朝から雨らしいから", "おりたたみがさをもっていったほうがよさそう。", "折りたたみ傘を持って行った方がよさそう。", "hiragana_input"),
    ("週末に友達と", "おんせんりょこうにいくよていをたてている。", "温泉旅行に行く予定を立てている。", "hiragana_input"),
    ("最近ちょっと疲れてるから", "きょうははやめにねたほうがいいかもね。", "今日は早めに寝たほうがいいかもね。", "hiragana_input"),
    ("駅の近くでおいしい", "らーめんやをみつけたからこんどいっしょにいこうよ。", "ラーメン屋を見つけたから今度一緒に行こうよ。", "hiragana_input"),
    ("風邪をひいたみたいで", "のどがいたいからのどあめをかってかえろう。", "喉が痛いからのど飴を買って帰ろう。", "hiragana_input"),
    ("ストレス発散に", "やけぐいしたらたいじゅうがふえてしまった。", "やけ食いしたら体重が増えてしまった。", "hiragana_input"),
    ("図書館で借りた本を", "へんきゃくきげんまでによみおわった。", "返却期限までに読み終わった。", "hiragana_input"),
    ("台風の影響で", "しんかんせんのうんてんがいちじみあわせになった。", "新幹線の運転が一時見合わせになった。", "hiragana_input"),
    ("新商品の発表会で", "きしゃからのしつもんにていねいにこたえた。", "記者からの質問に丁寧に答えた。", "hiragana_input"),
]


def norm(s: str) -> str:
    return unicodedata.normalize("NFKC", s).casefold().strip()


def normalize_ascii_digits(s: str) -> str:
    """Convert fullwidth ASCII letters & digits to halfwidth while preserving Japanese punctuation."""
    out = []
    for ch in s:
        o = ord(ch)
        if 0xFF10 <= o <= 0xFF19 or 0xFF21 <= o <= 0xFF3A or 0xFF41 <= o <= 0xFF5A or ch == "％":
            out.append(unicodedata.normalize("NFKC", ch))
        else:
            out.append(ch)
    return "".join(out)


def build_blocked_shingles(jwtd_path: Path) -> tuple[set[str], set[str]]:
    entries = json.loads(jwtd_path.read_text(encoding="utf-8"))
    assert len(entries) == 628, f"Expected 628 entries, got {len(entries)}"
    exact_set: set[str] = set()
    shingles: set[str] = set()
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


def span_to_katakana(morphemes, rng: random.Random) -> tuple[str, bool, bool] | None:
    """Convert a sequence of Sudachi morphemes to katakana reading.

    Returns (katakana_str, has_digits, has_ascii) or None if any token is unsafe/ambiguous.
    """
    parts = []
    kanji_or_special = 0
    has_digits = False
    has_ascii = False
    i = 0
    n = len(morphemes)
    while i < n:
        m = morphemes[i]
        surf = m.surface()
        if not ALLOWED_SURFACE_RE.match(surf):
            return None

        # 1. Digits (possibly followed by decimal or counter)
        if DIGITS_RE.match(surf):
            if len(surf) > 1 and surf.startswith("0"):
                return None
            val = int(surf)
            has_digits = True
            kanji_or_special += 1
            prev_surf = morphemes[i - 1].surface() if i > 0 else ""
            if (
                i + 2 < n
                and morphemes[i + 1].surface() in (".", "．")
                and DIGITS_RE.match(morphemes[i + 2].surface())
                and len(morphemes[i + 2].surface()) <= 2
            ):
                int_k = int_to_kata(val)
                if not int_k:
                    return None
                frac_k = "".join(DIGIT_KATA[int(c)] for c in morphemes[i + 2].surface())
                parts.append(int_k + "テン" + frac_k)
                i += 3
                continue
            if i + 1 < n:
                nxt = morphemes[i + 1].surface()
                comb = num_with_counter_to_kata(val, nxt, prev_surf)
                if comb is not None:
                    parts.append(comb)
                    i += 2
                    continue
            k = int_to_kata(val)
            if not k:
                return None
            parts.append(k)
            i += 1
            continue

        # 2. Decimal token in a single morpheme
        dm = DECIMAL_RE.match(surf)
        if dm:
            int_k = int_to_kata(int(dm.group(1)))
            if not int_k:
                return None
            frac_k = "".join(DIGIT_KATA[int(c)] for c in dm.group(2))
            parts.append(int_k + "テン" + frac_k)
            has_digits = True
            kanji_or_special += 1
            i += 1
            continue

        # 3. Known ASCII acronym / unit / symbol
        if surf in ASCII_READINGS:
            val = ASCII_READINGS[surf]
            parts.append(rng.choice(val) if isinstance(val, list) else val)
            has_ascii = True
            kanji_or_special += 1
            i += 1
            continue

        # Reject any other ASCII/digit-mixed token
        if re.search(r"[0-9A-Za-z%℃\-]", surf):
            return None

        # 4. Kanji word
        if KANJI_RE.search(surf):
            kanji_or_special += len(KANJI_RE.findall(surf))
            if m.is_oov():
                return None
            r = m.reading_form()
            if not r or not KATA_READING_RE.match(r):
                return None
            if len(r) > len(surf) * 4 + 2:
                return None
            parts.append(r)
            i += 1
            continue

        # 5. Pure kana / punctuation
        if not PURE_KANA_PUNCT_RE.match(surf):
            return None
        k = "".join(chr(ord(c) + 0x60) if "ぁ" <= c <= "ん" else c for c in surf)
        parts.append(k)
        i += 1

    if kanji_or_special < 2:
        return None
    out = "".join(parts)
    if KANJI_RE.search(out) or re.search(r"[0-9A-Za-z]", out):
        return None
    return out, has_digits, has_ascii


def extract_span(sent: str, tok, rng: random.Random, prefer_context: bool = True):
    sent = normalize_ascii_digits(sent.strip())
    if "（" in sent or "）" in sent or "(" in sent or ")" in sent:
        return None
    if len(sent) < 16 or len(sent) > 130:
        return None
    if not ALLOWED_SURFACE_RE.match(sent):
        return None

    ms = list(tok.tokenize(sent, SplitMode.C))
    if len(ms) < 5:
        return None

    n = len(ms)
    mid_sentence = rng.random() < 0.50
    if prefer_context and rng.random() < 0.72:
        start = rng.randint(2, max(2, min(n - 3, n // 2 + 1)))
    else:
        start = 0 if rng.random() < 0.50 else rng.randint(1, max(1, n // 2))

    if mid_sentence:
        end = rng.randint(min(n - 1, start + 3), max(min(n - 1, start + 3), n - 1))
        while end > start + 2 and ms[end - 1].surface() in ("。", "！", "？"):
            end -= 1
    else:
        end = n

    if end - start < 3:
        return None

    target_ms = ms[start:end]
    target = "".join(m.surface() for m in target_ms)
    if len(target) < 7 or len(target) > 44:
        return None
    if target[0] in "、。）」』？！・-":
        return None

    res = span_to_katakana(target_ms, rng)
    if not res:
        return None
    kata, has_digits, has_ascii = res

    if start > 0 and rng.random() < 0.88:
        left_full = "".join(m.surface() for m in ms[:start])
        left_ctx = left_full[-45:] if len(left_full) > 45 else left_full
    else:
        left_ctx = ""

    return left_ctx, target, kata, has_digits, has_ascii


def collect_from_docs(
    docs_iter,
    source_name: str,
    target_count: int,
    tok,
    to_hira,
    to_roma,
    exact_set: set[str],
    shingles: set[str],
    seen_targets: set[str],
    rng: random.Random,
    max_per_doc: int = 2,
):
    records = []
    leaked_skipped = 0
    docs_used = 0
    for doc_id, text in docs_iter:
        if len(records) >= target_count:
            break
        if not text or len(text) < 20:
            continue
        if is_leaked(text[:220], exact_set, shingles):
            leaked_skipped += 1
            continue
        docs_used += 1
        got = 0
        lines = [ln.strip() for ln in text.splitlines() if ln.strip() and not NOISY_LINE_RE.search(ln)]
        rng.shuffle(lines)
        for ln in lines[:10]:
            if got >= max_per_doc or len(records) >= target_count:
                break
            sents = [s.strip() for s in SENT_SPLIT_RE.split(ln) if s.strip()]
            rng.shuffle(sents)
            for s in sents[:4]:
                if got >= max_per_doc or len(records) >= target_count:
                    break
                if is_leaked(s, exact_set, shingles):
                    leaked_skipped += 1
                    continue
                ext = extract_span(s, tok, rng, prefer_context=True)
                if not ext:
                    continue
                left_ctx, target, kata, has_digits, has_ascii = ext
                nt = norm(target)
                if nt in seen_targets or is_leaked(left_ctx + target, exact_set, shingles):
                    continue

                r = rng.random()
                if r < 0.75:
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
                    "doc_id": f"{source_name}:{doc_id}",
                    "mode": mode,
                    "surrounding_text": left_ctx + henkan,
                    "henkan_text": henkan,
                    "target": target,
                    "source": source_name,
                    "has_digits": has_digits,
                    "has_ascii": has_ascii,
                })
                got += 1
    print(
        f"  [{source_name:8s}] collected={len(records)}/{target_count} "
        f"(docs={docs_used}, leaked_skipped={leaked_skipped}, "
        f"digits={sum(r['has_digits'] for r in records)}, ascii={sum(r['has_ascii'] for r in records)})",
        flush=True,
    )
    return records


def split_disjoint(recs: list[dict], n_valid: int) -> tuple[list[dict], list[dict]]:
    valid = recs[:n_valid]
    valid_docs = {r["doc_id"] for r in valid}
    train = [r for r in recs[n_valid:] if r["doc_id"] not in valid_docs]
    return train, valid


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--parquet", type=Path, required=True, help="Wikimedia jawiki parquet file")
    parser.add_argument("--oasst", type=Path, default=None, help="Optional llm-jp/oasst1-21k-ja JSONL file")
    parser.add_argument("--dolly", type=Path, default=None, help="Optional kunishou/databricks-dolly-15k-ja JSON file")
    parser.add_argument("--out-dir", type=Path, required=True, help="Output directory for train.jsonl & valid.jsonl")
    parser.add_argument("--jwtd", type=Path, default=DEFAULT_JWTD, help="JWTD_v2 v2 evaluation_items.json")
    parser.add_argument("--wiki-size", type=int, default=5740, help="Total jawiki samples to collect (train + valid)")
    parser.add_argument("--wiki-valid", type=int, default=240, help="Validation count from jawiki")
    parser.add_argument("--oasst-size", type=int, default=3630, help="Total oasst1 samples to collect")
    parser.add_argument("--oasst-valid", type=int, default=130, help="Validation count from oasst1")
    parser.add_argument("--dolly-size", type=int, default=2630, help="Total dolly samples to collect")
    parser.add_argument("--dolly-valid", type=int, default=130, help="Validation count from dolly")
    parser.add_argument("--retention-repeats", type=int, default=10, help="Repetitions for curated retention templates")
    parser.add_argument("--seed", type=int, default=22520263)
    args = parser.parse_args()

    rng = random.Random(args.seed)
    args.out_dir.mkdir(parents=True, exist_ok=True)

    print("Loading JWTD_v2 leakage filter...", flush=True)
    exact_set, shingles = build_blocked_shingles(args.jwtd)
    print(f"Blocked {len(exact_set)} exact strings and {len(shingles)} 8-char shingles.", flush=True)

    tok = Dictionary(dict="core").create()
    to_hira = KatakanaToHiraganaConverter().convert
    to_roma = KatakanaToRomajiConverter().convert
    seen_targets: set[str] = set()

    train_records: list[dict] = []
    valid_records: list[dict] = []

    # 1. jawiki
    table = pq.read_table(args.parquet, columns=["id", "text"])
    wiki_idx = list(range(table.num_rows))
    rng.shuffle(wiki_idx)
    wiki_iter = ((i, table["text"][i].as_py() or "") for i in wiki_idx)
    wiki_recs = collect_from_docs(
        wiki_iter, "jawiki", args.wiki_size, tok, to_hira, to_roma, exact_set, shingles, seen_targets, rng
    )
    tr_w, va_w = split_disjoint(wiki_recs, args.wiki_valid)
    train_records.extend(tr_w)
    valid_records.extend(va_w)

    # 2. Optional oasst1-21k-ja
    if args.oasst is not None:
        oasst_docs = []
        with args.oasst.open("r", encoding="utf-8") as f:
            for i, line in enumerate(f):
                obj = json.loads(line)
                turns = [m.get("value", "") for m in obj.get("conversations", []) if m.get("value")]
                oasst_docs.append((i, "\n".join(turns)))
        rng.shuffle(oasst_docs)
        oasst_recs = collect_from_docs(
            oasst_docs, "oasst1", args.oasst_size, tok, to_hira, to_roma, exact_set, shingles, seen_targets, rng
        )
        tr_o, va_o = split_disjoint(oasst_recs, args.oasst_valid)
        train_records.extend(tr_o)
        valid_records.extend(va_o)

    # 3. Optional dolly-15k-ja
    if args.dolly is not None:
        dolly_raw = json.loads(args.dolly.read_text(encoding="utf-8"))
        dolly_docs = []
        for i, obj in enumerate(dolly_raw):
            parts = [obj.get("instruction", ""), obj.get("input", ""), obj.get("output", "")]
            dolly_docs.append((i, "\n".join(p for p in parts if p)))
        rng.shuffle(dolly_docs)
        dolly_recs = collect_from_docs(
            dolly_docs, "dolly", args.dolly_size, tok, to_hira, to_roma, exact_set, shingles, seen_targets, rng
        )
        tr_d, va_d = split_disjoint(dolly_recs, args.dolly_valid)
        train_records.extend(tr_d)
        valid_records.extend(va_d)

    # 4. Curated retention + context-dependent homophone contrasts
    normalized_ret = []
    for surr_or_ctx, henk, targ, mode in RETENTION_EXAMPLES:
        surr = surr_or_ctx if henk in surr_or_ctx else (surr_or_ctx + henk)
        normalized_ret.append((surr, henk, targ, mode))
    clean_ret = [
        item for item in normalized_ret
        if not is_leaked(item[2], exact_set, shingles) and not is_leaked(item[0], exact_set, shingles)
    ]
    print(f"  [retention] clean templates={len(clean_ret)}/{len(RETENTION_EXAMPLES)}", flush=True)
    for _ in range(args.retention_repeats):
        for surr, henk, targ, mode in clean_ret:
            train_records.append({
                "doc_id": "retention",
                "mode": mode,
                "surrounding_text": surr,
                "henkan_text": henk,
                "target": targ,
                "source": "retention",
                "has_digits": bool(re.search(r"[0-9]", targ)),
                "has_ascii": bool(re.search(r"[A-Za-z]", targ)),
            })

    rng.shuffle(train_records)
    rng.shuffle(valid_records)

    # Strict final leakage & disjointness assertions
    for sname, sdata in (("train", train_records), ("valid", valid_records)):
        for rec in sdata:
            assert not is_leaked(rec["target"], exact_set, shingles), f"Leak in {sname}: {rec}"
            assert not is_leaked(rec["surrounding_text"], exact_set, shingles), f"Leak in {sname}: {rec}"

    tr_docs = {r["doc_id"] for r in train_records if r["doc_id"] != "retention"}
    va_docs = {r["doc_id"] for r in valid_records}
    assert not (tr_docs & va_docs), "Doc overlap between train and valid!"

    for name, data in (("train.jsonl", train_records), ("valid.jsonl", valid_records)):
        with (args.out_dir / name).open("w", encoding="utf-8") as f:
            for rec in data:
                f.write(json.dumps(rec, ensure_ascii=False) + "\n")

    modes = Counter(r["mode"] for r in train_records)
    srcs = Counter(r["source"] for r in train_records)
    has_ctx = sum(1 for r in train_records if r["surrounding_text"] != r["henkan_text"])
    has_dig = sum(1 for r in train_records if r["has_digits"])
    has_asc = sum(1 for r in train_records if r["has_ascii"])
    print(f"DONE! train={len(train_records)}, valid={len(valid_records)}")
    print(f"Sources: {dict(srcs)}")
    print(f"Modes:   {dict(modes)}")
    print(
        f"Context: {has_ctx}/{len(train_records)} ({has_ctx/len(train_records):.1%}) "
        f"| digits={has_dig} ({has_dig/len(train_records):.1%}) "
        f"| ascii={has_asc} ({has_asc/len(train_records):.1%})"
    )


if __name__ == "__main__":
    main()
