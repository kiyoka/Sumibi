# UnimeType Transliteration 2.0 — 計測結果

**今回の条件では、0.8B・4BともSumibi向けの変換精度が実用水準に届かなかった。** JWTD_v2/v2のローマ字（単語間空白なし）・ひらがな・カタカナ各628件で、0.8Bは各方式0〜3件が完全一致し、全件平均応答は0.665〜0.824秒。4Bは各方式2〜19件が完全一致し、全件平均応答は2.703〜2.904秒だった。例えば0.8Bは `noiraigakuruyouni`（正解「の依頼が来るように」）を「ノイライクをもうい」と出力した。4Bには変換文をJSONで返す出力もあった。いずれも生出力を採点し、[JWTD_v2のモデル比較表とグラフ](../JWTD_v2/REPORT.md)からは除外した。

2026-12-11にMacBook Air M4 / 24GB、LM Studio 0.4.28+2、MLX 6-bit（v2.6）で、専用JSON形式と左文脈を用いて計測した。4Bひらがなの途中停止分は集計せず、完走した再計測分を使用した。

- 0.8B：[計測環境](0.8b-environment-20261211.json)、実測JSONL（[ローマ字](0.8b-mlx6bit-v2-romaji-20261211.jsonl)・[ひらがな](0.8b-mlx6bit-v2-hiragana-20261211.jsonl)・[カタカナ](0.8b-mlx6bit-v2-katakana-20261211.jsonl)）
- 4B：[計測環境](4b-environment-20261211.json)、実測JSONL（[ローマ字](4b-mlx6bit-v2-romaji-20261211.jsonl)・[ひらがな](4b-mlx6bit-v2-hiragana-20261211-rerun1.jsonl)・[カタカナ](4b-mlx6bit-v2-katakana-20261211-rerun1.jsonl)）
