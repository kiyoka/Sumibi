# STEP 6 — Gemma 4 26B-A4B MLX 4bit の物理削減（#225）

2026-12-13、MacBook Air M4（24 GiB）。[最終評価](final/REPORT.md)に使った
[joint_1248](joint200-masks.json) の1,248組を除き、2,592組を別のチェックポイントに保存した。
元モデルは変更していない。

| 指標 | 元モデル | 削減版 |
|---|---:|---:|
| テンソルの合計バイト数（ヘッダー等を除く） | 15,340,981,404 | 11,162,175,708 |
| 各層のExpert数 | 128 | 62〜113 |
| ロード後のMLX active（MiB、各層36個常駐） | 4,741.74 | 4,738.40 |

重みは27.24%減ったが、常駐数を変えないページング実行ではロード後の差は3.34 MiB。
元モデルはSTEP 5実行時の参考値。削減版の今回のMLXピークは5,981.42 MiB。
同じ負荷でのピーク比較・応答時間の測定は未実施。**実行時メモリ25%減は確認できていない。**

## 検証

- 30層それぞれで、Expertの3射影とルーター射影の重み・量子化係数、Expert別倍率の計13テンソルを同じID順に詰め直した。書き出し後に全1,697テンソルを読み、390テンソルの残存行とその他の全バイトを元モデルと照合した。
- [検証24文](VALIDATION_24.md)の先頭4文（3318、447、4293、colloquial-speech-007）を3方式で通常生成した。追加マスクなしで、保存済みの新32.50%マスク版と出力文字列・生成トークン数が12/12件一致した。正解率を示す値ではない。全364文での一致は未確認。
- 層別に残存数が異なる。設定の `num_experts` は元モデルの幅で、専用ローダーが `sumibi_expert_ids` の対応表から各層の幅を設定する。標準のMLX-LMやLM Studioで直接ロードする形式ではない。

## 再実行

[元モデルと環境](README.md)を用意し、`MODEL_DIR` に元モデル、`PRUNED_DIR` に未作成の出力ディレクトリを指定する。重みはGitに含めない。

```bash
python3 benchmark/gemma4_prune.py "$MODEL_DIR" "$PRUNED_DIR"
python3 benchmark/gemma4_pruned_smoke.py "$PRUNED_DIR"
python3 -m unittest discover -s benchmark -p 'test_gemma4*.py'
```
