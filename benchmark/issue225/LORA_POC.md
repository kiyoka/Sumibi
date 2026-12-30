# Issue #225 Phase 4：物理削減済み Gemma 4 6-bit 64E への日本語 IME 向け LoRA 追加学習 PoC

Phase 3 で特定した実用最優秀モデル **`sumibi-gemma4-6bit-64e`**（重み 12.36 GB / ロード 11.54 GiB）に対し、**MacBook Air M4（統合メモリ 24 GiB・追加コスト \$0）上の `mlx-lm`** で日本語かな漢字変換向け LoRA を適用し、無学習パレート上限（全 628 文 14.67%・未知 364 文 12.87%）をどこまで引き上げられるか検証した（2026-12-21〜2026-12-23）。

![Phase 4 LoRA PoC 結果：左は未知 JWTD_v2 364 文（v2-final）、右は JWTD_v2 全 628 文。Emacs 6-msg 形式では PoC3 が 11.72%（bf16）/ 11.78%（8b-g32・227 一致）、Sumibi-mac PR #83 2-msg JSON 形式では PoC4（8b-g32）が 10.96 GiB・中央値 1.03 秒・JSON 99.5%・185 一致を達成](lora-poc-comparison.png)

---

## 結論サマリ

- **`JWTD_v2` 全 628 文（ひらがな・greedy・`swapouts=0`）** で、**6-bit 64E + LoRA PoC3（Dataset v2 × `rank=32` × 300 steps）** は **`bf16` 混合精度（12.30 GiB）で MinCER 11.72%・完全一致 227/628（36.15%）**、さらに高速・省メモリ化した **`8-bit g32` 混合精度（10.96 GiB）でも MinCER 11.78%・完全一致 227/628（36.15%）・中央値 1.92 秒** を達成した（両者は文単位比較で 26 勝 38 敗 564 分・$p = 0.169$ と統計的に無差別、出力 85.8% が完全同一）。
- 特に **`PoC3 8-bit g32`（重み 11.77 GB / ロード 10.96 GiB）** は vision 層除去と 8-bit 圧縮により **無学習 Base `6-bit 64E`（12.36 GB / 11.54 GiB）よりさらに 0.58 GiB 軽く、16 GiB Mac にも収まり、中央値 1.92 秒（2 秒切り）** で動きながら、全 628 文で Base 64E（14.67% / 167 一致）を **−2.89 pt・256 勝 133 敗（$p = 4.5 \times 10^{-10}$）・完全一致 +60 文**、`8-bit 64E Base`（14.62% / 14.76 GiB）を **−2.84 pt・242 勝 121 敗・RAM −3.80 GiB** で上回る完全上位互換となった。
- 無学習パレート 3 強および PoC2 に対する全 628 文の文単位ペア比較（`PoC3 bf16`・両側符号検定）：
  - 対 `6-bit 64E Base`（14.67% / 167 一致）：**256 勝 127 敗 245 分（純増 +129 勝、$p = 4.0 \times 10^{-11}$、完全一致 +60）**
  - 対 `8-bit 64E Base`（14.62% / 176 一致 / 14.76 GiB）：**248 勝 114 敗 266 分（純増 +134 勝、$p = 1.5 \times 10^{-12}$、RAM −2.46 GiB）**
  - 対 `6-bit 80E Base`（14.67% / 177 一致 / 13.71 GiB）：**251 勝 134 敗 243 分（純増 +117 勝、$p = 2.6 \times 10^{-9}$、RAM −1.41 GiB）**
  - 対 `6-bit 64E + LoRA PoC2`（12.80% uncap / 207 一致）：**186 勝 135 敗 307 分（純増 +51 勝、$p = 0.0052$、完全一致 +20）**
- **完全未知 364 文（`v2-final`）** でも **12.87% → 11.76%（PoC2）→ 10.76%（PoC3 `8-bit g32`、134/364）→ 10.48%（PoC3 `bf16`、137/364 = 37.6%）** と過学習なく汎化し、Markdown 構文保持（`#`, `##`, `[](URL)`）・英日翻訳・ローマ字の 6 項目リグレッション確認も `bf16`・`8-bit g32` とも **6 / 6 合格**。
- 実用上の重要発見として、① 6-bit 再量子化 fuse では LoRA 差分の 61〜81% が丸め消えること（PoC2 `cos = 0.19〜0.24` / PoC3 `cos = 0.39`）、② MoE エキスパート（64E）は 6-bit のまま LoRA 205 モジュール（1.645B 密パラメータ）のみ高精度保存する混合精度 fuse（[fuse_gemma4_mixed.py](../fuse_gemma4_mixed.py)）において、**`bf16`（`cos = 0.991` / 12.30 GiB / 2.33 秒）** に加え、PoC3（`r32, 300 steps`）では **`8-bit group_size=32`（`cos = 0.867` / 10.96 GiB / 1.92 秒）** で精度をほぼ完全に保ちつつ毎トークンの帯域を −1.44 GB 削減できることを実証した。

### PoC1 / PoC2 / PoC3 / PoC4 の比較一覧

| 項目 | **PoC1**（初回試行） | **PoC2**（学習修正） | **PoC3**（Emacs 最高精度） | **PoC4**（`Sumibi-mac` PR #83 JSON ネイティブ） |
|---|---|---|---|---|
| **対象プロンプト** | Emacs 6-msg 平文 | Emacs 6-msg 平文 | Emacs 6-msg 平文 | **`Sumibi-mac` 2-msg JSON**（`.first` / `.alternatives`）＋ Emacs 両対応 |
| **ねらい** | 初回適用と課題抽出 | 損失・`scale`・fuse 修正 | 数値・技術 Web・文脈強化＋高速化 | `Sumibi-mac` JSON 準拠・`.alternatives` 無限反復解消・短単語対応 |
| **学習データ** | Dataset v1（8,240 件） | Dataset v1（同左） | Dataset v2（11,968 件・多ドメイン） | **Dataset v3**（11,992 件：`mac_first` 70% + `mac_alt` 16% + `emacs` 14%、短単語 30.2%、同音異義語 834 語群） |
| **LoRA 構成** | `r=16`, `scale=32`, 既定損失 | `r=16`, `scale=2`, `strict_masked_loss`, `s120` | `r=32`, `scale=2`, `lr=8e-5`, `s300` | `r=32`, `scale_override=1.0`, `batch=2×accum=4`（`peak=13.97 GiB`）, `s300` |
| **統合（fuse）** | 6-bit → `s4` `bf16` 発見 | 混合精度 `bf16`（12.30 GiB） | `bf16`（12.30 GiB） / **`8-bit g32`（10.96 GiB・1.92 秒）** | **`8-bit g32`（11.77 GB / 10.96 GiB・中央値 1.03 秒）** |
| **未知 364 文 MinCER** | `15.16%` → `11.63%` | `11.75%`（125 一致） | **`10.48%`**（bf16, 137） / **`10.76%`**（8b-g32, 134） | **`13.18% cap`**（115 一致・JSON 99.2%・1.07 秒）\* |
| **全 628 文 MinCER** | 未計測 | `12.67% cap`（207 一致） | **`11.72%`**（bf16, 227） / **`11.78%`**（8b-g32, 227） | **`15.16% cap`**（185 一致・JSON 99.5%・**1.03 秒**）\* |

\* PoC4 は `Sumibi-mac` PR #83 の **2-message JSON `.first` プロンプト**（few-shot 0 例・JSON 出力制約）での実測値。PoC1〜PoC3 は Emacs `sumibi.el` 6-message 平文プロンプト（few-shot 2 例）での実測値。

---

## 1. ゼロリーク学習データセット設計（v1 → v2）

評価ベンチマーク（`JWTD_v2` 全 628 文）とのリークを完全に防ぐため、[build_ime_lora_data.py](../build_ime_lora_data.py) で以下を構築した。

- **厳格なリーク排除**：`JWTD_v2` 全 628 件の `original_text` / `context_text` / `input` / `expected_output` を NFKC 正規化した **8 文字 shingle（41,494 件）** を構築し、対象文・左文脈・読みのいずれかが一致する候補を全除外（出力全件に対して重複 0 件および Train/Valid の文書分離をアサート検証済み）。
- **Dataset v1（PoC1 / PoC2 / 48E・32E 回復検証用）**：Wikimedia 日本語 Wikipedia（`20231101.ja/train-00014-of-00015.parquet`）のみから記事単位で最大 2 文抽出＋保持タスク 240 件。Train **8,240 件**／Valid **400 件**（英数字は除外、左文脈あり 52.7%）。
- **Dataset v2（PoC3 用・PoC2 弱点解消版）**：Wikipedia 偏重と英数字除外を解消するため、オープンな多ドメイン日本語コーパスを統合し、数字・年号・助数詞・英略語・単位のルールベース読み付与を導入。
  - **構成**：Train **11,968 件**（`jawiki` 5,499 [46%] / `llm-jp/oasst1-21k-ja` 3,500 [29%] / `kunishou/databricks-dolly-15k-ja` 2,499 [21%] / 保持・文脈別同音異義語対比 470 [4%]）／Valid **500 件**（文書完全分離：`jawiki` 240 / `oasst1` 130 / `dolly` 130）。
  - **分布改善**：数字・年号・単位を含む文 **16.5%（1,972 件）**・英略語・単位（`PC`, `AI`, `API`, `QR`, `cm`, `GB` 等）**2.9%（346 件）**（いずれも v1 では 0%）、左文脈あり **75.8%**（v1 の 52.7% から強化）、入力方式比はひらがな 75% / ローマ字 15% / カタカナ 10%。

---

## 2. PoC1 → PoC2 で特定した 3 つの技術的知見

### 知見 1：`mlx_lm` 既定損失の `<pad>` オフバイワン＋末尾 `\n` 偽ロス（全勾配の 66%）
- PoC1 では学習開始時の `val_loss` が `3.785` と不自然に高く、`val_loss` が `0.552` まで下がったのに変換精度が低下した。
- トークン別損失を診断した結果、実際の日本語変換トークンの CE は `0.00〜0.50` 程度だったのに対し、① `<turn|>` の後に付けた `\n` で **CE = 17.5**（Gemma 4 は `<turn|>` で即終了）、② `mlx_lm.tuner.trainer.default_loss` の `steps <= lengths[:, 1:]` によりパディング `<pad>`（id=0）1 トークンが混入して **CE = 28.6** が発生し、**勾配の約 66% が偽トークン予測に費やされていた**。
- **修正**：[train_gemma4_lora.py](../train_gemma4_lora.py) で `<turn|>` 終端（`\n` 除去）＋厳密 `<` マスクの `strict_masked_loss` を導入したところ、学習開始時の `val_loss` が `3.785 → 1.506` へ正常化し、学習で `1.785 → 0.600` まで滑らかに収束した。

### 知見 2：`mlx_lm` の `scale` は `alpha / r` の直接乗数
- `mlx_lm` の `LoRALinear` は `y + scale * (x @ A @ B)` をそのまま計算する（`rank` で割らない）。PoC1 の `scale=32.0` は標準 LoRA（`alpha/r = 2.0`）の 16 倍の過大摂動だった。
- 30 文診断で PoC1 の重みを Unfused のまま `scale=32 → 4` へ下げただけで MinCER が **21.45% → 10.87%**（対 Base 14.13%、−3.26 pt）へ急改善した。PoC2 では `scale=2.0`、`lr=1e-4`、`router.proj` 除外（全 30 層の `self_attn.{q,k,v,o}` + `mlp.{gate,up,down}`、**18.59M / 0.611%** パラメータ）とした。

### 知見 3：6-bit 再量子化 fuse の差分消失と「混合精度 `bf16` fuse」
- 小さな LoRA 差分（`rms(ΔW) ≈ 0.00024〜0.00037`）を 6-bit（64 段階）へ再量子化すると、元の差分とのコサイン類似度が **`0.191〜0.243`** まで崩れ、Unfused で得られた改善が LM Studio 上で消失した（364 文中 293 文がベースと完全一致に戻った）。
- 一方、64 個の MoE エキスパート（全重みの約 88%）は 6-bit のまま無変更とし、**LoRA を当てた密層（205 モジュール）のみ `bf16` で保存する混合精度 fuse**（[fuse_gemma4_mixed.py](../fuse_gemma4_mixed.py)）を実行すると：
  - 差分保存忠実度：**`cos = 0.975〜0.988`**（なお `8-bit` 混合精度は `cos = 0.64〜0.77` に留まった）
  - 重みサイズ：**13.18 GB**（vision 層自動除去によりベース 12.36 GB から +0.82 GB のみ）
  - LM Studio ロード RAM：**12.30 GiB**（24 GiB MacBook Air で全 628 文 `swapouts=0`）

---

## 3. ベンチマーク結果詳細

計測環境：MacBook Air M4（24 GiB）、LM Studio（`ctx=2048`、`parallel=1`、`temperature=0`、ウォームアップ 2 回除外）。

### A. 完全未知 364 文（`v2-final` / ひらがな入力）

| モデル | 重み（ロード RAM） | MinCER<br>(uncapped / capped) | 完全一致 / 364 | 平均 / 中央 / p95 | swapouts | 対 6-bit 64E<br>(勝 / 負 / 分) |
|---|---:|---:|---:|---:|---:|---:|
| Baseline `6-bit 64E` | 12.36 GB（11.54 GiB） | 12.87% / 12.87% | 102（28.0%） | 1.77 / 1.68 / 2.82 秒 | 0 | 基準 |
| Baseline `8-bit 64E` | 15.81 GB（14.76 GiB） | 12.82% / 12.82% | 109（29.9%） | 1.93 / 1.81 / 3.05 秒 | 0 | — |
| PoC1（`s32`・6-bit 再量子化） | 11.25 GB（10.48 GiB） | 15.16% / 15.16% | 85（23.4%） | 2.01 / 1.91 / 3.17 秒 | 0 | 96 / 146 / 122 |
| PoC1（`s4`・6-bit 再量子化） | 11.25 GB（10.48 GiB） | 13.06% / 13.06% | 105（28.8%） | 2.03 / 1.93 / 3.06 秒 | 0 | 36 / 35 / 293 |
| PoC1（`s4`・混合精度 `bf16`） | 13.21 GB（12.31 GiB） | 11.63% / 11.63% | 112（30.8%） | 2.56 / 2.42 / 4.03 秒 | 0 | 85 / 49 / 230 |
| PoC2（`step 120`, `r16`・混合精度 `bf16`） | 13.18 GB（12.30 GiB） | 11.75% / 11.75% | 125（34.3%） | 2.64 / 2.44 / 4.33 秒 | 488 *(~7.6 MB)* | 126 / 73 / 165 |
| **PoC3（`step 300`, `r32`, v2・`8-bit g32`）** | **11.77 GB（10.96 GiB）** | **10.76% / 10.76%** | **134（36.8%）** | **2.06 / 1.94 / 3.19 秒** | **0** | **145 / 71 / 148** |
| **PoC3（`step 300`, `r32`, v2・`bf16`）** | **13.21 GB（12.30 GiB）** | **10.48% / 10.48%** | **137（37.6%）** | 2.49 / 2.35 / 3.95 秒 | **0** | **148 / 67 / 149** |

- チェックポイント選定はいずれも `v2-final` と完全に独立した `v2-validation24`（24 文）で実施：
  - PoC2（Dataset v1・`r16`）：Base 12.71% → step 60: 10.43% / step 90: 12.95% / **step 120: 10.31%** / step 150: 11.65%
  - PoC3（Dataset v2・`r32`）：Base 12.71% → step 100: 12.64% / step 200: 10.21% / step 250: 9.86% / **step 300 (`scale=2.0`): 8.80%（9/24 一致、`gt1=0`）**
- PoC3 の学習は `37.17M / 3058.7M（1.215%）`・`lr=8e-5`・`dropout=0.05`・300 steps（2,400 件）・**235.7 分・`peak_mlx = 15.76 GiB`・`swapouts = 0`** で完走し、多ドメイン Valid の `val_loss` は `1.433 → 0.287`（PPL 1.33）と過学習なく下降した。`rank=32` へ倍増しても統合後の重み・RAM は PoC2 と同一（13.21 GB / 12.30 GiB）。

### B. `JWTD_v2` 全 628 文（ひらがな入力）

| モデル | 重み（ロード RAM） | 全 628 文 MinCER<br>(uncapped / **capped**) | 完全一致 / 628 | `v1` 200 文<br>(MinCER / 一致) | `v2-add` 428 文<br>(MinCER / 一致) | 平均 / 中央 / p95 | 最大 CER<br>(>100% / 打ち切り / swapout) |
|---|---:|---:|---:|---:|---:|---:|---:|
| Baseline `6-bit 64E` | 12.36 GB（11.54 GiB） | 14.67% / **14.67%** | 167（26.59%） | 17.42% / 48 (24.0%) | 13.38% / 119 (27.8%) | **1.80 / 1.67 / 3.14 秒** | 1.00（0 / 0 / 0） |
| Baseline `6-bit 80E` | 14.68 GB（13.71 GiB） | 14.67% / **14.67%** | 177（28.18%） | 16.87% / 53 (26.5%) | 13.64% / 124 (29.0%) | 1.84 / 1.71 / 3.21 秒 | 1.00（0 / 0 / 0） |
| Baseline `8-bit 64E` | 15.81 GB（14.76 GiB） | 14.62% / **14.62%** | 176（28.03%） | 17.32% / 53 (26.5%) | 13.36% / 123 (28.7%) | 1.93 / 1.78 / 3.42 秒 | **0.86**（0 / 0 / 0） |
| `6-bit 48E + LoRA` (`bf16`) | 10.85 GB（10.14 GiB） | 15.45% / **15.45%** | 187（29.78%） | 17.79% / 56 (28.0%) | 14.35% / 131 (30.6%) | 2.46 / 2.26 / 4.34 秒 | 1.00（0 / 0 / **0**） |
| `6-bit 64E + LoRA PoC2` (`bf16`) | 13.18 GB（12.30 GiB） | 12.80% / **12.67%** | 207（32.96%） | 14.31% / 65 (32.5%) | 12.09% / 142 (33.2%) | 2.56 / 2.37 / 4.42 秒 | 1.80（1 / 0 / **0**） |
| **`6-bit 64E + LoRA PoC3` (`8-bit g32`)** | **11.77 GB（10.96 GiB）** | **11.78% / 11.78%** | **227（36.15%）** | **13.61% / 70 (35.0%)** | **10.93% / 157 (36.7%)** | **2.08 / 1.92 / 3.56 秒** | **0.93（0 / 0 / 0）** |
| **`6-bit 64E + LoRA PoC3` (`bf16`)** | **13.21 GB（12.30 GiB）** | **11.72% / 11.72%** | **227（36.15%）** | 14.00% / 67 (33.5%) | **10.66% / 160 (37.4%)** | 2.51 / 2.33 / 4.35 秒 | **0.93（0 / 0 / 0）** |
| （参考）Gemini 3.5 Flash-Lite | クラウド（\$0.28） | — / **8.93%** | 336（53.50%） | — | — | 0.83 秒 | — |

- **`bf16` vs `8-bit g32` 混合精度比較（PoC3）**：LoRA 205 モジュール（1.645B 密パラメータ：`self_attn` 1.11B + `mlp` 0.535B）を `bf16`（3.29 GB / `cos = 0.991`）から **`8-bit group_size=32`**（1.85 GB / `cos = 0.867`）へ圧縮すると、毎トークンの読み込み帯域が **−1.44 GB** 減り、全 628 文で中央値応答 **`2.33 秒 → 1.92 秒`（−18%、2 秒切り）**・ロード RAM **`12.30 GiB → 10.96 GiB`（−1.34 GiB、Base 64E の 11.54 GiB より軽量）** へ改善した。それでいて精度は **11.72% → 11.78%（+0.06 pt）・完全一致 227/628 同数・出力 85.8%（539/628）完全同一・ペア比較 26 勝 38 敗 564 分（$p = 0.169$）** と統計的に無差別だった。なお `v1` 200 文では `8-bit g32` が **13.61% / 70 一致** と `bf16`（14.00% / 67 一致）をわずかに上回った。

- PoC3 は PoC2 で 1 件残っていた暴走（`[1702] に混声合唱 → にコンセイガッショウ`）も解消し、全 628 文で最大 CER **0.93**（`CER > 1.0` 0 件・空出力 0・打ち切り 0・`swapouts=0`）。特に現代日本語の多い `v2-add`（428 文）が **12.09% → 10.66%（−1.43 pt、完全一致 142 → 160）** と大きく伸びた。
- `48E + LoRA`（v1 データ・`r16`）は 628 文で `CER > 1.0` 0 件・完全一致 **187/628（29.78%）** と無学習 3 強すべてを完全一致数で上回った（`v1` 200 文も無学習 `48E` 21.78%/39 一致 → 17.79%/56 一致と −3.99 pt 回復）。

### C. ドメイン・タグ別分析（PoC2 弱点解消の検証・全 628 文）

PoC2（Dataset v1）で悪化・停滞していた数値表記・技術 Web・文脈依存が、Dataset v2 を投入した PoC3 で狙い通りに改善した：

| 区分（全 628 文中の件数） | 6-bit Base | PoC2 (`v1, r16`) | **PoC3 (`v2, r32`)** | PoC3 − PoC2 | PoC3 − Base | 完全一致 (B / P2 / P3) |
|---|---:|---:|---:|---:|---:|---:|
| 数値表記 `number-notation` (`n=89`) | 20.55% | 19.14% | **14.50%** | **−4.64 pt** | **−6.05 pt** | 11 / 12 / **17** |
| 技術・Web `tech-web` (`n=30`) | 7.19% | 8.82% | **5.12%** | **−3.71 pt** | **−2.07 pt** | 12 / 13 / **17** |
| 文脈依存 `context-dependent` (`n=78`) | 7.18% | 7.73% | **6.02%** | **−1.70 pt** | **−1.16 pt** | 34 / 35 / **42** |
| 実運用 FB `zenzai-fb` (`n=40`) | 7.79% | 7.89% | **6.45%** | **−1.44 pt** | **−1.34 pt** | 18 / 24 / **25** |
| Wikipedia `wiki` (`n=482`) | 17.31% | 14.79% | **13.71%** | **−1.08 pt** | **−3.60 pt** | 95 / 127 / **143** |
| ビジネス `business` (`n=25`) | 3.12% | 3.08% | **2.73%** | **−0.35 pt** | **−0.39 pt** | 16 / 17 / 16 |
| 口語チャット `colloquial-chat` (`n=26`) | 7.37% | 6.49% | **6.67%** | +0.18 pt | **−0.70 pt** | 10 / 12 / **14** |
| 口語会話 `colloquial-speech` (`n=25`) | 2.78% | 3.27% | 3.99% | +0.72 pt | +1.22 pt | 16 / 14 / 12 |

- 未知 364 文でも `number-notation`（`n=50`）が **21.85% → 20.26%（PoC2）→ 13.78%（PoC3、−8.07 pt vs Base）**、`context-dependent`（`n=58`）が **6.30% → 7.59% → 6.14%**、`tech-web`（`n=20`）が **5.74% → 7.21% → 5.84%**、`business`（`n=20`）が **3.09% → 2.93% → 2.16%** と全方位で改善した。
- 代表的な改善例（PoC2 → PoC3）：`再起動時の負荷だった` → `再帰呼び出しの深さだった`（`tech-web-007`）、`千九百七十一年に収穫過程を終了...` → `1971年に修士課程を修了...`（`5112`）、`先九百七十二年のでビュー以来五四枚目...` → `1972年のデビュー以来54枚目...`（`3326`）。

### D. 保持タスク確認（PoC3 `step 300` `bf16`・6 / 6 合格）
- `# ぷろじぇくとのせつめい` → `# プロジェクトの説明`
- `## いんすとーるほうほう` → `## インストール方法`
- `[かいはつしゃがいど](https://sumibi.org/guide)` → `[開発者ガイド](https://sumibi.org/guide)`
- `Please let me know if you have any questions.` → `質問があれば教えてください。`
- `The benchmark finished without memory swapping.` → `ベンチマークはメモリの入れ替えなしで終了しました。`
- `kyouha iitennki desune.` → `今日はいい天気ですね。`

---

## 4. 剪定率別（`64E → 48E → 32E`）の LoRA 回復限界検証（16 GiB Mac 展開）

無学習の折れ目（`64E → 56E`）を越えて削減した **`6-bit 48E`（62.5% 削減 / 10.04 GB）** および **`6-bit 32E`（75% 削減 / 7.72 GB）** に対し、PoC2 と同一の学習データ（Dataset v1）・学習条件（[train_gemma4_lora.py](../train_gemma4_lora.py)・`iters=150`, `batch=4`, `grad_accum=2`, `lr=1e-4`, `rank=16`, `scale=2.0`）で LoRA 回復学習を実施し、`v2-validation24` で最良チェックポイントとスケールを選定した上で混合精度 `bf16` fuse・未見 364 文（`v2-final`）で評価した。

![剪定率別（64E→48E→32E）の Base vs LoRA 回復カーブ。左はロード RAM vs 未見 364 文 MinCER、右は完全一致数。48E+LoRA（10.14 GiB）は 15.86%→13.71%・完全一致 85→118/364 へ回復し、無学習 6-bit 64E（102/364）や 8-bit 64E（109/364）を完全一致で上回る](lora-healing-curve.png)

### 剪定率別の回復結果一覧（完全未知 364 文 `v2-final` / `hiragana_input` / `temp=0`）

| エキスパート数 | 状態 | 重み（ロード RAM） | MinCER<br>(uncapped / capped) | 完全一致 / 364 | LoRA 改善幅 | 平均 / 中央 / p95 | 最大 CER（>100% / swapout） |
|---|---|---:|---:|---:|---:|---:|---:|
| **64E**（50% 残存） | Base（無学習） | 12.36 GB（11.54 GiB） | 12.87% / 12.87% | 102（28.0%） | — | 1.77 / 1.68 / 2.82 秒 | 0.69（0 / 0） |
| **64E**（50% 残存） | + LoRA PoC2 (`v1, r16, s120`) | 13.18 GB（12.30 GiB） | 11.75% / 11.75% | 125（34.3%） | −1.12 pt（+23 一致） | 2.64 / 2.44 / 4.33 秒 | 0.77（0 / 488） |
| **64E**（50% 残存） | **+ LoRA PoC3 (`v2, r32, s300`)** | **13.21 GB（12.30 GiB）** | **10.48% / 10.48%** | **137（37.6%）** | **−2.39 pt（+35 一致）** | 2.49 / 2.35 / 3.95 秒 | **0.67**（0 / **0**） |
| **56E**（44% 残存） | Base（無学習） | 11.20 GB（10.46 GiB） | 15.62% / 15.55% | 92（25.3%） | — | 1.77 / 1.65 / 2.80 秒 | 1.29（1 / 0） |
| **48E**（37.5% 残存） | Base（無学習） | 10.04 GB（9.38 GiB） | 15.86% / 15.86% | 85（23.4%） | — | 1.74 / 1.63 / 2.81 秒 | 0.77（0 / 0） |
| **48E**（37.5% 残存） | **+ LoRA (`v1, r16, s120, sc1`)** | **10.85 GB（10.14 GiB）** | **13.71% / 13.71%** | **118（32.4%）** | **−2.15 pt（+33 一致）** | 2.55 / 2.37 / 4.09 秒 | 0.89（0 / **0**） |
| **32E**（25% 残存） | Base（無学習） | 7.72 GB（7.22 GiB） | 21.62% / 21.62% | 62（17.0%） | — | 1.73 / 1.61 / 2.84 秒 | 0.85（0 / 0） |
| **32E**（25% 残存） | **+ LoRA (`v1, r16, s150, sc2`)** | **8.53 GB（7.98 GiB）** | **20.14% / 20.11%** | **71（19.5%）** | **−1.48 pt（+9 一致）** | 2.41 / 2.24 / 4.00 秒 | 1.08（1 / **0**） |

### 検証で確定した回復限界と棲み分け
1. **`6-bit 48E + LoRA`（10.14 GiB）が 16 GiB Mac 向け実用解として成立**
   - 学習：`peak_mlx = 13.02 GiB`・124.0 分・`swapouts = 0`、`val_loss` は `1.409 → 0.645`（step 120）。`v2-validation24` では `scale=2.0` で一部暴走が出たため `scale=1.0` で統合した。
   - 未見 364 文で `48E Base`（15.86%）を **−2.15 pt・132 勝 60 敗（完全一致 +33 文）**、`56E Base`（15.62% / 10.46 GiB）をも **−1.91 pt・129 勝 72 敗・省メモリ** で上回り、無学習 `6-bit 64E`（12.87% / 11.54 GiB）と文単位直接対決で **103 勝 107 敗 154 分の互角・完全一致では +16 文（118 vs 102）上回った**。`8-bit 64E`（14.76 GiB / 109 一致）よりも 4.62 GiB 省メモリで完全一致 +9 文。
   - Markdown・英日翻訳・ローマ字の 6 項目保持チェックも **6 / 6 合格**。
2. **`6-bit 32E + LoRA`（7.98 GiB）で密層 LoRA の回復限界（底）を確定**
   - 学習：`peak_mlx = 10.86 GiB`・125.3 分・`swapouts = 0`、`val_loss` は `2.012 → 0.827`（step 150）。`v2-validation24` では `Base` の暴走 2 件（uncapped 41.53% / capped 21.56%）を LoRA で暴走 0 件（17.19%）へ抑え込んだ。
   - 未見 364 文でも `32E Base`（21.62%）から **20.14%（−1.48 pt・148 勝 107 敗・`swapouts=0`・保持 6/6 合格）** へ改善したものの、75% 削減による +5.76 pt の急崖（`48E Base 15.86% → 32E Base 21.62%`）は密層 LoRA（1,200 件）では埋め切れなかった。
3. **実用モデル構成の確定**
   - **推奨デフォルト（16 GiB / 24 GiB Mac 両対応）**：`6-bit 64E + LoRA PoC3 (8-bit g32)`（**10.96 GiB**、中央値 **1.92 秒**、未知 364 文 **10.76%** / 134 一致、全 628 文 **11.78%** / **227 一致**）
   - **精度極限（24 GiB Mac 向け）**：`6-bit 64E + LoRA PoC3 (bf16)`（**12.30 GiB**、中央値 2.33 秒、未知 364 文 **10.48%** / 137 一致、全 628 文 **11.72%** / **227 一致**）
   - **さらに省メモリが必要な場合**：`6-bit 48E + LoRA`（**10.14 GiB**、未知 364 文 **13.71%** / 118 一致、全 628 文 **15.45%** / 187 一致）

---

## 5. `Sumibi-mac` PR #83 ネイティブ対応（PoC4：2-message JSON・`.alternatives` 無限反復解消）

PoC3（`8-bit g32`）を macOS 版 IME [`Sumibi-mac`](https://github.com/kiyoka/Sumibi-mac) で実運用したところ、Emacs（6-message 平文）とは異なる **2 つの構造的不一致** が判明した（2026-12-29〜2026-12-30）：

1. **入力方式の差**：`Sumibi-mac` は当初、訓令式を含む生ローマ字（例：`jituunnyou`）を直接 LLM へ送信していたため誤変換が多発した → ユーザー側で **`Sumibi-mac` PR #83**（送信前のローマ字→ひらがな事前変換＋プロンプト冒頭の「ひらがな・ローマ字と英語を〜」更新）を実装。
2. **プロンプト形式の差（OOD 崩壊と `.alternatives` 無限反復）**：`Sumibi-mac` は 2-message JSON 形式（`.first`：`{"candidates":["候補1"]}`、`.alternatives`：同音異義語・タイプミス補正・ひらがな・カタカナ・英訳の最大 12 候補 JSON）を使う。
   - Emacs 平文 100% で学習した **PoC3** は `Sumibi-mac` プロンプトで JSON 形式が完全に崩壊（JSON 適合率 0%・`.alternatives` は番号付き箇条書き化）。
   - 一方、無学習 **`Base 6-bit 64E`** は `.first` は JSON 100%（`v2-validation24` 11.96%）だったが、**`.alternatives` で `"じつうんよう","じつうんよう",...` と無限反復ループに陥り 20〜30 秒でタイムアウト**した（JSON 1/3・重複なし 0/3）。

### 5.1 Dataset v3（[build_ime_lora_data_mac.py](../build_ime_lora_data_mac.py)）と省メモリ学習

- **ゼロリーク Dataset v3**：`Sumibi-mac` PR #83 の `PromptBuilder`（`Conversion.swift`）にバイト完全一致する **Train 11,992 件／Valid 560 件** を構築（`JWTD_v2` 全 628 文との 8 文字 shingle 重複 0 件・文書分離・JSON 100% 検証済み）。
  - 形式比：`mac_first` **8,352（70%）** / `mac_alt` **1,896（16%）**（`Sumibi-mac` の `SudachiCandidates.tsv` からコーパス頻度フィルタした現代同音異義語 834 語群を含む） / `emacs` **1,744（14%）**。
  - 入力比：ひらがな 63% / 訓令式ローマ字 15% / ヘボン式ローマ字 12% / カタカナ 7% / 保持・キュレーション 3%（`<user_dictionary>`・Markdown・英日翻訳・QWERTY タイプミス補正）。日常入力に合わせて **短単語・複合語（2〜6 文字）を 30.2%（3,626 件）** 配合。
- **長プロンプト学習の省メモリ高速化**：`.alternatives` を含む長プロンプト（`--max-seq-length 608`）では `batch_size=4, grad_accum=2` でスワップが多発したが、**`--batch-size 2 --grad-accum 4`**（実効バッチサイズ 8 維持）へ切り替えたところ **`peak_mlx = 13.97 GiB`・`swapouts = 0`・200 steps 68.4 分** と約 10 倍高速に完走した。
- **スケール選定と混合精度統合**：Step 100 で再開した影響で AdamW 状態リセットにより `scale=2.0` が過学習したため、`v2-validation24`（`Sumibi-mac` プロンプト）で最適スケールを選定し（Base `11.96%`・`.alternatives` ループ 2/3 → `s300 sc=2.0` `14.57%` → **`s300 sc=1.0` `9.88%`・`.alternatives` 3/3 正常**）、**`8-bit group_size=32`（`--scale-override 1.0`）** で統合した（重み **11.77 GB**／LM Studio ロード **10.96 GiB**）。

### 5.2 実運用・`.alternatives`・保持機能検証（LM Studio 実機）

- **`.first` 実用スモーク（10/10 JSON 準拠・短単語 0.42〜0.85 秒）**：`じつうんよう` → `実運用`（0.42 秒）、`へんかんせいどがわるい` → `変換精度が悪い`（0.82 秒）、Markdown（`#` / `##` / `[](URL)`）3/3・英日翻訳 2/2・`<user_dictionary>`（大文字小文字厳密保持）すべて合格。
- **`.alternatives` 検証（6/6 JSON 準拠・無限反復 0 件・0.88〜1.18 秒）**：Base で 30 秒タイムアウトした `じつうんよう`・`はし`・`こうえん` 等が 1 秒前後で重複のない同音異義語＋ひらがな＋カタカナ＋英訳 JSON を返却。
- **`v2-validation24`（LM Studio 8b-g32）**：MinCER **10.77%**（6/24 一致、JSON **24/24**、`gt1=0`、中央値 **1.15 秒**）。実機 `Sumibi-mac` での日常入力試験（長文・Markdown 見出し等）でも実用十分な変換品質を確認した。

### 5.3 `JWTD_v2` 全 628 文・未知 364 文ベンチマーク（`Sumibi-mac` PR #83 `.first` JSON 形式）

[run_sumibi_mac_local.py](../run_sumibi_mac_local.py) により `Sumibi-mac` PR #83 の 2-message JSON `.first` プロンプトそのまま（`temperature=0`, `max_tokens=256`, `ctx=2048`, `parallel=1`, 推論リクエスト中 `swapouts=0`）で全 628 文を計測した：

| 対象セット | MinCER<br>(capped / uncapped) | 完全一致 | 厳格 JSON 準拠 | 平均 / 中央 / p95 | 最大 CER（>100% / 打ち切り） |
|---|---:|---:|---:|---:|---:|
| **全 628 文（`v2-all628`）** | **15.16%** / 19.65% | **185 / 628（29.46%）** | **625 / 628（99.52%）** | **1.18 / 1.03 / 2.12 秒** | 14.15（6 / 3） |
| └ 打ち切り 3 件除く 625 文 | **14.75%** / 14.90% | 185 / 625（29.60%） | **625 / 625（100.0%）** | 1.13 / 1.03 / 2.04 秒 | 1.60（3 / 0） |
| **未知 364 文（`v2-final`）** | **13.18%** / 20.67% | **115 / 364（31.59%）** | **361 / 364（99.18%）** | **1.25 / 1.07 / 2.12 秒** | 14.15（3 / 3） |
| `v1` 200 文 / `v2-add` 428 文 | 18.66% / **13.52%** | 55 (27.5%) / **130 (30.4%)** | 200/200 / 425/428 | 中央 0.91 秒 / 1.06 秒 | 1.60 / 14.15 |
| **現代日本語・非 Wiki 146 文** | **6.40% / 6.40%** | **73 / 146（50.00%）** | **146 / 146（100.0%）** | — | **0.58（0 / 0）** |

- **高速化と完全一致**：プロンプトが短い 2-message 構造により、中央値応答は **`1.03 秒`（p95 `2.12 秒`）** と Emacs 形式の PoC3（`1.92 秒` / p95 `3.57 秒`）から **−46% 高速化**。few-shot 0 例かつ JSON 出力制約がありながら、完全一致は全 628 文 **185/628**（未知 364 文 **115/364**）で無学習 `Base 6-bit 64E`（167/628・102/364）および `Base 8-bit 64E`（176/628・109/364）を上回った（対 `Base 6-bit 64E` ペア比較 198 勝 189 敗 241 分・$p=0.684$）。
- **日常・現代日本語の強さ**：非 Wiki 146 文では暴走 0 件・JSON 100%・MinCER **6.40%**（完全一致 50.0%）。特に口語チャット **`colloquial-chat`（5.97%）** と口語表現 **`colloquial-form`（4.87%）** では PoC3（6.45% / 5.20%）をも上回り、実運用フィードバック **`production-feedback`（7.70%・24/40 = 60% 一致）** でも高水準を維持した。
- **PoC3（11.78%）との差の要因と次期 PoC5 への指針**：
  1. `Sumibi-mac` プロンプトは few-shot 0 例・JSON 制約のため、左文脈参照例のある Emacs 6-msg プロンプトより `context-dependent`（6.97% → 9.55%）や長文 Wikipedia 断片（13.79% → 17.81% cap）が難しい。
  2. 途中再開による `scale=1.0` 半減と、Dataset v3 の 30% を短単語・30% を `.alternatives`/Emacs へ配分した結果、長文＋左文脈・数値表記への実質学習量が PoC3 の約半分に留まった。
  3. Wikipedia 長文／大桁数字の 3 件（`[328] エルゴステロール...`、`[406] 80500000...`、`[451] 11888888...`）で `temperature=0` 特有の反復打ち切り（`max_tokens=256`）が発生し uncapped を押し上げた。
  - 次期 **PoC5** では、① 最初から `batch_size=2, grad_accum=4` で途中再開なしに通し学習（`scale=2.0` 維持）、② 左文脈付き長文と数値表記の比率強化、③ `Sumibi-mac` 側での適切な `max_tokens`／反復抑制設定により、**1.0 秒応答・JSON 100%・`.alternatives` ループ 0 件を維持したまま PoC3 水準（11〜12% 台）へ到達できる**見通しが得られた。

---

## 6. 再実行コマンドとデータ

### Emacs 6-message 形式（PoC3）

```bash
# 1. ゼロリーク学習データ v2 生成（Wikimedia jawiki + oasst1-21k-ja + dolly-15k-ja）
python3 benchmark/build_ime_lora_data.py \
  --parquet /path/to/wiki_ja.parquet \
  --oasst /path/to/oasst1-21k-ja.jsonl \
  --dolly /path/to/dolly-15k-ja.json \
  --out-dir /path/to/lora_data_v2

# 2. MacBook Air M4 で LoRA PoC3 学習（300 steps ≒ 約 3.9 時間・peak 15.76 GiB・swapouts=0）
caffeinate -i python3 benchmark/train_gemma4_lora.py \
  --model /path/to/sumibi-gemma4-6bit-64e \
  --data-dir /path/to/lora_data_v2 \
  --adapter-dir /path/to/lora_poc3 \
  --iters 300 --batch-size 4 --grad-accum 2 --lr 8e-5 --rank 32 --scale 2.0 --dropout 0.05

# 3a. 推奨デフォルト（Emacs）：混合精度 8-bit (group_size=32) fuse（10.96 GiB・中央値 1.92 秒・全 628 文 11.78%）
python3 benchmark/fuse_gemma4_mixed.py \
  --model /path/to/sumibi-gemma4-6bit-64e \
  --adapter-path /path/to/lora_poc3 \
  --save-path /path/to/gemma4-6bit-64e-lora-poc3-s300-8bit-g32 \
  --fuse-bits 8 --group-size 32

# 3b. 精度極限（Emacs）：混合精度 bf16 fuse（12.30 GiB・中央値 2.33 秒・全 628 文 11.72%）
python3 benchmark/fuse_gemma4_mixed.py \
  --model /path/to/sumibi-gemma4-6bit-64e \
  --adapter-path /path/to/lora_poc3 \
  --save-path /path/to/gemma4-6bit-64e-lora-poc3-s300-bf16 \
  --fuse-bits 16
```

### `Sumibi-mac` PR #83 2-message JSON 形式（PoC4）

```bash
# 1. ゼロリーク学習データ v3 生成（Sumibi-mac .first / .alternatives + Emacs 両対応）
python3 benchmark/build_ime_lora_data_mac.py \
  --parquet /path/to/wiki_ja.parquet \
  --oasst /path/to/oasst1-21k-ja.jsonl \
  --dolly /path/to/dolly-15k-ja.json \
  --sudachi-tsv /path/to/Sumibi-mac/App/Resources/SudachiCandidates.tsv \
  --out-dir /path/to/lora_data_v3

# 2. 省メモリ学習（batch=2 × grad_accum=4, max_seq_length=608, peak ~14 GiB, swapouts=0）
caffeinate -i python3 benchmark/train_gemma4_lora.py \
  --model /path/to/sumibi-gemma4-6bit-64e \
  --data-dir /path/to/lora_data_v3 \
  --adapter-dir /path/to/lora_poc4 \
  --iters 300 --batch-size 2 --grad-accum 4 --max-seq-length 608 \
  --lr 6.5e-5 --rank 32 --scale 2.0 --dropout 0.05

# 3. 混合精度 8-bit g32 fuse（11.77 GB / 10.96 GiB）
python3 benchmark/fuse_gemma4_mixed.py \
  --model /path/to/sumibi-gemma4-6bit-64e \
  --adapter-path /path/to/lora_poc4 \
  --save-path /path/to/gemma4-6bit-64e-lora-poc4-mac-8bit-g32 \
  --fuse-bits 8 --group-size 32 --scale-override 1.0

# 4. Sumibi-mac PR #83 JSON 形式での JWTD_v2 全 628 文ベンチマーク
caffeinate -i python3 benchmark/run_sumibi_mac_local.py \
  benchmark/issue225/all628-6bit-64e-lora-poc4-mac-8bit-g32 \
  --model gemma4-64e-lora-poc4-mac-g32 --dataset v2-all628 --mode hiragana_input --temperature 0 --max-tokens 256
```

- 未知 364 文ログ（`64E`）：[PoC1 s32](final364-6bit-64e-lora-poc1/summary.json) · [PoC1 s4 6-bit](final364-6bit-64e-lora-poc1-s4/summary.json) · [PoC1 s4 bf16](final364-6bit-64e-lora-poc1-s4-bf16/summary.json) · [PoC2 s120 bf16](final364-6bit-64e-lora-poc2-s120-bf16/summary.json)
- 未知 364 文ログ（`48E` / `32E`）：[48E + LoRA bf16](final364-6bit-48e-lora-s120-sc1-bf16/summary.json) · [32E Base](final364-6bit-32e/summary.json) · [32E + LoRA bf16](final364-6bit-32e-lora-s150-bf16/summary.json)
- `JWTD_v2` 全 628 文ログ：[64E + LoRA PoC4 Mac JSON 8-bit g32 全 628 文](all628-6bit-64e-lora-poc4-mac-8bit-g32/summary.json) · [64E + LoRA PoC3 8-bit g32 全 628 文](all628-6bit-64e-lora-poc3-s300-8bit-g32/summary.json) · [64E + LoRA PoC3 bf16 全 628 文](all628-6bit-64e-lora-poc3-s300-bf16/summary.json) · [64E + LoRA PoC2 bf16 全 628 文](all628-6bit-64e-lora-poc2-s120-bf16/summary.json) · [48E + LoRA bf16 全 628 文](all628-6bit-48e-lora-s120-sc1-bf16/summary.json)
