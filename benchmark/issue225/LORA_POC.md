# Issue #225 Phase 4：物理削減済み Gemma 4 6-bit 64E への日本語 IME 向け LoRA 追加学習 PoC

Phase 3 で特定した実用最優秀モデル **`sumibi-gemma4-6bit-64e`**（重み 12.36 GB / ロード 11.54 GiB）に対し、**MacBook Air M4（統合メモリ 24 GiB・追加コスト \$0）上の `mlx-lm`** で日本語かな漢字変換向け LoRA を適用し、無学習パレート上限（全 628 文 14.67%・未知 364 文 12.87%）をどこまで引き上げられるか検証した（2026-12-21〜2026-12-22）。

![Phase 4 LoRA PoC 結果：左は未知 JWTD_v2 364 文（v2-final）、右は JWTD_v2 全 628 文。混合精度 bf16 fuse により 6-bit 64E Base（14.67%）から 12.67% capped / 12.80% uncapped（完全一致 167→207/628）へ改善](lora-poc-comparison.png)

---

## 結論サマリ

- **`JWTD_v2` 全 628 文（ひらがな・greedy・`swapouts=0`）** で、**6-bit 64E + LoRA PoC2（混合精度 `bf16` fuse / ロード 12.30 GiB）** は **MinCER 12.67%（capped）/ 12.80%（uncapped）、完全一致 207 / 628（33.0%）** を達成した。
- 無学習のパレート 3 強すべてを約 2 ポイント差で上回り、文単位ペア比較も圧倒的だった：
  - 対 `6-bit 64E`（14.67% / 167 一致）：**229 勝 134 敗 265 分（純増 +95 勝、$p < 10^{-6}$）**
  - 対 `8-bit 64E`（14.62% / 176 一致 / 14.76 GiB）：**227 勝 144 敗 257 分（純増 +83 勝、RAM −2.46 GiB）**
  - 対 `6-bit 80E`（14.67% / 177 一致 / 13.71 GiB）：**222 勝 151 敗 255 分（純増 +71 勝、RAM −1.41 GiB）**
- **完全未知 364 文（`v2-final`）** でも **12.87% → 11.75%（完全一致 102 → 125 / 364 = 34.3%、126 勝 73 敗）** と過学習なく汎化し、Markdown 構文保持（`#`, `##`, `[](URL)`）・英日翻訳・ローマ字の 6 項目リグレッション確認も **6 / 6 合格**。
- 実用上の重要発見として、**6-bit モデルへ小さな LoRA 差分をそのまま 6-bit 再量子化 fuse すると差分の 76〜81% が丸め消える**（コサイン類似度 `0.19〜0.24`）こと、および **MoE エキスパート（64E）は 6-bit のまま維持し LoRA 層だけ `bf16` で保存する混合精度 fuse**（[fuse_gemma4_mixed.py](../fuse_gemma4_mixed.py)）により `cos = 0.988`・ロード 12.30 GiB（vision 層自動除去込み）で LM Studio 動作することを確認した。

---

## 1. ゼロリーク学習データセット設計

評価ベンチマーク（`JWTD_v2` 全 628 文）とのリークを完全に防ぐため、[build_ime_lora_data.py](../build_ime_lora_data.py) で以下を構築した。

- **コーパス**：Wikimedia 日本語 Wikipedia（`20231101.ja/train-00014-of-00015.parquet`・92,631 記事）から記事単位で最大 2 文を抽出（15,454 記事使用）＋ SudachiPy（`SplitMode.C`）で読み付与。
- **厳格なリーク排除**：`JWTD_v2` 全 628 件の `original_text` / `context_text` / `input` / `expected_output` を NFKC 正規化した **8 文字 shingle（41,494 件）** を構築し、対象文・左文脈・読みのいずれかが一致する候補を全除外（3,070 件除外、出力全件に対して重複 0 件をアサート検証済み）。
- **構成**：Train **8,240 件**（Wikipedia 8,000 件＋保持タスク 240 件：Markdown 見出し/リンク・英日翻訳・ビジネス/技術/口語同音異義語）／ Valid **400 件**（記事単位で Train と完全分離）。
  - 入力方式比：ひらがな 71% / ローマ字 20% / カタカナ 9%、文途中スパン 57.1%、左文脈あり 52.7%。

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
| Baseline `6-bit 64E` | 12.36 GB（11.54 GiB） | 12.87% / 12.87% | 102（28.0%） | 1.77 / 1.68 / — 秒 | 0 | 基準 |
| Baseline `8-bit 64E` | 15.81 GB（14.76 GiB） | 12.82% / 12.82% | 109（29.9%） | 1.93 / 1.81 / — 秒 | 0 | — |
| PoC1（`s32`・6-bit 再量子化） | 11.25 GB（10.48 GiB） | 15.16% / 15.16% | 85（23.4%） | 2.01 / 1.91 / 3.17 秒 | 0 | 96 / 146 / 122 |
| PoC1（`s4`・6-bit 再量子化） | 11.25 GB（10.48 GiB） | 13.06% / 13.06% | 105（28.8%） | 2.03 / 1.93 / 3.06 秒 | 0 | 36 / 35 / 293 |
| PoC1（`s4`・混合精度 `bf16`） | 13.21 GB（12.31 GiB） | **11.63%** / **11.63%** | 112（30.8%） | 2.56 / 2.42 / 4.03 秒 | 0 | 85 / 49 / 230 |
| **PoC2（`step 120`・混合精度 `bf16`）** | **13.18 GB（12.30 GiB）** | **11.75%** / **11.75%** | **125（34.3%）** | 2.64 / 2.44 / 4.33 秒 | 488 *(~7.6 MB)* | **126 / 73 / 165** |

- PoC2 チェックポイント選定は `v2-final` と完全に独立した `v2-validation24`（24 文）で実施（Base 12.71% → step 60: 10.43% / step 90: 12.95% / **step 120: 10.31%** / step 150: 11.65%）。
- 混合精度 `bf16` 化により密層のメモリ帯域が増えるため、中央値応答は `1.68 秒 → 2.44 秒`（+0.76 秒）となった。

### B. `JWTD_v2` 全 628 文（ひらがな入力）

| モデル | 重み（ロード RAM） | 全 628 文 MinCER<br>(uncapped / **capped**) | 完全一致 / 628 | `v1` 200 文<br>(MinCER / 一致) | `v2-add` 428 文<br>(MinCER / 一致) | 平均 / 中央 / p95 | 最大 CER<br>(>100% / 打ち切り / swapout) |
|---|---:|---:|---:|---:|---:|---:|---:|
| Baseline `6-bit 64E` | 12.36 GB（11.54 GiB） | 14.67% / **14.67%** | 167（26.59%） | 17.42% / 48 (24.0%) | 13.38% / 119 (27.8%) | **1.80 / 1.67 / 3.21 秒** | 1.00（0 / 0 / 0） |
| Baseline `6-bit 80E` | 14.68 GB（13.71 GiB） | 14.67% / **14.67%** | 177（28.18%） | 16.87% / 53 (26.5%) | 13.64% / 124 (29.0%) | 1.84 / 1.71 / 3.24 秒 | 1.00（0 / 0 / 0） |
| Baseline `8-bit 64E` | 15.81 GB（14.76 GiB） | 14.62% / **14.62%** | 176（28.03%） | 17.32% / 53 (26.5%) | 13.36% / 123 (28.7%) | 1.93 / 1.78 / 3.44 秒 | **0.86**（0 / 0 / 0） |
| **6-bit 64E + LoRA PoC2 (`bf16`)** | **13.18 GB（12.30 GiB）** | **12.80% / 12.67%** | **207（32.96%）** | **14.31% / 65 (32.5%)** | **12.09% / 142 (33.2%)** | 2.56 / 2.37 / 4.42 秒 | 1.80（1 / 0 / **0**） |
| （参考）Gemini 3.5 Flash-Lite | クラウド（\$0.28） | — / **8.93%** | 336（53.50%） | — | — | 0.83 秒 | — |

- `CER > 1.0` は 628 文中 1 件のみ（`[120] に混声合唱 → にコンセイガッショウ`、空出力 0・打ち切り 0・`swapouts=0`）。

### C. ドメイン・タグ別分析（未知 364 文）と次期データ課題

| 区分（件数） | 6-bit Base | PoC1 (`bf16`) | PoC2 (`bf16`) | 変化 (vs Base) |
|---|---:|---:|---:|---:|
| Wikipedia / 一般 (`n=242`) | 16.39% | 14.74% | **14.55%** | **−1.84 pt** |
| 難読・固有語 `unpredictable-name` (`n=12`) | 25.21% | 21.56% | **17.55%** | **−7.66 pt** |
| 表記揺れ `orthographic-variant` (`n=18`) | 10.20% | 8.94% | **8.25%** | **−1.95 pt** |
| 数値表記 `number-notation` (`n=50`) | 21.85% | 20.72% | **20.00%** | **−1.85 pt** |
| 機能語 `functional-word` (`n=27`) | 7.04% | 6.27% | **6.00%** | **−1.04 pt** |
| 技術・Web `tech-web` (`n=20`) | 5.74% | 4.06% | 7.21% | +1.47 pt |
| 文脈依存 `context-dependent` (`n=58`) | 6.30% | 6.00% | 7.59% | +1.29 pt |

- Wikipedia 系・難読語・表記揺れが大幅に改善した一方、`tech-web` と `context-dependent` がわずかに悪化した主因は、① `ALLOWED_SURFACE_RE` が英数字（`0-9`, `A-Z`）を含む文を全除外していたこと、② 学習データの 97% が Wikipedia 百科事典文だったことにある。
- 次期データセット（英数字許容＋技術・口語・ビジネス文脈拡充）および `experts.switch_glu`（MoE エキスパート内部）への LoRA 拡張、さらに超軽量 **`6-bit 48E`（~10 GB）の LoRA 回復検証**が次の有望テーマとなる。

### D. 保持タスク確認（PoC2 `step 120` `bf16`・6 / 6 合格）
- `# ぷろじぇくとのせつめい` → `# プロジェクトの説明`
- `## いんすとーるほうほう` → `## インストール方法`
- `[かいはつしゃがいど](https://sumibi.org/guide)` → `[開発者ガイド](https://sumibi.org/guide)`
- `Please let me know if you have any questions.` → `質問があればお知らせください。`
- `The benchmark finished without memory swapping.` → `ベンチマークはメモリのスワッピングなしで終了しました。`
- `kyouha iitennki desune.` → `今日はいい天気ですね。`

---

## 4. 再実行コマンドとデータ

```bash
# 1. ゼロリーク学習データ生成（要 Wikimedia jawiki parquet + sudachipy + pyarrow）
python3 benchmark/build_ime_lora_data.py --parquet /path/to/wiki_ja.parquet --out-dir /path/to/lora_data

# 2. MacBook Air M4 で LoRA 学習（150 steps ≒ 約 2 時間・peak 15.18 GiB・swapouts=0）
caffeinate -i python3 benchmark/train_gemma4_lora.py \
  --model /path/to/sumibi-gemma4-6bit-64e \
  --data-dir /path/to/lora_data \
  --adapter-dir /path/to/lora_poc2 \
  --iters 150 --batch-size 4 --grad-accum 2 --lr 1e-4 --rank 16 --scale 2.0

# 3. 混合精度 bf16 fuse（MoE 64E は 6-bit 維持、LoRA 205 モジュールのみ bf16 統合）
python3 benchmark/fuse_gemma4_mixed.py \
  --model /path/to/sumibi-gemma4-6bit-64e \
  --adapter-path /path/to/lora_poc2_s120 \
  --save-path /path/to/gemma4-6bit-64e-lora-poc2-s120-bf16 \
  --fuse-bits 16
```

- 未知 364 文ログ：[PoC1 s32](final364-6bit-64e-lora-poc1/summary.json) · [PoC1 s4 6-bit](final364-6bit-64e-lora-poc1-s4/summary.json) · [PoC1 s4 bf16](final364-6bit-64e-lora-poc1-s4-bf16/summary.json) · [PoC2 s120 bf16](final364-6bit-64e-lora-poc2-s120-bf16/summary.json)
- `JWTD_v2` 全 628 文ログ：[PoC2 s120 bf16 全 628 文](all628-6bit-64e-lora-poc2-s120-bf16/summary.json)
