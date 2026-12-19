# Phase 1：Expert Pruning ベースモデル候補の調査・選定（Issue #225）

更新日：2026-12-19。Gemma 4 26B-A4B 以外のオープンウェイト MoE モデルを含め、Sumibi（ローカル日本語 IME 変換）向けに **Expert Pruning（物理削減）の土台として有望な候補** を構造・ライセンス・削減余地・Thinking 制御・ローカル実行性の観点から比較した。

---

## 1. 選定基準

1. **未削減の日本語かな漢字変換精度**：現行基準の Gemma 4 26B-A4B（MLX 4bit、旧 AJIMEE-Bench ひらがな 200 文で平均 MinCER 18.68%／上限あり 18.28%）に迫る、または上回ること。
2. **細粒度 MoE（64E〜256E 級）**：1 Expert あたりの粒度が細かいほど、日本語 IME 変換に使われない Expert（他言語・コード・数学等）を切り落としやすい。
3. **Routed Experts の重み比率が高い**：非 MoE 部（巨大な埋め込みテーブルや Dense 層）が大きいと、Expert を削っても実メモリが減りにくい。
4. **Active パラメータが小さい（3B〜4B 級）**：削減後に MacBook Air（24 GiB 等）で応答中央値 2 秒以内を狙いやすい。
5. **物理削減後のローカル互換性**：`config.json` の `num_experts` 縮小等で `mlx-lm` / `llama.cpp` / LM Studio がそのままロードできる標準アーキテクチャであること。
6. **Thinking 制御とライセンス**：思考出力をオフ（または最小化）にして変換結果 1 文のみを出力でき、Apache 2.0 / MIT 等の再配布しやすいライセンスであること。

---

## 2. 候補モデルの構造・削減余地比較

Routed Experts 比率は各モデルの `config.json`（`num_hidden_layers × num_experts × 3 × hidden_size × moe_intermediate_size`）から算出した概算。4bit 容量は 1B パラメータあたり約 0.56 GB（量子化スケール・非量子化層込み）の目安（Gemma 4 は実測値）。

| 区分 | モデル（Hugging Face） | 総 / Active | 層 × Expert（top-k） | Routed Experts 比率 | 4bit 目安（元 → -31% → -50%） | Thinking 制御 | アーキテクチャ / ライセンス |
|---|---|---:|---|---:|---|---|---|
| 現行基準 | `mlx-community/gemma-4-26b-a4b-it-4bit` | 26B / 4B | 30 × 128E（top-8） | 約 84% | **15.3 → 11.3 → 8.9 GB**（実測） | オフ可（確認済） | `gemma4` / Gemma License |
| **本命 ①** | `tokyotech-llm/Qwen3-Swallow-30B-A3B-RL-v0.2`（および `SFT-v0.2`） | 30.5B / 3.3B | 48 × **128E**（top-8） | **約 95.0%**（28.99B） | 約 17.1 → 12.0 → **9.0 GB** | `enable_thinking=False`（要実機確認） | `qwen3_moe` / **Apache 2.0** |
| **本命 ②** | `llm-jp/llm-jp-4.1-32b-a3b-thinking`（および `4-32b-a3b`） | 32.1B / 3.8B | 32 × **128E**（top-8） | **約 94.0%**（30.20B） | 約 18.0 → 12.7 → **9.5 GB** | Harmony 形式 `reasoning_effort`（要実機確認） | `qwen3_moe` 互換 / **Apache 2.0** |
| **本命 ③（新世代）** | `Qwen/Qwen4-35B-A3B` | 35B（+20.5B PLE）/ 3〜3.8B | 40 × **256E**（top-8 +1共有） | 本体 35B の大半が MoE（PLE 20.5B は SSD 遅延読込可） | 本体 RAM 目安 約 20.5 → 14 → **11〜12 GB**（＋ディスクに PLE 約 11.5 GB） | `reasoning_effort="off"`（公式対応） | `qwen4` / **Apache 2.0** |
| **対照 ④** | `Qwen/Qwen3-30B-A3B-Instruct-2507` | 30.5B / 3.3B | 48 × **128E**（top-8） | **約 95.0%**（28.99B） | 約 17.1 → 12.0 → **9.0 GB** | **非 Thinking 専用** | `qwen3_moe` / **Apache 2.0** |
| 候補 ⑤ | `zai-org/GLM-4.7-Flash` | 30B / ~3B | 47 × **64E**（+共有） | 高（詳細要 `config.json` 実測） | 約 17 GB 前後 | `enable_thinking=False` | `glm4_moe_lite` / **MIT** |
| 候補 ⑥ | `nvidia/NVIDIA-Nemotron-3-Nano-30B-A3B` | 30B / 3.5B | ハイブリッド・**128E**（top-6 +1共有） | 中〜高（Mamba 層除く） | 約 17 GB 前後 | `enable_thinking=False` | `NemotronH`（Mamba+MoE） / NVIDIA Open Model License |
| 除外 / 低優先 | `ERNIE-4.5-21B-A3B` | 21B / 3B | 64E（top-6 +2共有） | — | 約 12 GB | — | 英中中心・日本語非公式のため除外 |
| 除外 / 低優先 | `Granite-4.0-H-Small` / `H-Tiny` | 32B/9B, 7B/1B | ハイブリッド Mamba+MoE | — | — | — | H-Small は Active 9B で重く、H-Tiny は 7B 規模で IME 知識不足懸念 |

---

## 3. 各有力候補の個別評価と確認事項

### ① `tokyotech-llm/Qwen3-Swallow-30B-A3B-RL-v0.2` / `SFT-v0.2`（最優先）
- **強み**：
  - 東京科学大 × 産総研が Qwen3-30B-A3B-Base を日本語高品質コーパスで継続事前学習（CPT）→ SFT → RL した日本語強化 MoE。
  - **Routed Experts が全体の約 95.0%** を占めるため、50% 削減すれば 4bit で **約 9.0 GB** まで縮む計算（Gemma 4 88E よりさらに小さく、16 GiB Mac でも視野に入る）。
  - GGUF（`yuseiito/Qwen3-Swallow-30B-A3B-RL-v0.2-GGUF`、`mmnga-o/Qwen3-Swallow-30B-A3B-RL-v0.2-gguf` 等）および MLX 4bit（`tocchitocchi/Qwen3-Swallow-30B-A3B-SFT-v0.2-MLX-4bit` 等）も流通。
- **Phase 2 で最初に確認すること**：
  - 推論特化（Thinking）モデルのため、`enable_thinking=False`（または空の `<think>\n\n</think>\n\n` プリフィル）で思考を完全に抑止しても変換精度が崩れないか、`RL-v0.2` と `SFT-v0.2` のどちらが IME 1 文出力に向くかをひらがな 5 文で確認する。

### ② `llm-jp/llm-jp-4.1-32b-a3b-thinking`（最優先）
- **強み**：
  - NII（LLMC）が約 12 兆トークンでスクラッチ学習した国産 MoE。語彙サイズ **196,608** で日本語のトークン効率が高く、IME の短文生成で有利。
  - 構造は **`Qwen3MoeForCausalLM`（`qwen3_moe`）完全互換**（32 層・128E・top-8、Routed Experts 約 **94.0%**）。①③と共通のプロファイリング・物理削減コードで扱える。
  - 公式 GGUF（`llm-jp/llm-jp-4-32b-a3b-thinking-gguf` 等）も公開。
- **Phase 2 で最初に確認すること**：
  - OpenAI Harmony 互換の `chat_template.jinja`（`analysis` / `commentary` / `final` チャンネル、`reasoning_effort`）を採用しており、標準の `llama.cpp` ではパーサー調整が必要な場合がある。
  - `reasoning_effort="low"`（または思考スキップ）で 1 文変換が安定し、余計な思考遅延が出ないかをひらがな 5 文で確認する。

### ③ `Qwen/Qwen4-35B-A3B`（最優先・新世代アーキテクチャ枠）
- **位置づけ**：2026-12-19 時点でオープンウェイト公開されている Qwen4 シリーズは **`Qwen/Qwen4-35B-A3B`**（および `-FP8` 版）の 1 系統のみ（`Qwen4-Max` 2.4T は API 専用）。
- **強み**：
  - 40 層 × **256E（top-8 + 1 共有、`moe_intermediate_size=512`）** という非常に細かい粒度を持ち、公式に `reasoning_effort="off"`（Thinking オフ）に対応。ライセンスも **Apache 2.0**。
  - 特徴的な **20.5B の Per-Layer N-gram Embedding（PLE / engram）テーブル** は、`llama.cpp`（`--lazy-mode on` + `mmap`）で SSD から遅延読込できるため、**実 RAM 上のボトルネックは本体 MoE 部（4bit で約 20.5 GB）だけ**になる。
  - 本体 MoE の 256E から 35〜50% を物理削減（＋不要な Vision / MTP を除去）できれば、**常駐 RAM を約 11〜14 GB に抑えて 24 GiB MacBook Air に収めつつ、20.5B の N-gram 語彙テーブルを SSD 参照で丸ごと維持できる** 可能性があり、固有名詞・漢字語彙が重要な日本語 IME にとって構造的な強みになり得る。
- **注意点**：
  - 削減してもディスク容量自体は PLE 分（約 11.5〜15 GB）を含めて 22〜26 GB 程度残る。
  - Gated DeltaNet + Qwen Sparse Attention + PLE の新アーキテクチャのため、物理削減とローカル再量子化（GGUF / MLX）の実装難易度は `qwen3_moe` より一段高い。まずは Phase 2 で未削減の日本語精度が Gemma 4 26B（18.68%）を上回るかを確認してから削減実装の投資判断を行う。

### ④ `Qwen/Qwen3-30B-A3B-Instruct-2507`（優先度高・対照基準）
- **強み**：
  - **最初から非 Thinking の純粋 Instruct モデル** であり、思考漏れ・テンプレート不整合のリスクが最も低い。
  - ① `Qwen3-Swallow-30B-A3B` と同一の `qwen3_moe`（48 層・128E・top-8、Routed Experts 95.0%）。Swallow による日本語 CPT の効き目を測る対照にもなる。
- **Phase 2 で確認すること**：
  - Qwen3.6 35B（30.07%）より日本語 IME 変換が良いか、Gemma 4 26B（18.68%）に迫れるかを確認する。

### ⑤ `zai-org/GLM-4.7-Flash`（優先度中）
- **強み**：MIT ライセンス、30B-A3B、`enable_thinking=False` 対応。
- **懸念**：64E のため 128E モデルより削減粒度が粗く、`glm4_moe_lite` 専用に物理削減・ランタイム検証を追加実装する必要がある。まずは Phase 2 の未削減精度が Gemma 4 に迫るかを見てから判断する。

### ⑥ `nvidia/NVIDIA-Nemotron-3-Nano-30B-A3B`（優先度中）
- **強み**：日本語公式対応、128E + 1 共有、`enable_thinking=False` 対応、MLX / GGUF あり。
- **懸念**：Mamba-2 + Transformer + MoE のハイブリッド（`NemotronH`）のため物理削減とローカルランタイム互換検証のコストが高い。ライセンスも純粋な Apache 2.0 ではない。

---

## 4. Phase 1 の結論と Phase 2 への推奨順

**Phase 2 の第 1 陣スクリーニング対象は、`qwen3_moe` 系の 3 モデル（①②④）＋ 新世代の `Qwen4-35B-A3B`（③）の計 4 モデルとする。**

Phase 2（EC2 `g6e.2xlarge` 等での未削減ベースライン計測）の推奨実行順：
1. **`Qwen/Qwen4-35B-A3B`**（最新世代＋256E＋PLE の素の日本語 IME 精度を確認。`reasoning_effort="off"` で 5 文 → 200 文）
2. **`Qwen/Qwen3-30B-A3B-Instruct-2507`**（非 Thinking 専用の安定基準＋`qwen3_moe` 対照。5 文 → 200 文）
3. **`tokyotech-llm/Qwen3-Swallow-30B-A3B-RL-v0.2`**（および必要に応じ `SFT-v0.2`。`enable_thinking=False` の挙動を 5 文確認 → 200 文）
4. **`llm-jp/llm-jp-4.1-32b-a3b-thinking`**（Harmony 形式＋`reasoning_effort` 低減／思考抑止の挙動を 5 文確認 → 200 文）
5. 上記 4 つで Gemma 4 26B（18.68%）を上回る候補が出なければ、⑤ `GLM-4.7-Flash`・⑥ `Nemotron-3-Nano-30B-A3B` へ広げる。

---

## 5. Phase 2 実施結果（2026-12-20・EC2 `g5.2xlarge` NVIDIA A10G）

共通条件：旧 AJIMEE-Bench（SHA-256 `e9eb668fd6aa14b1e26436f429b5550108af0a1dfd443b8cea0bcb3ab3028fca`）ひらがな入力、`llama-server b13520`（CUDA 12.8）、`ctx=2048`、`temperature=0`、`max_tokens=256`、ウォームアップ 2 回除外、`--reasoning off --reasoning-budget 0`（全モデルで思考漏れ・空出力・打ち切り 0 件）。

### 先頭 5 文スクリーニング結果（全 6 モデル＋既存 Gemma 4 参考値）

| モデル（未削減） | 量子化 / ファイル | 5 文 上限あり MinCER | 5 文 上限なし MinCER | 完全一致 | 平均応答（EC2 A10G） | ログ / 観察 |
|---|---|---:|---:|---:|---:|---|
| （参考）Gemma 4 26B | MLX 4bit（Mac） | 9.82% | 9.82% | 3/5 | — | 現行基準 |
| **`Qwen4-35B-A3B`** | `Q4_K_M`（34 GiB） | **9.50%** | **9.50%** | **2/5** | 0.31 秒 | [5文ログ](phase2-ec2/qwen4-35b-a3b-q4km-hiragana5.jsonl) · 唯一実用水準だったため **200 文へ進出** |
| `GLM-4.7-Flash` | `Q4_K_M`（17 GiB） | 35.88% | 35.88% | 1/5 | 0.23 秒 | [5文ログ](phase2-ec2/glm-4.7-flash-q4km-hiragana5.jsonl) · ひらがな残存＋3 文目で幻覚 |
| `Nemotron-3.5-Lightning-30B-A3B` | `IQ4_XS`（18 GiB） | 43.69% | 43.69% | 0/5 | 0.25 秒 | [5文ログ](phase2-ec2/nemotron-3.5-lightning-30b-a3b-hiragana5.jsonl) · `男性勇者の正統性`・`調査兵学校` 等の誤変換 |
| `llm-jp-4.1-32b-a3b-thinking` | `Q4_K_M`（21 GiB） | 46.75% | 46.75% | 0/5 | 0.22 秒 | [5文ログ](phase2-ec2/llm-jp-4.1-32b-a3b-thinking-q4km-hiragana5.jsonl) · 左文脈混入・`半角`/`骨頭品`/`東南` の誤変換 |
| `Qwen3-30B-A3B-Instruct-2507` | `Q4_K_M`（18 GiB） | 50.56% | 58.90% | 1/5 | 0.19 秒 | [5文ログ](phase2-ec2/qwen3-30b-a3b-instruct-2507-q4km-hiragana5.jsonl) · 左文脈繰返し・3 文目でカタカナ丸投げ |
| `Qwen3-Swallow-30B-A3B-RL-v0.2` | `Q4_K_M`（18 GiB） | 100.00% | 307.23% | 0/5 | 0.51 秒 | [5文ログ](phase2-ec2/qwen3-swallow-30b-a3b-rl-v0.2-q4km-hiragana5.jsonl) · 解説出力・ひらがな未変換 |
| `Nemotron-3-Nano-30B-A3B` | `Q4_K_M`（23 GiB） | — | — | — | — | `-ngl 99` で 22.5 GiB VRAM 超過のため起動せず（上位世代 3.5 Lightning が 43.69% のため見送り） |

### `Qwen4-35B-A3B`（Q4_K_M）ひらがな 200 文 本計測結果

- **ログ**：[phase2-ec2/qwen4-35b-a3b-q4km-hiragana200.jsonl](phase2-ec2/qwen4-35b-a3b-q4km-hiragana200.jsonl)
- **上限あり MinCER**：**27.67%** / **上限なし MinCER**：**28.01%** / **完全一致**：**32 / 200**
- **空出力・打ち切り・思考漏れ**：すべて **0 件**（平均応答 0.34 秒 ※ EC2 A10G 参考値）

### Phase 2 結論
- 30B〜80B 級のオープンウェイト MoE 候補を一通り網羅検証した結果、**未削減の状態で Gemma 4 26B-A4B（18.28% / 55/200）に迫る別系統 MoE は確認できなかった**。最良だった `Qwen4-35B-A3B` でも未削減 27.67%（32/200）であり、すでに 8.91 GB まで物理削減済みの Gemma 4 64E（23.30% / 36/200）に届いていない。
- したがって、**Issue #225 の Expert Pruning のベースモデルは引き続き Gemma 4 26B-A4B を本命とする**のが妥当と判断する。
