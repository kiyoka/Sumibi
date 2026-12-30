# Issue #225：Sumibi向け MoE モデルのベース選定と Expert Pruning

ローカル環境（MacBook Air M4・統合メモリ 24 GiB 等）で Sumibi の日本語かな漢字変換を高精度・省メモリ・低遅延に動かすため、**どの MoE（Mixture of Experts）モデルを土台にするかの選定から始め、有望なモデルに対して Expert Pruning（物理削減）を検証する**。

[Phase 1：ベースモデル候補の調査・選定](BASE_MODEL_SELECTION.md) ／ [比較レポート：Gemma 4 削減版と Qwen 35B・80B](COMPARISON.md) ／ [Phase 4：剪定後 LoRA 追加学習 PoC](LORA_POC.md) ／ [Gemma 4 元モデルと88E版の詳細](LM_STUDIO_88E.md) ／ [要件ドラフト](../../aidlc/spaces/default/intents/261212-moe-ime-pruning/inception/requirements-analysis/requirements.md)

---

## 進め方（方針）

初期検証は Gemma 4 26B-A4B で先行実施したが、今後は単一モデルに固定せず、以下の 3 段階で進める。

### Phase 1：ベースモデル候補の調査・選定
Expert Pruning の土台として成立しやすいオープンウェイト MoE モデルを、以下の観点で洗い出す。

1. **未削減での日本語変換精度**：現行基準の Gemma 4 26B-A4B（MLX 4bit、旧 AJIMEE-Bench ひらがな 200 文で平均 MinCER 18.68%／上限あり 18.28%）に迫る、または上回る見込みがあること。
2. **細粒度 MoE（64E〜256E 級）**：Expert 数が十分細かく、日本語 IME 変換に使われない領域（他言語・コード・数学等）を削りやすいこと。
3. **重みの大半が Routed Experts であること**：巨大な非 MoE 構造（例：数十 B 規模の埋め込みテーブル等）が支配的だと、Expert を削ってもメモリ削減効果が頭打ちになる。
4. **Active パラメータの小ささ（目安 3B〜4B 級）**：削減後に MacBook Air 等のローカル端末で実用的な応答速度（中央値 2 秒以内目安）を狙えること。
5. **物理削減後のローカル実行互換性**：`config.json` の `num_experts` 縮小などにより、`mlx-lm` / `llama.cpp` / LM Studio でそのままロード・推論できる構造であること。
6. **出力制御とライセンス**：Thinking（思考出力）をオフにして変換結果 1 文のみを安定出力でき、将来の再配布も視野に入れやすいライセンス（Apache 2.0 / MIT 等）であること。

### Phase 2：未削減ベースラインのスクリーニング計測
- **モデル未削減の基準を取るまでは Expert 削減を始めない。**
- すべての候補で同一データ（旧 AJIMEE-Bench `benchmark/AJIMEE-Bench/JWTD_v2/v1/evaluation_items.json`）・同一プロンプト・Thinking オフで比較する。
- まず先頭ひらがな **5 文** でロード可否・Thinking オフ・出力形式（余計な説明や打ち切りがないか）を確認し、問題なければ **200 文** で未削減ベースラインを計測する。
- ローカル 24 GiB で通常ロードが厳しいモデルは、精度確認に限りページング推論やクラウド GPU（EC2 等）を用いてよい。ただし、**異なる環境・実行方式の応答時間はローカル通常ロードの実測値と混ぜず、条件を明記して分離する**。

### Phase 3：有望モデルの Expert 観測・マスク検証・物理削減
- Phase 2 で未削減精度が有望と確認できたモデルに絞り、Expert 選択頻度の観測 → マスクによる劣化検証（校正データと評価データを分離）→ 重みの物理削減 → MacBook Air（24 GiB）での通常ロード・実メモリ・応答速度の最終評価へ進む。

---

## ベースモデル候補と 6-bit / 8-bit 物理削減の整理（2026-12-21 時点）

### 200 文計測済みモデル（旧 AJIMEE-Bench ひらがな 200 文）

| モデル | 規模 / Active | Expert 構造 | 実行方式 | 上限あり MinCER | 上限なし MinCER | 完全一致 | 状況・メモ |
|---|---|---|---|---:|---:|---:|---|
| **Gemma 4 6-bit 80E（削減版）** | **14.68 GB**（13.71 GiB） | **80E / top-8** | **Mac 通常ロード** | **16.59%** | **16.59%** | **54/200** | 旧 200 文トップ＆全 628 文完全一致トップ（177/628・14.67%・中央値 1.71 秒、[詳細](COMPARISON.md)）。 |
| **Gemma 4 8-bit 64E（削減版）** | **15.81 GB**（14.76 GiB） | **64E / top-8** | **Mac 通常ロード** | **17.12%** | **17.12%** | **55/200** | 未知 364 文（12.82%）＆全 628 文（14.62%・中央値 1.79 秒）トップ。ただし 6-bit 64E と 0.05pt 差。 |
| **Gemma 4 6-bit 64E（削減版）** | **12.36 GB**（11.54 GiB） | **64E / top-8** | **Mac 通常ロード** | **17.51%** | **17.51%** | **48/200** | **実用最優秀**。4-bit 比 −19.4% 軽量・最速（中央値 1.67 秒）、全 628 文で 8-bit 64E と完全互角（14.67%）。 |
| Gemma 4 26B-A4B（MLX 4bit・元） | 15.34 GB / 4B | 128E / top-8 | Mac 通常ロード | 18.28% | 18.68% | 55/200 | 未削減 4-bit 基準。4-bit 88E/80E/64E・6-bit 80E/64E/56E/48E・8-bit 64E/56E を検証済み。 |
| （参考）Gemma 4 4-bit 64E | 8.91 GB | 64E / top-8 | Mac 通常ロード | 23.30% | 23.68% | 36/200 | 4-bit 物理削減済みでも未削減の他系統 MoE を上回る。 |
| Qwen3-Next 80B-A3B（4bit） | 80B / 3B | 512E / top-10 | Mac Expert ページング | 25.22% | 68.72% | 32/200 | 127 件目で英語説明による打ち切りあり。未削減で Gemma 4 に届かず。 |
| `Qwen4-35B-A3B`（Q4_K_M） | 35B+20.5B PLE / 3B | 256E / top-8（+1共有） | EC2 A10G（GGUF） | 27.67% | 28.01% | 32/200 | 空出力・思考漏れ 0 件だが未削減で Gemma 4 64E に届かず（[ログ](phase2-ec2/qwen4-35b-a3b-q4km-hiragana200.jsonl)）。 |
| Qwen3.6 35B-A3B（4bit） | 35B / 3B | 256E / top-8 | Mac Expert ページング | 30.07% | 30.73% | 28/200 | 未削減で Gemma 4 64E（23.30%）より悪い。 |
| （参考）gpt-oss-20b | 21B / 3.6B | 32E / top-4 | 既存計測 | 51.00% | 56.26% | 6/200 | `result_ver2.4.0` 既測。日本語 IME 変換精度が低い。 |

### Phase 2 先頭 5 文スクリーニングで見送った候補（EC2 `g5.2xlarge` A10G / Thinking オフ）

| 候補モデル | 量子化 | 5 文 MinCER（上限あり） | 完全一致 | 見送り理由 |
|---|---|---:|---:|---|
| `zai-org/GLM-4.7-Flash` | Q4_K_M | 35.88% | 1/5 | ひらがな未変換残存＋3 文目で幻覚（[ログ](phase2-ec2/glm-4.7-flash-q4km-hiragana5.jsonl)）。 |
| `nvidia/NVIDIA-Nemotron-3.5-Lightning-30B-A3B` | IQ4_XS | 43.69% | 0/5 | 日本語の誤変換・幻覚が大きい（[ログ](phase2-ec2/nemotron-3.5-lightning-30b-a3b-hiragana5.jsonl)）。 |
| `llm-jp/llm-jp-4.1-32b-a3b-thinking` | Q4_K_M | 46.75% | 0/5 | 左文脈混入・誤漢字が多い（[ログ](phase2-ec2/llm-jp-4.1-32b-a3b-thinking-q4km-hiragana5.jsonl)）。 |
| `Qwen/Qwen3-30B-A3B-Instruct-2507` | Q4_K_M | 50.56% | 1/5 | 左文脈繰返し・カタカナ丸投げ（[ログ](phase2-ec2/qwen3-30b-a3b-instruct-2507-q4km-hiragana5.jsonl)）。 |
| `tokyotech-llm/Qwen3-Swallow-30B-A3B-RL-v0.2` | Q4_K_M | 100.00% | 0/5 | 解説出力・ひらがな未変換（[ログ](phase2-ec2/qwen3-swallow-30b-a3b-rl-v0.2-q4km-hiragana5.jsonl)）。 |

**Phase 2〜3 結論（無学習：剪定 × 量子化）**：
- 2026-12-20 時点で検証した 30B〜80B 級の別系統オープンウェイト MoE は、いずれも未削減のまま Gemma 4 26B-A4B（18.28%）に届かなかった（詳細：[BASE_MODEL_SELECTION.md](BASE_MODEL_SELECTION.md)）。
- Gemma 4 26B-A4B に対して **6-bit（80E / 64E / 56E / 48E）および 8-bit（64E / 56E）の物理削減**を検証した結果、**64E（50% 削減）がビット幅によらない構造上の折れ目**であり、**6-bit で 8-bit 精度のほぼ 100% に到達する**ことが判明した。
- **`JWTD_v2` 全 628 文（ひらがな）** での 3 強比較（すべて空出力 0・打ち切り 0・`swapouts=0`）は、8-bit 64E **14.62%**（14.76 GiB・中央値 1.79 秒）・6-bit 80E **14.67%**（13.71 GiB・177/628・中央値 1.71 秒）・**6-bit 64E 14.67%**（**11.54 GiB**・中央値 **1.67 秒**、対 8-bit 64E 75 勝 76 敗 477 分）。無学習では 24 GiB MacBook Air の実用最優秀を **6-bit 64E**（完全一致重視なら **6-bit 80E**）とする（詳細：[COMPARISON.md](COMPARISON.md)）。

**Phase 4 結論（剪定後 LoRA 追加学習 PoC2→PoC4 & 混合精度高速化・2026-12-30）**：
- `6-bit 64E` に対し MacBook Air M4（\$0・`mlx-lm`）で **Dataset v2**（ゼロリーク多ドメイン 11,968 件・数字/単位/英略語許容・左文脈 75.8%）× **`rank=32` × 300 steps** の **LoRA PoC3** を学習し、MoE エキスパートは 6-bit のまま LoRA 205 モジュールのみ高精度統合する **混合精度 fuse**（[fuse_gemma4_mixed.py](../fuse_gemma4_mixed.py)）を確立した。
- **`JWTD_v2` 全 628 文（ひらがな・`swapouts=0`・暴走 0 件・Emacs 6-msg 形式）**：
  - **`PoC3 8-bit g32` 混合（Emacs 推奨デフォルト：重み 11.77 GB / ロード 10.96 GiB）**：**MinCER 11.78%・完全一致 227/628（36.15%）・中央値 1.92 秒**（未知 364 文 **10.76%** / 134 一致）。無学習 Base `6-bit 64E`（11.54 GiB / 14.67% / 167 一致）より **0.58 GiB 軽く 16 GiB Mac にも収まり、2 秒切り** のまま **−2.89 pt・256 勝 133 敗（+60 一致）** を達成。
  - **`PoC3 bf16` 混合（精度極限：重み 13.21 GB / ロード 12.30 GiB）**：**MinCER 11.72%・完全一致 227/628（36.15%）・中央値 2.33 秒**（未知 364 文 **10.48%** / 137 一致、`8-bit g32` とは全 628 文で $p = 0.169$ の統計的無差別）。
- **`Sumibi-mac` PR #83 2-msg JSON ネイティブ対応（PoC4：`8-bit g32`・重み 11.77 GB / ロード 10.96 GiB）**：
  - Dataset v3（[build_ime_lora_data_mac.py](../build_ime_lora_data_mac.py)、11,992 件：`mac_first` 70% + `mac_alt` 16% + `emacs` 14%、短単語 30.2%、同音異義語 834 語群）により、無学習 Base で多発した `.alternatives` 無限反復を完全に解消（6/6 合格・0.88〜1.18 秒）しつつ `<user_dictionary>`・Markdown・英日翻訳を保持。
  - `Sumibi-mac` PR #83 `.first` JSON 形式の **`JWTD_v2` 全 628 文** で **中央値 1.03 秒（p95 2.12 秒）・厳格 JSON 625/628（99.5%）・完全一致 185/628（未知 364 文 115/364・13.18% cap）・全 628 文 15.16% cap（現代日本語非 Wiki 146 文では 6.40%・暴走 0 件）** を達成。
- さらに剪定限界の回復検証として `6-bit 48E`（10.14 GiB）と `6-bit 32E`（7.98 GiB）にも LoRA を適用し、**48E が LoRA 併用時の実用下限**（未知 364 文 15.86% → 13.71%、全 628 文 15.45% / 187 一致）と確定した（詳細：[LORA_POC.md](LORA_POC.md)）。

---

## 関連実験レポート（先行検証：Gemma 4 26B-A4B・Qwen 系）

- [比較まとめ：Gemma 4 削減版と Qwen 35B・80B（ひらがな 200 文）](COMPARISON.md)
- [Gemma 4 元モデルと 88E 版の詳細比較](LM_STUDIO_88E.md)
- [未使用 24 文で新旧候補を比較](VALIDATION_24.md) ／ [3 入力方式からの削減候補の再選定](JOINT_PROFILE_200.md) ／ [通常生成の 3 入力方式比較（各 200 件）](GENERATION_200.md)
- [同じ 200 件での段階的マスク](MASK_SWEEP_200.md) ／ [開発用 24 件での段階的マスク](MASK_SWEEP.md)
- [STEP 5 最終 364 文の評価](final/REPORT.md) ／ [STEP 6 Expert の物理削減とロード検証](PRUNED.md)

---

## 実施済み記録：Gemma 4 26B-A4B 空白なしローマ字 200 件の Expert 観測

2026-12-12、MacBook Air M4（統合メモリ 24 GiB）で[MLX 4bit 版](https://huggingface.co/mlx-community/gemma-4-26b-a4b-it-4bit/tree/0d77464eeb233a2da68ebf9d7dc4edaac7db956d)を 1 層ずつロードした。Router の射影は 8bit。Python 3.11.14、MLX 0.32.5、MLX-LM 0.32.2。この 200 件ではマスクや重みの変更は行っていない。

### 何を測ったか

[AJIMEE-Bench の固定データ](../JWTD_v2/upstream/README.md)から `source=v1` の 200 件だけを取り出した。ローマ字、周辺文脈、正解候補と並び順は[既存のローマ字 200 件](../result_ver2.4.0/gemma-4-26b-a4b-it-mlx.json)と一致する。新版の追加 428 件を含む全件評価ではない。

各文を既存の Sumibi プロンプトと先頭の正解候補に分け、正解文も入力する Teacher Forcing を使用した。正解文の各位置では、そこまでの正解を与えたときの次トークン予測を確認する。通常の変換出力や CER、IME の応答速度は測っていない。

### 結果

200 件すべてで全 30 層を計測した。所要時間は 840.638 秒（約 14 分）、最大 RSS は 1,478.05 MiB、MLX のピークは 1,090.48 MiB、スワップ書き出しの増加は 0 MiB だった。

| 対象 | トークン数 | Expert 選択回数（各層で上位 8 個） | 選択された層・Expert の組数 |
| --- | ---: | ---: | ---: |
| プロンプト | 83,270 | 19,984,800 | 3,439 |
| 正解文 | 2,695 | 646,800 | 2,990 |
| 合計（組数は重複を除く） | 85,965 | 20,631,600 | 3,489 |

全 3,840 組（30 層 × 128 個）のうち、351 組（9.14%）は未選択で、別の 304 組は選択が 1〜10 回にとどまった。正解文側だけで選択された組は 50 組あり、プロンプトだけの観測では見落とす。

前回の 5 件（新版の追加分）で未選択だった 871 組のうち、527 組は今回選択された。逆に今回未選択の 351 組のうち 7 組は前回使われた。両方で未選択の 344 組も削除できるとは限らない。マスクによる精度への影響は、候補選定に使っていない入力で別途確認する必要がある。

正解を途中まで与えた場合の次トークン予測の一致は 1,860 / 2,695（69.02%）。これは通常生成での文字正解率ではない。

### 集計ファイル

[全 3,840 組の集計 CSV](romaji200-experts.csv) は 1 行が層番号と Expert 番号の組（いずれも 0 始まり）。共有部分は数えない。

- `prompt` / `reference`：プロンプト側／正解文側での選択回数。プロンプトには指示、例文、周辺文脈も含む。
- `prompt_weight` / `reference_weight`：選択時の Router 出力の重みの累計。Expert 固有の係数を含み、精度への寄与率ではない。
- `cases`：いずれかで 1 回以上選択された文の数（0〜200）。同じ文で繰り返し選ばれても 1 件。

## 再実行

Gemma 4 26B-A4B の初期観測を再実行する場合は、[前回の事前検証](../../aidlc/spaces/default/intents/261212-moe-ime-pruning/inception/macbook-air-smoke.md)と同じ環境で、`MODEL_DIR` にモデルディレクトリを設定し、リポジトリのルートで実行する。出力はどちらも新しいファイル名を指定する。

```bash
python3 benchmark/gemma4_layer_profile.py "$MODEL_DIR" romaji200.jsonl --dataset legacy-v1
python3 benchmark/summarize_gemma4_profile.py romaji200.jsonl romaji200-experts.csv
```
