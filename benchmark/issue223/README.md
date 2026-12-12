# Qwen3.5-9B・Qwen3.8-27Bの日本語変換（Issue #223）

2026-12-12に、旧AJIMEE-Bench（JWTD_v2/v1）で、9Bのローマ字（単語間空白なし）・ひらがな・カタカナを各200件計測した。**9Bではひらがなの文字誤り率が最も低かった（57.63%）が、3入力方式とも保存済みのGemma 4 26B-A4Bの精度には届かなかった。** 27Bはローマ字の先頭5件のみ計測した。

## 9BとGemmaの全200件比較：ローマ字

| モデル | 文字誤り率（CER） | 完全一致 | 応答中央値 | p95以下の平均 | 実測 |
|---|---:|---:|---:|---:|---|
| Qwen3.5-9B MLX 4bit | 85.44% | 0/200 | 5.11秒 | 5.47秒 | [JSONL](full-qwen35-9b.jsonl) |
| Gemma 4 26B-A4B（保存済み） | 42.48% | 17/200 | 4.38秒 | 4.76秒 | [JSON](../result_ver2.4.0/gemma-4-26b-a4b.json) |
| Gemma 4 26B-A4B MLX（保存済み） | 44.52% | 15/200 | 2.12秒 | 2.17秒 | [JSON](../result_ver2.4.0/gemma-4-26b-a4b-it-mlx.json) |

9Bは空出力・通信エラーともに0件。1件（93件目）が出力上限に達したが、除外せず集計に含めた。外れ値を除かない全200件の平均は6.00秒だった。

## 9BとGemmaの全200件比較：ひらがな・カタカナ

| 入力 | モデル | 文字誤り率（CER） | 完全一致 | 応答中央値 | p95以下の平均 | 実測 |
|---|---|---:|---:|---:|---:|---|
| ひらがな | Qwen3.5-9B MLX 4bit | 57.63% | 3/200 | 3.97秒 | 4.17秒 | [JSONL](full-qwen35-9b-hiragana.jsonl) |
| ひらがな | Gemma 4 26B-A4B（保存済み） | 15.61% | 54/200 | 4.98秒 | 5.60秒 | [JSON](../result_ver2.4.0/gemma-4-26b-a4b_hiragana.json) |
| ひらがな | Gemma 4 26B-A4B MLX（保存済み） | 18.28% | 55/200 | 2.12秒 | 2.21秒 | [JSON](../result_ver2.4.0/gemma-4-26b-a4b-it-mlx_hiragana.json) |
| カタカナ | Qwen3.5-9B MLX 4bit | 71.26% | 2/200 | 3.98秒 | 4.37秒 | [JSONL](full-qwen35-9b-katakana.jsonl) |
| カタカナ | Gemma 4 26B-A4B（保存済み） | 26.73% | 31/200 | 3.76秒 | 4.06秒 | [JSON](../result_ver2.4.0/gemma-4-26b-a4b_katakana.json) |
| カタカナ | Gemma 4 26B-A4B MLX（保存済み） | 27.55% | 33/200 | 2.06秒 | 2.16秒 | [JSON](../result_ver2.4.0/gemma-4-26b-a4b-it-mlx_katakana.json) |

9Bの追加400件は、空出力・通信エラー・出力上限到達がすべて0件だった。入力文字列と周辺文脈は、従来の計測スクリプトが各かな方式で送る内容と全件一致することをオフラインで確認した。

[旧200件の入力方式別グラフ](../../images/plot_errorrate_vs_inputtype_portrait.png)には、今回の実測を `qwen3.5-9b-mlx-4bit` として掲載している。既存の `qwen3.5-9b` は上書きせず、27Bは共通5件のみのため全件比較には加えていない。

## 共通の先頭5件

9Bの応答中央値は27Bの約3分の1だったが、文字誤り率は約25ポイント高かった。以下は疎通用の5件であり、27Bの全件精度を示すものではない。

| モデル | 文字誤り率（CER） | 完全一致 | 応答時間の中央値 | 実測 |
|---|---:|---:|---:|---|
| Qwen3.5-9B MLX 4bit | 83.24% | 0/5 | 6.13秒 | [JSONL](smoke-qwen35-9b.jsonl) |
| Qwen3.8-27B MLX 4bit | 58.74% | 0/5 | 19.75秒 | [JSONL](smoke-parallel1.jsonl) |
| Gemma 4 26B-A4B（保存済みの同じ先頭5件） | 40.36% | 1/5 | 5.05秒 | [元の200件](../result_ver2.4.0/gemma-4-26b-a4b.json) |

9Bでは「の依頼が来るように」が「ノラゲのように」となり、別の入力では原文にない交通事故の文章を生成した。27Bでは該当箇所が「ないがしろにするように」となった。両モデルとも思考タグ・空出力・出力上限による打ち切りは確認されなかった。

## 計測条件と再現

MacBook Air M4（24GB）、LM Studio 0.4.28+2、MLX 4bit、コンテキスト長2048、並列枠1。モデルを1つずつロードし、各モデルのウォームアップ2回は集計から除外した。27Bを並列枠4でロードした初回の途中停止分も集計に含めていない。

既存の変換器・変換指示・例文・採点方式を使用した。CERは各問の最小CERを100%で打ち切って平均した。入力・左文脈・許容正解がGemmaの記録と全200件で一致することをオフラインで検証した。モデルごとの配布テンプレート（[9B](https://huggingface.co/lmstudio-community/Qwen3.5-9B-MLX-4bit/blob/b455506/chat_template.jinja)・[27B](https://huggingface.co/lmstudio-community/Qwen3.8-27B-MLX-4bit/blob/6067b15/chat_template.jinja)）に沿って推論オフのプロンプトを組み立て、LM Studioの[ローカルCompletionsエンドポイント](https://lmstudio.ai/docs/developer/openai-compat/completions)へ逐次送信した。Gemmaは保存済みの別計測であり、テンプレート・量子化・実行設定まで統制した比較ではない。

対象のMLX 4bit版をLM Studioでロードし、ローカルサーバーを起動してからリポジトリのルートで実行する。モデル識別子やLM Studioの版、モデルリビジョンが異なる場合は実機に合わせる。出力先には既存ファイルと異なる名前を使う。

```sh
python3 benchmark/run_qwen38_romaji.py --dry-run
python3 -u benchmark/run_qwen38_romaji.py --model qwen3.5-9b-mlx --template qwen3.5 --limit 5 \
  --lm-studio-version '0.4.28+2' --revision b455506 \
  --output benchmark/issue223/smoke-qwen35-9b-rerun.jsonl
python3 -u benchmark/run_qwen38_romaji.py --model qwen3.5-9b-mlx --template qwen3.5 \
  --lm-studio-version '0.4.28+2' --revision b455506 \
  --output benchmark/issue223/full-qwen35-9b-rerun.jsonl
for mode in hiragana_input katakana_input; do
  python3 -u benchmark/run_qwen38_romaji.py --model qwen3.5-9b-mlx --template qwen3.5 --mode "$mode" \
    --lm-studio-version '0.4.28+2' --revision b455506 \
    --output "benchmark/issue223/full-qwen35-9b-${mode%_input}-rerun.jsonl" || break
done
python3 -u benchmark/run_qwen38_romaji.py --model qwen3.8-27b-mlx --limit 5 \
  --lm-studio-version '0.4.28+2' --revision 6067b15 \
  --output benchmark/issue223/smoke-qwen38-27b-rerun.jsonl
```

オフラインテスト: `python3 -m unittest discover -s benchmark -p test_run_qwen38_romaji.py`
