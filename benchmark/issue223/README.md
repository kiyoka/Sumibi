# Qwen3.5-9B・Qwen3.8-27Bのローマ字変換（Issue #223）

2026-12-12に、旧AJIMEE-Bench（JWTD_v2/v1）の先頭5件を、単語間に空白を入れない `romaji_direct_input` で計測した。**9Bの応答時間の中央値は27Bの約3分の1だったが、文字誤り率は25ポイント高かった。** いずれも同じ5件で保存済みのGemma 4 26B-A4Bより誤り率が高く、応答も遅かったため、今回は全200件の計測を見送った。先頭5件だけの結果であり、全体の精度を示すものではない。

| モデル | 文字誤り率（CER） | 完全一致 | 応答時間の中央値 | 実測 |
|---|---:|---:|---:|---|
| Qwen3.5-9B MLX 4bit | 83.24% | 0/5 | 6.13秒 | [JSONL](smoke-qwen35-9b.jsonl) |
| Qwen3.8-27B MLX 4bit | 58.74% | 0/5 | 19.75秒 | [JSONL](smoke-parallel1.jsonl) |
| Gemma 4 26B-A4B（保存済みの同じ先頭5件） | 40.36% | 1/5 | 5.05秒 | [元の200件](../result_ver2.4.0/gemma-4-26b-a4b.json) |

9Bでは「の依頼が来るように」が「ノラゲのように」となり、別の入力では原文にない交通事故の文章を生成した。27Bでは該当箇所が「ないがしろにするように」となった。両モデルとも思考タグ・空出力・出力上限による打ち切りは確認されなかった。

## 計測条件と再現

MacBook Air M4（24GB）、LM Studio 0.4.28+2、MLX 4bit、コンテキスト長2048、並列枠1。モデルを1つずつロードし、各モデルのウォームアップ2回は集計から除外した。27Bを並列枠4でロードした初回の途中停止分も集計に含めていない。

既存の変換器・変換指示・例文・採点方式を使用した。CERは各問の最小CERを100%で打ち切って平均した。入力・左文脈・許容正解がGemmaの記録と全200件で一致することをオフラインで検証し、実際の推論は先頭5件だけを実施した。モデルごとの配布テンプレート（[9B](https://huggingface.co/lmstudio-community/Qwen3.5-9B-MLX-4bit/blob/b455506/chat_template.jinja)・[27B](https://huggingface.co/lmstudio-community/Qwen3.8-27B-MLX-4bit/blob/6067b15/chat_template.jinja)）に沿って推論オフのプロンプトを組み立て、LM Studioの[ローカルCompletionsエンドポイント](https://lmstudio.ai/docs/developer/openai-compat/completions)へ逐次送信した。Gemmaは保存済みの別計測であり、テンプレート・量子化・実行設定まで統制した比較ではない。

対象のMLX 4bit版をLM Studioでロードし、ローカルサーバーを起動してからリポジトリのルートで実行する。モデル識別子やLM Studioの版、モデルリビジョンが異なる場合は実機に合わせる。出力先には既存ファイルと異なる名前を使う。

```sh
python3 benchmark/run_qwen38_romaji.py --dry-run
python3 -u benchmark/run_qwen38_romaji.py --model qwen3.5-9b-mlx --template qwen3.5 --limit 5 \
  --lm-studio-version '0.4.28+2' --revision b455506 \
  --output benchmark/issue223/smoke-qwen35-9b-rerun.jsonl
python3 -u benchmark/run_qwen38_romaji.py --model qwen3.8-27b-mlx --limit 5 \
  --lm-studio-version '0.4.28+2' --revision 6067b15 \
  --output benchmark/issue223/smoke-qwen38-27b-rerun.jsonl
```

オフラインテスト: `python3 -m unittest discover -s benchmark -p test_run_qwen38_romaji.py`
