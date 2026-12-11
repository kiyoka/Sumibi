# UnimeType Transliteration 2.0 のローカル評価（Issue #219）

macOS版Sumibiへの同梱候補として、0.8Bと4Bの精度・応答時間を検証した。両モデルのMLX 6-bitで、疎通6例とJWTD_v2の3入力方式各628件の計測が完了。[結果の要約と実測データ](REPORT.md)を参照。[0.8B](0.8b-environment-20261211.json)と[4B](4b-environment-20261211.json)の計測環境・重みハッシュを保存した。

## 仕様と固定条件

- 対象: [0.8B MLX](https://huggingface.co/UnimeType/Transliteration-2.0-0.8B/tree/v2.6)、[4B MLX](https://huggingface.co/UnimeType/Transliteration-2.0-4B/tree/v2.6)。両方とも同じリリースタグ `v2.6`、MLX 6-bit を先行比較する。モデル名の2.0とリリースタグv2.6は別。新しい3.0/4.x系へ勝手に置換しない。
- [公式README](https://github.com/UnimeType/transliteration/blob/901a3f580fe7a76e4e7f6dfbce62e61bf6b186dc/README.md)と[プロトコル](https://github.com/UnimeType/transliteration/blob/901a3f580fe7a76e4e7f6dfbce62e61bf6b186dc/docs/PROTOCOL.md)を確認。systemなし、compact JSONのuserメッセージ、英語＋日本語、出力natural、temperature=0。文脈は専用の `context` フィールドに左文脈だけ渡す。公式の非思考chat templateを使用する。
- コード・公式モデルはApache-2.0との表記を確認した。同梱前には実際の配布物のLICENSE、NOTICE（あれば）、上流Qwenの帰属表示・再配布条件を固定revisionで確認して同梱し、変更点を表示する。ライセンス上の可能性と、性能・容量を含む同梱判断は分ける。
- 既存JWTD_v2/v2の628件を主評価とし、旧200件との比較は `--dataset v1`（同じ固定データ内のsource=v1）で分離する。両者を同じランキングに混ぜない。固定データ・ライセンスは [JWTD_v2資料](../JWTD_v2/README.md)参照。
- 独自 `probes` は短文・文脈による橋/箸・Markdown・英単語・URL保持の6件。開発用であり代表性や未見性を主張しない。保持判定は指定文字列の完全保持のみ。汎用LLMとはプロンプトが異なる参考比較になる。

## 起動と計測

LM Studioでモデルを1つずつロードし、公式のchat templateを変更せずローカルサーバーを起動する。固定タグのファイルを取得したこと、実際の量子化・アプリ版・モデルrevisionを記録する。無条件の `trust_remote_code` は有効にしない。まず0.8B、次に同じ条件で4Bを試す。

以下の `--model` はローカルサーバーが返す実際の識別子、`--runtime` は実際のバージョンに置換する（モデル一覧は `curl --noproxy '*' http://127.0.0.1:1234/v1/models` で確認）。キーや有料APIは使わない。ポート以外の接続先は127.0.0.1固定で、プロキシ・クラウドへのフォールバック・再試行はない。

```sh
python3 benchmark/run_unimetype_local.py --model unimetype/transliteration-2.0-0.8b --revision v2.6 --quantization MLX-6bit --runtime LMStudio-実際の版 --dataset probes --output benchmark/issue219/0.8b-probes.jsonl
python3 benchmark/run_unimetype_local.py --model unimetype/transliteration-2.0-0.8b --revision v2.6 --quantization MLX-6bit --runtime LMStudio-実際の版 --dataset v2 --mode romaji --limit 1 --output benchmark/issue219/0.8b-smoke.jsonl
```

疎通後は `--limit 1` を外して628件（＋ウォームアップ2回）。4Bでも同じ条件で別ファイルに保存する。まずローマ字を計測し、その後 `--mode hiragana` / `katakana`、文脈なし `--without-context` を別ファイルで取得する。既存ファイルは上書きせず、各応答をJSONLへ保存する。途中停止した結果は完走結果と混ぜず、再実行する場合は別ファイルを使う。

## 評価と残作業

- 生出力は改変せず、MinCER（許容解中の最小・上限なし）、旧比較用の上限1 CER、Accuracy@1を区別して記録。平均・中央値・p95・最大レイテンシーと打ち切り件数も保存する。
- メモリは未計測と明示。Pythonクライアントのメモリをモデルのメモリとみなさず、推論サーバーのRSS・Metal/MLX使用量・ロード前後差を別途取得する。
- 量子化影響はまず同一MLX 6-bit比較を終えてから、同一ベースrevisionのGGUF Q4_K_M/Q8_0等を追加する。実行基盤差と量子化差を混同しない。
- 今回の計測条件では変換精度が実用水準に届かなかったため、JWTD_v2の比較表・グラフからは除外した。

オフラインテスト: `python3 -m unittest discover -s benchmark -p test_run_unimetype_local.py`
