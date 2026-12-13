# Gemma 4 26B-A4B：空白なしローマ字200件のExpert観測（#225）

[実験のまとめ：元モデル・88E・80E・64Eの比較と32Eまでの探索](COMPARISON.md) ／ [元モデルと88E版の詳細](LM_STUDIO_88E.md)

2026-12-12、MacBook Air M4（統合メモリ24 GiB）で[MLX 4bit版](https://huggingface.co/mlx-community/gemma-4-26b-a4b-it-4bit/tree/0d77464eeb233a2da68ebf9d7dc4edaac7db956d)を1層ずつロードした。Routerの射影は8bit。Python 3.11.14、MLX 0.32.5、MLX-LM 0.32.2。この200件ではマスクや重みの変更は行っていない。

続く実験：[未使用24文で新旧候補を比較](VALIDATION_24.md) ／ [3入力方式からの削減候補の再選定](JOINT_PROFILE_200.md) ／ [通常生成の3入力方式比較（各200件）](GENERATION_200.md) ／ [同じ200件での段階的マスク](MASK_SWEEP_200.md) ／ [開発用24件での段階的マスク](MASK_SWEEP.md)

[STEP 5 最終364文の評価](final/REPORT.md) ／ [STEP 6 Expertの物理削減とロード検証](PRUNED.md)

## 何を測ったか

[AJIMEE-Benchの固定データ](../JWTD_v2/upstream/README.md)から `source=v1` の200件だけを取り出した。ローマ字、周辺文脈、正解候補と並び順は[既存のローマ字200件](../result_ver2.4.0/gemma-4-26b-a4b-it-mlx.json)と一致する。新版の追加428件を含む全件評価ではない。

各文を既存のSumibiプロンプトと先頭の正解候補に分け、正解文も入力するTeacher Forcingを使用した。正解文の各位置では、そこまでの正解を与えたときの次トークン予測を確認する。通常の変換出力やCER、IMEの応答速度は測っていない。

## 結果

200件すべてで全30層を計測した。所要時間は840.638秒（約14分）、最大RSSは1,478.05 MiB、MLXのピークは1,090.48 MiB、スワップ書き出しの増加は0 MiBだった。

| 対象 | トークン数 | Expert選択回数（各層で上位8個） | 選択された層・Expertの組数 |
| --- | ---: | ---: | ---: |
| プロンプト | 83,270 | 19,984,800 | 3,439 |
| 正解文 | 2,695 | 646,800 | 2,990 |
| 合計（組数は重複を除く） | 85,965 | 20,631,600 | 3,489 |

全3,840組（30層 × 128個）のうち、351組（9.14%）は未選択で、別の304組は選択が1〜10回にとどまった。正解文側だけで選択された組は50組あり、プロンプトだけの観測では見落とす。

前回の5件（新版の追加分）で未選択だった871組のうち、527組は今回選択された。逆に今回未選択の351組のうち7組は前回使われた。両方で未選択の344組も削除できるとは限らない。マスクによる精度への影響は、候補選定に使っていない入力で別途確認する必要がある。

正解を途中まで与えた場合の次トークン予測の一致は1,860 / 2,695（69.02%）。これは通常生成での文字正解率ではない。

## 集計ファイル

[全3,840組の集計CSV](romaji200-experts.csv)は1行が層番号とExpert番号の組（いずれも0始まり）。共有部分は数えない。

- `prompt` / `reference`：プロンプト側／正解文側での選択回数。プロンプトには指示、例文、周辺文脈も含む。
- `prompt_weight` / `reference_weight`：選択時のRouter出力の重みの累計。Expert固有の係数を含み、精度への寄与率ではない。
- `cases`：いずれかで1回以上選択された文の数（0～200）。同じ文で繰り返し選ばれても1件。

## 再実行

[前回の事前検証](../../aidlc/spaces/default/intents/261212-moe-ime-pruning/inception/macbook-air-smoke.md)と同じ環境で、`MODEL_DIR` にモデルディレクトリを設定し、リポジトリのルートで実行する。出力はどちらも新しいファイル名を指定する。

```bash
python3 benchmark/gemma4_layer_profile.py "$MODEL_DIR" romaji200.jsonl --dataset legacy-v1
python3 benchmark/summarize_gemma4_profile.py romaji200.jsonl romaji200-experts.csv
```
