# AI-DLC Inception — Sumibi向けMoEの軽量化

- 作業対象: [Issue #225](https://github.com/kiyoka/Sumibi/issues/225)
- 作業ブランチ: `codex/issue-225-moe-ime-inception`（開始時の `main`: `929f1da`）
- 状態: **Inception・要件確認待ち**。Constructionには進んでいない。
- 進め方: [AWS LabsのInception手順](https://awslabs.github.io/aidlc-workflows/reference/04-stages/inception/) のPoC範囲に合わせる。既存ベンチマークを調査し、要件と質問を記録する。専用CLIがないため、公式のステージと承認ゲートに沿った手動運用とする。承認済みの状態や実行ログは作らない。

## Intent

Gemma 4 26B-A4Bのエキスパートを削減したモデルが、元のモデルに近いかな漢字変換品質を保ちつつ、同じMacで少ないメモリで動くかを確かめる。Sumibiへの同梱はこのPoCの結果を見て別途判断する。

## Inceptionの成果物

- [既存ベンチマークとモデル構成の調査](inception/reverse-engineering/context.md)
- [要件・評価基準のドラフト](inception/requirements-analysis/requirements.md)
- [判断が必要な項目](inception/requirements-analysis/requirements-analysis-questions.md)
- [MacBook Airでの事前検証：全体ロードは停止、層別ロードで5件のExpert観測・マスクに成功](inception/macbook-air-smoke.md)
- [AWS EC2での事前検証手順](inception/ec2-runbook.md)

要件を確認してからConstructionへ進む。進行順の案は、①未削減モデルの基準計測 → ②ルーティングの観測とマスクで候補探索 → ③重みを実際に削除したモデルを作り、別データで検証、の3単位。各単位で継続可否を判断し、基準を満たさない結果も残す。
