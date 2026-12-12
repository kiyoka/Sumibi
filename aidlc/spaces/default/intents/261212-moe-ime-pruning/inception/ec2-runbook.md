# AWS EC2でのGemma 4 Expert計測手順 — Issue #225

2026年12月12日（JST）作成。これは調達と実験の手順書であり、EC2での実行は未検証。最初の完了条件は、未削減のGemma 4で同じ5件を変換し、層別のExpert選択を記録できること。モデル加工・本評価・配布は行わない。

[MacBook Airでの事前検証](macbook-air-smoke.md)では、MLX 4bit版のロード時にスワップ書き出しが停止基準を超えた。EC2では、公式のBF16チェックポイントをTransformers/PyTorchで読み、GPUとCPUに分けて載せる。**MacのMLX 4bit版とはランタイムも量子化も異なるため、同条件の再測定ではない。** この実験ではExpertの観測方法を確立し、変換速度は参考値として記録する。

## 1. 起動前に構成と予算を確認する

| 項目 | 初回の構成 |
|---|---|
| リージョン・購入方式 | 東京 `ap-northeast-1`、Linux On-Demand、1台 |
| インスタンス | `g6e.4xlarge`：16 vCPU、RAM 128 GiB、NVIDIA L40S 1基（GPUメモリ48 GB） |
| AMI | AWS公式の Deep Learning OSS Nvidia Driver AMI GPU PyTorch 2.11（Ubuntu 24.04、x86_64）。実際に使うAMI IDを控える |
| ディスク | 暗号化したルートEBS `gp3` 150 GiBを目安に、AMIの最低容量との大きい方。モデルはEBSに保存し、初回使い捨てなら `Delete on termination` を確認 |
| 接続 | AWS Systems Manager Session Manager、インバウンドなし。実験用タグ `Project=Sumibi-225` を付ける |

[G6eの仕様](https://aws.amazon.com/ec2/instance-types/g6e/)・[東京リージョンでの提供](https://aws.amazon.com/about-aws/whats-new/2024/11/amazon-ec2-g6e-instances-additional-regions/)・[AMIの確認方法](https://docs.aws.amazon.com/dlami/latest/devguide/aws-deep-learning-x86-gpu-pytorch-2.11-ubuntu-24-04.html)を参照する。提供リージョンでも、AZの空きとアカウントの起動枠は別。Service Quotasで [Running On-Demand G and VT instances](https://docs.aws.amazon.com/AWSEC2/latest/UserGuide/ec2-on-demand-instances.html) に既存使用分を除いて16 vCPU以上の空きがあるか確認する。足りなければ、起動前に引き上げを申請する。容量不足のエラーなら、同じリージョンの別AZで再確認する。

[AWS Pricing Calculator](https://calculator.aws/)で、東京・Linux・On-Demandの単価に、**起動からモデル取得・検証・片付けまでの稼働時間**を掛け、EBS・スナップショット・ネットワーク費用を加える。初回は「2時間でいったん判断」など、作業を切り上げる時刻を決める。AWS Budgetsは通知に遅延があり、[自動的な課金上限ではない](https://docs.aws.amazon.com/cost-management/latest/userguide/budgets-managing-costs.html)。

## 2. コンソールで起動し、GPUを確認する

1. EC2の起動画面で上記構成を選ぶ。インスタンスプロファイルには、管理者が用意したSSM用のロールを付ける（[インスタンス権限](https://docs.aws.amazon.com/systems-manager/latest/userguide/session-manager-getting-started-instance-profile.html)）。操作者にも対象インスタンスへのSession Manager権限が必要。
2. SSHや推論用ポートは開けない。SSM Agentが稼働し、SSMエンドポイントとモデル取得先へのHTTPS送信経路があることを確認する。プライベートサブネットでSSM用VPCエンドポイントを使う場合も、Hugging FaceやGitHubには別途HTTPSの外向き経路が必要。既存VPCの運用に従い、NATなどの費用も見積もる。[Session Managerの前提条件](https://docs.aws.amazon.com/systems-manager/latest/userguide/session-manager-prerequisites.html)
3. EC2 → 対象インスタンス → **接続 → セッションマネージャー**。以下はLinux上で実行する。作業用シェルは `bash`。GPUが見えない、ほかのGPUジョブが動いている、ディスクが足りない場合はモデル取得に進まない。

```bash
uname -m
nvidia-smi
free -h
df -h "$HOME"
```

## 3. 環境とモデルを固定する

DLAMIのドライバを使い、実験パッケージはホーム下の仮想環境に分離する。下記は [PyTorch公式のCUDA 12.8 wheel](https://pytorch.org/get-started/previous-versions/) と [Gemma 4対応Transformers 5.13.0](https://huggingface.co/docs/transformers/v5.13.0/model_doc/gemma4) を使う例。Ubuntuの `python3-venv` が入っていなければ、権限のある管理者が導入する。

```bash
mkdir -p "$HOME/sumibi-225/results"
cd "$HOME/sumibi-225"
python3 -m venv .venv
source .venv/bin/activate
python -m pip install 'torch==2.11.0' 'torchvision==0.26.0' \
  --index-url https://download.pytorch.org/whl/cu128
python -m pip install 'transformers==5.13.0' accelerate hf-xet openai Levenshtein
python -m pip check
python -c 'import torch; assert torch.cuda.is_available(); assert torch.cuda.is_bf16_supported(); print(torch.__version__, torch.version.cuda, torch.cuda.get_device_name(0))'
python -m pip freeze > results/pip-freeze.txt

git clone https://github.com/kiyoka/Sumibi.git
git -C Sumibi checkout --detach 929f1da
git -C Sumibi rev-parse HEAD > results/sumibi-revision.txt

export HF_HOME="$HOME/sumibi-225/hf-cache"
export SUMIBI225_MODEL='google/gemma-4-26B-A4B-it'
export SUMIBI225_REV='4d7ae4984b7db7de8f8457170b3f1a419ee76d52'
hf download "$SUMIBI225_MODEL" --revision "$SUMIBI225_REV"
```

Sumibiの固定リビジョンは既存JWTD_v2データと変換プロンプトを使うためのもの。Macの計測スクリプトはmacOS専用で、この手順からは呼ばない。モデルの[固定版の設定](https://huggingface.co/google/gemma-4-26B-A4B-it/blob/4d7ae4984b7db7de8f8457170b3f1a419ee76d52/config.json)はBF16・30層・各128 Expert・Top-8。総26BパラメータならBF16重みだけでも約52 GBなので、GPU単体にすべて載る前提にしない。

## 4. まず1件だけロード・変換を確認する

同じ作業シェルで、別セッションから `nvidia-smi` と `vmstat 1` を見ながら実行する。38 GiB / 92 GiBは [Accelerateの配置計画](https://huggingface.co/docs/accelerate/concept_guides/big_model_inference) 用で、プロセス全体の上限ではない。CUDA OOM、スワップが増え続ける、またはディスクへのモデル配置が必要になった場合は、その時点で中止する。以下は1件の起動確認で、Expert観測は含まない。

```bash
set -o pipefail
PYTHONPATH="$PWD/Sumibi/benchmark" timeout --kill-after=30s 20m \
  python -u - <<'PY' | tee results/bf16-one-case.log
import os
import torch
from transformers import AutoModelForImageTextToText, AutoProcessor
from jwtd_v2 import load_dataset
from katakana_to_romaji_converter import KatakanaToRomajiConverter
from sumibi_typical_convert_client import conversion_messages

repo, rev = os.environ['SUMIBI225_MODEL'], os.environ['SUMIBI225_REV']
fixed = dict(revision=rev, local_files_only=True, trust_remote_code=False)
processor = AutoProcessor.from_pretrained(repo, **fixed)
model = AutoModelForImageTextToText.from_pretrained(
    repo, **fixed, dtype=torch.bfloat16, device_map='auto',
    max_memory={0: '38GiB', 'cpu': '92GiB'}, attn_implementation='sdpa',
).eval()
print('device_map:', model.hf_device_map, flush=True)
if 'disk' in model.hf_device_map.values():
    raise SystemExit('Disk offload required; stop this smoke test')
device = model.get_input_embeddings().weight.device
if device.type != 'cuda':
    raise SystemExit(f'Input embeddings not on CUDA: {device}')
entries, utils = load_dataset()
entry = next(row for row in entries if row['source'] == 'v2-add')
text = KatakanaToRomajiConverter().convert(entry['input'])
messages = conversion_messages(entry.get('context_text', '') + text, text)
for message in messages:
    message['content'] = [{'type': 'text', 'text': message['content']}]
inputs = processor.apply_chat_template(
    messages, tokenize=True, return_dict=True, return_tensors='pt',
    add_generation_prompt=True, enable_thinking=False,
).to(device)
torch.cuda.reset_peak_memory_stats()
with torch.inference_mode():
    tokens = model.generate(**inputs, do_sample=False, max_new_tokens=96)
answer = processor.decode(tokens[0, inputs['input_ids'].shape[-1]:],
                          skip_special_tokens=True).strip()
print('case:', entry['index'], 'output:', answer,
      'MinCER:', utils.calculate_MinCER(entry['expected_output'], answer),
      'PyTorch peak allocated GiB:', round(torch.cuda.max_memory_allocated() / 2**30, 3))
PY
```

## 5. 1件が通ったら5件とExpert観測に進む

1. 項目 `342, 3377, 4377, 227, 2875` を、空白なしローマ字・既存の文脈付きSumibiプロンプト・thinking無効・greedy・batch 1で実行し、基準の出力を保存する。タイムアウト、打ち切り、空出力も記録する。
2. Linux用の計測アダプターは別途実装する。固定したTransformersの [Gemma 4 Router実装](https://github.com/huggingface/transformers/blob/v5.13.0/src/transformers/models/gemma4/modeling_gemma4.py) を確認し、Routerのforward hookで実際に選ばれたIDと重みを採取する。プロンプト処理と出力生成を分けて集計し、各層で観測トークン数×8の選択が得られるか確認する。最初は `torch.compile` や別の高速化ランタイムを使わず、hookなし／ありで出力が5件とも一致することを確認する。
3. 出力が一致し、メモリに余裕があれば、Top-Kの前に候補を少数だけマスクし、無効化したIDが選ばれないことを確認する。元の重みを変更しない。同じ5件を使うため、これは実装の動作確認であり、精度維持やメモリ削減の証明ではない。
4. UTCまたはJSTの日時、AMI ID、インスタンスタイプ、ドライバ、パッケージ、モデル／Sumibiのリビジョン、`hf_device_map`、対象ID、出力・MinCER、ロードと生成それぞれの時間、GPUピークとホストRAM／スワップを保存する。`nvidia-smi` の使用量とPyTorchのピーク割り当て量は定義が異なるため、別々に記録する。4bitを試す場合は別系列とし、実際のExpert重みが量子化されたかを確認してから比較する。

## 6. 結果を持ち帰って停止する

- ログ・集計・環境情報だけをMacへ持ち帰る。小さなファイルはセッションで表示できる。S3を使う場合は既存の非公開バケットの実験用プレフィックスに限定し、作業用IAMロールで転送する。アクセスキー、モデル重み、ダウンロードキャッシュは持ち帰る成果物に含めない。[S3のパブリックアクセスブロック](https://docs.aws.amazon.com/AmazonS3/latest/userguide/configuring-block-public-access-bucket.html)
- 一時中断ならEC2を **Stop** し、`stopped` を確認する。コンピュート課金は止まるが、EBSなどは残り、料金が発生し得る。Session Managerを閉じただけでは停止しない。[EC2の状態と課金](https://docs.aws.amazon.com/AWSEC2/latest/UserGuide/ec2-instance-lifecycle.html)
- 実験終了ならログの回収を確認してから **Terminate**。終了時に削除対象のEBSは復元できない。残ったEBS・スナップショット・Elastic IPなどがあれば、実験用と特定できるものだけを確認し、不要なら片付ける。[終了時のデータの扱い](https://docs.aws.amazon.com/AWSEC2/latest/UserGuide/terminating-instances.html)
