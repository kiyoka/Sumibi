#!/usr/bin/env bash
set -euo pipefail

RUN="$HOME/work/ec2_run_model.sh"
RES="$HOME/results"
mkdir -p "$RES"

echo ">>> Qwen4-35B-A3B (Q4_K_M) hiragana 200 items"
bash "$RUN" \
  "qwen4-35b-a3b-q4km" \
  "lmstudio-community/Qwen4-35B-A3B-GGUF" \
  "$HOME/models/qwen4-35b-a3b/Qwen4-35B-A3B-Q4_K_M.gguf" \
  200 "$RES/qwen4-35b-a3b-q4km-hiragana200.jsonl" \
  -ot per_layer_token_embd=CPU --lazy-mode on --reasoning off --reasoning-effort off --reasoning-budget 0 \
  -- --reasoning-effort off --allow-reasoning-leak --runtime "llama-server b13520 CUDA (EC2 g5.2xlarge A10G)"
