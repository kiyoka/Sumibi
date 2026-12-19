#!/usr/bin/env bash
set -uo pipefail

RUN="$HOME/work/ec2_run_model.sh"
RES="$HOME/results"
mkdir -p "$RES"

echo "=== GPU check ==="
nvidia-smi --query-gpu=name,memory.total,memory.free,driver_version --format=csv

echo ""
echo ">>> [1/4] Qwen4-35B-A3B (smoke 5)"
bash "$RUN" \
  "qwen4-35b-a3b-q4km" \
  "lmstudio-community/Qwen4-35B-A3B-GGUF" \
  "$HOME/models/qwen4-35b-a3b/Qwen4-35B-A3B-Q4_K_M.gguf" \
  5 "$RES/qwen4-35b-a3b-q4km-hiragana5.jsonl" \
  -ot per_layer_token_embd=CPU --lazy-mode on --reasoning off --reasoning-effort off --reasoning-budget 0 \
  -- --reasoning-effort off --allow-reasoning-leak || echo "[WARN] qwen4 failed"

echo ""
echo ">>> [2/4] Qwen3-30B-A3B-Instruct-2507 (smoke 5)"
bash "$RUN" \
  "qwen3-30b-a3b-instruct-2507-q4km" \
  "bartowski/Qwen_Qwen3-30B-A3B-Instruct-2507-GGUF" \
  "$HOME/models/qwen3-30b-a3b-instruct-2507/Qwen_Qwen3-30B-A3B-Instruct-2507-Q4_K_M.gguf" \
  5 "$RES/qwen3-30b-a3b-instruct-2507-q4km-hiragana5.jsonl" \
  --reasoning off \
  -- --reasoning-effort omit --allow-reasoning-leak || echo "[WARN] qwen3-instruct failed"

echo ""
echo ">>> [3/4] Qwen3-Swallow-30B-A3B-RL-v0.2 (smoke 5)"
bash "$RUN" \
  "qwen3-swallow-30b-a3b-rl-v0.2-q4km" \
  "mmnga-o/Qwen3-Swallow-30B-A3B-RL-v0.2-gguf" \
  "$HOME/models/qwen3-swallow-30b-a3b-rl-v0.2/Qwen3-Swallow-30B-A3B-RL-v0.2-Q4_K_M.gguf" \
  5 "$RES/qwen3-swallow-30b-a3b-rl-v0.2-q4km-hiragana5.jsonl" \
  --reasoning off --reasoning-budget 0 \
  -- --reasoning-effort off --allow-reasoning-leak || echo "[WARN] qwen3-swallow failed"

echo ""
echo ">>> [4/4] llm-jp-4.1-32b-a3b-thinking (smoke 5)"
bash "$RUN" \
  "llm-jp-4.1-32b-a3b-thinking-q4km" \
  "llm-jp/llm-jp-4.1-32b-a3b-thinking-gguf" \
  "$HOME/models/llm-jp-4.1-32b-a3b-thinking/llm-jp-4.1-32b-a3b-thinking-Q4_K_M.gguf" \
  5 "$RES/llm-jp-4.1-32b-a3b-thinking-q4km-hiragana5.jsonl" \
  --reasoning off --reasoning-effort low --reasoning-budget 0 \
  -- --reasoning-effort low --allow-reasoning-leak || echo "[WARN] llm-jp-4.1 failed"

echo ""
echo "=== ALL SMOKE 5 DONE ==="
ls -lh "$RES"/*hiragana5.jsonl 2>/dev/null || true
