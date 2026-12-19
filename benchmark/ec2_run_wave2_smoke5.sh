#!/usr/bin/env bash
set -uo pipefail

source "$HOME/venv/bin/activate"
RUN="$HOME/work/ec2_run_model.sh"
RES="$HOME/results"
mkdir -p "$HOME/models" "$RES"

echo "=== Downloading Wave 2 models ==="

echo "--- [W2 1/3] GLM-4.7-Flash (Q4_K_M) ---"
hf download lmstudio-community/GLM-4.7-Flash-GGUF \
  --include "*[Qq]4_[Kk]_[Mm]*.gguf" \
  --local-dir "$HOME/models/glm-4.7-flash" || true

echo "--- [W2 2/3] Nemotron-3-Nano-30B-A3B (Q4_K_M) ---"
hf download unsloth/Nemotron-3-Nano-30B-A3B-GGUF \
  --include "*[Qq]4_[Kk]_[Mm]*.gguf" \
  --local-dir "$HOME/models/nemotron-3-nano-30b-a3b" || true

echo "--- [W2 3/3] Nemotron-3.5-Lightning-30B-A3B (IQ4_XS or Q4_K_M) ---"
hf download bartowski/NVIDIA-Nemotron-3.5-Lightning-30B-A3B-GGUF \
  --include "*IQ4_XS*.gguf" \
  --local-dir "$HOME/models/nemotron-3.5-lightning-30b-a3b" || true
if ! ls "$HOME/models/nemotron-3.5-lightning-30b-a3b"/*.gguf >/dev/null 2>&1; then
  hf download bartowski/NVIDIA-Nemotron-3.5-Lightning-30B-A3B-GGUF \
    --include "*[Qq]4_[Kk]_[Mm]*.gguf" \
    --local-dir "$HOME/models/nemotron-3.5-lightning-30b-a3b" || true
fi

echo "=== Downloaded Wave 2 files ==="
ls -lh "$HOME/models/glm-4.7-flash"/*.gguf "$HOME/models/nemotron-3-nano-30b-a3b"/*.gguf "$HOME/models/nemotron-3.5-lightning-30b-a3b"/*.gguf 2>/dev/null || true

GLM_GGUF=$(ls "$HOME/models/glm-4.7-flash"/*.gguf 2>/dev/null | head -n 1 || true)
if [ -n "$GLM_GGUF" ]; then
  echo ""
  echo ">>> [W2 1/3] GLM-4.7-Flash (smoke 5)"
  bash "$RUN" \
    "glm-4.7-flash-q4km" \
    "lmstudio-community/GLM-4.7-Flash-GGUF" \
    "$GLM_GGUF" \
    5 "$RES/glm-4.7-flash-q4km-hiragana5.jsonl" \
    --reasoning off --reasoning-budget 0 \
    -- --reasoning-effort off --allow-reasoning-leak --runtime "llama-server b13520 CUDA (EC2 g5.2xlarge A10G)" || echo "[WARN] glm-4.7-flash failed"
fi

N3_GGUF=$(ls "$HOME/models/nemotron-3-nano-30b-a3b"/*.gguf 2>/dev/null | head -n 1 || true)
if [ -n "$N3_GGUF" ]; then
  echo ""
  echo ">>> [W2 2/3] Nemotron-3-Nano-30B-A3B (smoke 5)"
  bash "$RUN" \
    "nemotron-3-nano-30b-a3b-q4km" \
    "unsloth/Nemotron-3-Nano-30B-A3B-GGUF" \
    "$N3_GGUF" \
    5 "$RES/nemotron-3-nano-30b-a3b-q4km-hiragana5.jsonl" \
    --reasoning off --reasoning-budget 0 \
    -- --reasoning-effort off --allow-reasoning-leak --runtime "llama-server b13520 CUDA (EC2 g5.2xlarge A10G)" || echo "[WARN] nemotron-3-nano failed"
fi

N35_GGUF=$(ls "$HOME/models/nemotron-3.5-lightning-30b-a3b"/*.gguf 2>/dev/null | head -n 1 || true)
if [ -n "$N35_GGUF" ]; then
  echo ""
  echo ">>> [W2 3/3] Nemotron-3.5-Lightning-30B-A3B (smoke 5)"
  bash "$RUN" \
    "nemotron-3.5-lightning-30b-a3b" \
    "bartowski/NVIDIA-Nemotron-3.5-Lightning-30B-A3B-GGUF" \
    "$N35_GGUF" \
    5 "$RES/nemotron-3.5-lightning-30b-a3b-hiragana5.jsonl" \
    --reasoning off --reasoning-budget 0 \
    -- --reasoning-effort off --allow-reasoning-leak --runtime "llama-server b13520 CUDA (EC2 g5.2xlarge A10G)" || echo "[WARN] nemotron-3.5-lightning failed"
fi

echo ""
echo "=== WAVE 2 SMOKE 5 DONE ==="
ls -lh "$RES"/*hiragana5.jsonl 2>/dev/null || true
