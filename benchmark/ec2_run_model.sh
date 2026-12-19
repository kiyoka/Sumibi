#!/usr/bin/env bash
set -euo pipefail

if [ $# -lt 6 ]; then
  echo "Usage: $0 <name> <repo> <gguf_path> <limit> <out_jsonl> <extra_server_args...> [-- <extra_bench_args...>]"
  exit 2
fi

NAME="$1"; shift
REPO="$1"; shift
GGUF="$1"; shift
LIMIT="$1"; shift
OUT="$1"; shift

SERVER_ARGS=()
BENCH_ARGS=()
MODE="server"
for arg in "$@"; do
  if [ "$arg" = "--" ]; then
    MODE="bench"
    continue
  fi
  if [ "$MODE" = "server" ]; then
    SERVER_ARGS+=("$arg")
  else
    BENCH_ARGS+=("$arg")
  fi
done

LLAMA_DIR="$HOME/work/llama-bin/llama-b13520"
PORT=8080
LOG="/tmp/llama-server-${NAME}.log"

pkill -x "llama-server" 2>/dev/null || true
sleep 1

echo "=== Starting llama-server for ${NAME} (limit=${LIMIT}) ==="
LD_LIBRARY_PATH="$LLAMA_DIR" "$LLAMA_DIR/llama-server" \
  -m "$GGUF" \
  --host 127.0.0.1 --port "$PORT" \
  -ngl 99 -c 2048 -np 1 --jinja \
  "${SERVER_ARGS[@]}" >"$LOG" 2>&1 &
SRV_PID=$!

cleanup() {
  kill "$SRV_PID" 2>/dev/null || true
  wait "$SRV_PID" 2>/dev/null || true
}
trap cleanup EXIT

for i in $(seq 1 180); do
  if ! kill -0 "$SRV_PID" 2>/dev/null; then
    echo "ERROR: llama-server exited prematurely. Tail of $LOG:"
    tail -n 40 "$LOG"
    exit 1
  fi
  if curl -sf "http://127.0.0.1:${PORT}/health" >/dev/null 2>&1; then
    echo "Server ready in ${i}s"
    break
  fi
  if [ "$i" -eq 180 ]; then
    echo "ERROR: Server startup timeout. Tail of $LOG:"
    tail -n 40 "$LOG"
    exit 1
  fi
  sleep 1
done

"$HOME/venv/bin/python3" "$HOME/work/run_phase2_bench.py" \
  --name "$NAME" \
  --repo "$REPO" \
  --gguf "$(basename "$GGUF")" \
  --port "$PORT" \
  --limit "$LIMIT" \
  --output "$OUT" \
  "${BENCH_ARGS[@]}"
