#!/usr/bin/env python3
"""Train a Japanese IME LoRA adapter on pruned Gemma 4 MLX checkpoints (#225)."""
import argparse
import json
import re
import subprocess
import sys
import time
from pathlib import Path

import mlx.core as mx
import mlx.nn as nn
import mlx.optimizers as optim
from mlx.utils import tree_flatten
from mlx_lm import load
from mlx_lm.tuner.trainer import TrainingArgs, train
from mlx_lm.tuner.utils import linear_to_lora_layers

REPO_BENCH = Path(__file__).resolve().parent
sys.path.insert(0, str(REPO_BENCH))
from sumibi_typical_convert_client import conversion_messages


def strict_masked_loss(model, batch, lengths):
    """Cross-entropy strictly on completion tokens [offset, length-1], excluding <pad>."""
    inputs = batch[:, :-1]
    targets = batch[:, 1:]
    logits = model(inputs)
    steps = mx.arange(1, targets.shape[1] + 1)
    mask = mx.logical_and(steps >= lengths[:, 0:1], steps < lengths[:, 1:])
    ce = nn.losses.cross_entropy(logits, targets) * mask
    ntoks = mask.sum()
    ce = ce.astype(mx.float32).sum() / ntoks
    return ce, ntoks


def swap_pages():
    text = subprocess.check_output(["/usr/bin/vm_stat"], text=True)
    return tuple(
        int(re.search(r"^" + k + r":\s+(\d+)", text, re.M)[1])
        for k in ("Swapins", "Swapouts")
    )


class SumibiNoThinkDataset:
    """Token-for-token dataset matching LM Studio / gemma4_inputs.py (enable_thinking=False)."""

    def __init__(self, jsonl_path: Path, tokenizer):
        self.items = []
        with jsonl_path.open("r", encoding="utf-8") as f:
            for line in f:
                rec = json.loads(line)
                msgs = rec.get("messages") or conversion_messages(
                    rec["surrounding_text"], rec["henkan_text"]
                )
                prompt = tokenizer.apply_chat_template(
                    msgs,
                    tokenize=False,
                    add_generation_prompt=True,
                    enable_thinking=False,
                )
                prompt_ids = tokenizer.encode(prompt, add_special_tokens=False)
                comp_ids = tokenizer.encode(
                    rec["target"] + "<turn|>", add_special_tokens=False
                )
                self.items.append((prompt_ids + comp_ids, len(prompt_ids)))

    def __len__(self):
        return len(self.items)

    def __getitem__(self, idx: int):
        return self.items[idx]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--model", type=Path, required=True, help="Pruned Gemma 4 MLX model directory")
    parser.add_argument("--data-dir", type=Path, required=True, help="Directory with train.jsonl and valid.jsonl")
    parser.add_argument("--adapter-dir", type=Path, required=True, help="Output directory for LoRA checkpoints")
    parser.add_argument("--iters", type=int, default=150)
    parser.add_argument("--batch-size", type=int, default=4)
    parser.add_argument("--grad-accum", type=int, default=2)
    parser.add_argument("--lr", type=float, default=1e-4)
    parser.add_argument("--rank", type=int, default=16)
    parser.add_argument("--scale", type=float, default=2.0)
    parser.add_argument("--dropout", type=float, default=0.05)
    parser.add_argument("--include-router", action="store_true")
    parser.add_argument("--include-experts", action="store_true")
    parser.add_argument("--val-batches", type=int, default=15)
    parser.add_argument("--steps-per-report", type=int, default=10)
    parser.add_argument("--steps-per-eval", type=int, default=30)
    parser.add_argument("--steps-per-save", type=int, default=30)
    parser.add_argument("--max-seq-length", type=int, default=544)
    parser.add_argument(
        "--resume-adapter-file",
        type=Path,
        default=None,
        help="Optional existing adapters.safetensors checkpoint to resume LoRA weights from",
    )
    args = parser.parse_args()

    args.adapter_dir.mkdir(parents=True, exist_ok=True)
    mx.set_cache_limit(256 * 2**20)
    sw0 = swap_pages()
    t0 = time.perf_counter()

    print(f"Loading model: {args.model}", flush=True)
    model, tokenizer = load(str(args.model))
    model.freeze()

    keys = [
        "self_attn.q_proj",
        "self_attn.k_proj",
        "self_attn.v_proj",
        "self_attn.o_proj",
        "mlp.gate_proj",
        "mlp.up_proj",
        "mlp.down_proj",
    ]
    if args.include_router:
        keys.append("router.proj")
    if args.include_experts:
        keys.extend([
            "experts.switch_glu.gate_proj",
            "experts.switch_glu.up_proj",
            "experts.switch_glu.down_proj",
        ])

    lora_params = {
        "rank": args.rank,
        "scale": args.scale,
        "dropout": args.dropout,
        "keys": keys,
    }
    num_layers = len(model.layers)
    linear_to_lora_layers(model, num_layers, lora_params)

    if args.resume_adapter_file is not None:
        print(f"Resuming LoRA weights from: {args.resume_adapter_file}", flush=True)
        model.load_weights(str(args.resume_adapter_file), strict=False)

    n_trainable = sum(v.size for _, v in tree_flatten(model.trainable_parameters()))
    n_total = sum(v.size for _, v in tree_flatten(model.parameters()))
    print(
        f"Layers={num_layers} | Trainable params: {n_trainable/1e6:.2f}M / {n_total/1e6:.1f}M "
        f"({100*n_trainable/n_total:.3f}%)",
        flush=True,
    )

    adapter_cfg = {
        "fine_tune_type": "lora",
        "num_layers": num_layers,
        "lora_parameters": lora_params,
    }
    (args.adapter_dir / "adapter_config.json").write_text(
        json.dumps(adapter_cfg, indent=2) + "\n", encoding="utf-8"
    )

    print("Tokenizing train/valid datasets (enable_thinking=False)...", flush=True)
    train_set = SumibiNoThinkDataset(args.data_dir / "train.jsonl", tokenizer)
    val_set = SumibiNoThinkDataset(args.data_dir / "valid.jsonl", tokenizer)
    max_len = max(len(x[0]) for x in train_set.items)
    print(f"Train={len(train_set)}, Valid={len(val_set)}, max_seq_len={max_len}", flush=True)

    warmup_steps = min(10 if args.resume_adapter_file else 40, max(5, args.iters // 10))
    warmup = optim.linear_schedule(1e-6, args.lr, warmup_steps)
    cosine = optim.cosine_decay(args.lr, max(1, args.iters - warmup_steps), args.lr * 0.1)
    lr_schedule = optim.join_schedules([warmup, cosine], [warmup_steps])
    optimizer = optim.AdamW(learning_rate=lr_schedule, weight_decay=0.01)

    train_args = TrainingArgs(
        batch_size=args.batch_size,
        iters=args.iters,
        val_batches=args.val_batches,
        steps_per_report=args.steps_per_report,
        steps_per_eval=args.steps_per_eval,
        steps_per_save=args.steps_per_save,
        max_seq_length=min(args.max_seq_length, max_len + 16),
        adapter_file=str(args.adapter_dir / "adapters.safetensors"),
        grad_checkpoint=True,
        grad_accumulation_steps=args.grad_accum,
        clear_cache_threshold=512 * 2**20,
    )

    train(
        model=model,
        optimizer=optimizer,
        train_dataset=train_set,
        val_dataset=val_set,
        args=train_args,
        loss=strict_masked_loss,
    )

    sw1 = swap_pages()
    peak_gib = mx.get_peak_memory() / (1024**3)
    elapsed = time.perf_counter() - t0
    print(
        f"TRAINING COMPLETE in {elapsed/60:.1f} min | peak_mlx={peak_gib:.2f} GiB | "
        f"swapins+={sw1[0]-sw0[0]} swapouts+={sw1[1]-sw0[1]}",
        flush=True,
    )


if __name__ == "__main__":
    main()
