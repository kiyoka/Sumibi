#!/usr/bin/env python3
"""Mixed-precision lossless LoRA fuse for quantized Gemma 4 MLX models (#225).

Keeps non-adapted layers (including all MoE experts) untouched in their original
quantized format (e.g. 6-bit), while fusing LoRA-adapted dense layers in exact
bf16 (or optional 8-bit) so small LoRA deltas are not wiped out by 6-bit
re-quantization.
"""
import argparse
from pathlib import Path

import mlx.nn as nn
from mlx.utils import tree_unflatten
from mlx_lm.utils import load, save


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--model", required=True, help="Base quantized MLX model path")
    parser.add_argument("--adapter-path", required=True, help="Adapter directory")
    parser.add_argument("--save-path", required=True, help="Output fused model path")
    parser.add_argument(
        "--scale-override",
        type=float,
        default=None,
        help="Optional LoRA scale override before fusing",
    )
    parser.add_argument(
        "--fuse-bits",
        type=int,
        choices=(16, 8),
        default=16,
        help="Precision for LoRA-adapted layers: 16 (exact bf16, default) or 8 (8-bit affine)",
    )
    parser.add_argument(
        "--group-size",
        type=int,
        choices=(32, 64),
        default=64,
        help="Quantization group size when --fuse-bits 8 (default: 64; 32 gives higher LoRA delta fidelity)",
    )
    args = parser.parse_args()

    print(f"Loading model={args.model} with adapter={args.adapter_path}", flush=True)
    model, tokenizer, config = load(
        args.model,
        adapter_path=args.adapter_path,
        return_config=True,
    )

    fused_linears = []
    fused_names = []
    for name, mod in model.named_modules():
        if hasattr(mod, "fuse"):
            if args.scale_override is not None:
                mod.scale = args.scale_override
            lin_bf16 = mod.fuse(dequantize=True)
            if args.fuse_bits == 8:
                fused_mod = nn.QuantizedLinear.from_linear(
                    lin_bf16, group_size=args.group_size, bits=8, mode="affine"
                )
            else:
                fused_mod = lin_bf16
            fused_linears.append((name, fused_mod))
            fused_names.append(name)

    print(
        f"Fused {len(fused_linears)} LoRA modules at {args.fuse_bits}-bit "
        f"(group_size={args.group_size if args.fuse_bits == 8 else 'none'}, "
        f"scale_override={args.scale_override}); MoE experts untouched at base quantization.",
        flush=True,
    )
    if fused_linears:
        model.update_modules(tree_unflatten(fused_linears))

    for qkey in ("quantization", "quantization_config"):
        qcfg = config.get(qkey)
        if not isinstance(qcfg, dict):
            continue
        for name in fused_names:
            if args.fuse_bits == 8:
                qcfg[name] = {"group_size": args.group_size, "bits": 8}
            else:
                qcfg.pop(name, None)

    if not hasattr(model, "vision_tower"):
        config.pop("vision_config", None)

    save_path = Path(args.save_path)
    save(save_path, args.model, model, tokenizer, config, donate_model=False)
    print(f"Saved mixed-precision fused model to {save_path}", flush=True)


if __name__ == "__main__":
    main()
