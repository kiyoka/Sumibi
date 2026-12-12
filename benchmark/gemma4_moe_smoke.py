"""Five-case JWTD_v2 routing smoke test for Gemma 4 26B MLX 4-bit on macOS."""

import argparse
from collections import Counter
import importlib.metadata
import json
import os
from pathlib import Path
import re
import subprocess
import threading
import time

import mlx.core as mx
from mlx_lm import load, stream_generate
from mlx_lm.models.gemma4_text import Router

from jwtd_v2 import load_dataset
from katakana_to_romaji_converter import KatakanaToRomajiConverter
from sumibi_typical_convert_client import conversion_messages


def system_memory():
    pressure = subprocess.check_output(['/usr/bin/memory_pressure', '-Q'], text=True)
    vm = subprocess.check_output(['/usr/bin/vm_stat'], text=True)
    page_size = int(re.search(r'page size of (\d+)', vm)[1])
    return {
        'free_percent': int(re.search(r'free percentage: (\d+)', pressure)[1]),
        'cumulative_swapout_mib': int(re.search(r'^Swapouts:\s+(\d+)', vm, re.M)[1])
        * page_size / 2**20,
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('model_dir', type=Path)
    parser.add_argument('events', type=Path, help='New JSON Lines output file')
    args = parser.parse_args()
    entries, utils = load_dataset()
    cases = [entry for entry in entries if entry['source'] == 'v2-add'][:5]
    original_router = Router.__call__
    if importlib.metadata.version('mlx-lm') != '0.32.2':
        raise RuntimeError('The mask must be checked against the installed MLX-LM Router')
    initial = system_memory()
    config = json.loads((args.model_dir / 'config.json').read_text())
    assert config['quantization']['bits'] == 4
    events = args.events.open('x', encoding='utf-8', buffering=1)
    lock = threading.Lock()

    def log(event, **data):
        line = json.dumps(dict(event=event, **data), ensure_ascii=False)
        with lock:
            print(line, file=events, flush=True)
            if event not in {'routes', 'mask', 'memory_sample'}:
                print(line, flush=True)

    limits = {'max_swapout_growth_mib': 256, 'min_free_percent': 16,
              'mask_min_free_percent': 25, 'mask_max_swapout_growth_mib': 128}
    log('start', system=initial, limits=limits, model_dir=str(args.model_dir),
        packages={name: importlib.metadata.version(name) for name in ('mlx', 'mlx-lm')})

    def memory_guard():
        low = 0
        while True:
            try:
                current = system_memory()
                growth = current['cumulative_swapout_mib'] - initial['cumulative_swapout_mib']
                low = low + 1 if current['free_percent'] < limits['min_free_percent'] else 0
                if low >= 3 or growth >= limits['max_swapout_growth_mib']:
                    log('stopped_for_memory', system=current, swapout_growth_mib=growth)
                    os._exit(75)
                log('memory_sample', system=current, swapout_growth_mib=growth)
            except (OSError, subprocess.SubprocessError, TypeError) as exc:
                log('stopped_monitor_unavailable', error=str(exc))
                os._exit(76)
            time.sleep(1)

    def memory():
        return {'active_gib': round(mx.get_active_memory() / 2**30, 3),
                'peak_gib': round(mx.get_peak_memory() / 2**30, 3),
                'cache_gib': round(mx.get_cache_memory() / 2**30, 3),
                **system_memory()}

    if initial['free_percent'] < limits['min_free_percent']:
        log('stopped_before_loading', system=initial)
        return
    threading.Thread(target=memory_guard, daemon=True).start()
    mx.set_cache_limit(512 * 2**20)
    model, tokenizer = load(args.model_dir, lazy=False, trust_remote_code=False)
    routers = [layer.router for layer in model.layers if hasattr(layer, 'router')]
    assert len(routers) == 30 and all(type(r) is Router for r in routers)
    num_experts, top_k = routers[0].config.num_experts, routers[0].config.top_k_experts
    assert (num_experts, top_k) == (128, 8)
    layer_of = {id(r): layer for layer, r in enumerate(routers)}
    log('loaded', layers=len(routers), experts=num_experts, top_k=top_k, memory=memory())
    seen = [Counter() for _ in routers]
    masks = None
    mask_arrays = None
    pending = []

    def observe(router, x):
        layer = layer_of[id(router)]
        if mask_arrays is None:
            ids, weights = original_router(router, x)
        else:
            # Preserve MLX-LM 0.32.2's top-k, softmax and Gemma-specific scaling.
            x = mx.fast.rms_norm(x, router.scale * router._root_size, router.eps)
            logits = mx.where(mask_arrays[layer], -float('inf'), router.proj(x))
            ids = mx.stop_gradient(mx.argpartition(logits, kth=-top_k, axis=-1)[..., -top_k:])
            weights = mx.softmax(mx.take_along_axis(logits, ids, axis=-1), axis=-1)
            weights = weights * router.per_expert_scale[ids]
        pending.append((layer, ids, weights))
        return ids, weights

    def drain(prompt_tokens, phase, index):
        input_remaining = [prompt_tokens] * len(routers)
        profile = [{side: (Counter(), Counter()) for side in ('prefill', 'decode')}
                   for _ in routers]
        for layer, ids, weights in pending:
            values = ids.reshape(-1, top_k).tolist()
            scores = weights.astype(mx.float32).reshape(-1, top_k).tolist()
            for selected, weights_row in zip(values, scores):
                side = 'prefill' if input_remaining[layer] > 0 else 'decode'
                input_remaining[layer] -= side == 'prefill'
                counts, mass = profile[layer][side]
                counts.update(selected)
                for expert, weight in zip(selected, weights_row):
                    mass[expert] += weight
                if phase == 'profile':
                    seen[layer].update(selected)
                elif any(expert in masks[layer] for expert in selected):
                    raise RuntimeError(f'Masked expert selected in layer {layer}')
        pending.clear()
        assert not any(input_remaining)
        per_layer = [{side: {'counts': counts, 'weight_sum': mass}
                      for side, (counts, mass) in layer.items()} for layer in profile]
        log('routes', phase=phase, index=index, layers=per_layer)

    convert = KatakanaToRomajiConverter().convert
    prompts = []
    for entry in cases:
        text = convert(entry['input'])
        messages = conversion_messages(entry.get('context_text', '') + text, text)
        prompt = tokenizer.apply_chat_template(messages, tokenize=False,
                                               add_generation_prompt=True, enable_thinking=False)
        prompts.append((entry, text, prompt))

    def run(phase):
        outputs = []
        for entry, text, prompt in prompts:
            mx.reset_peak_memory()
            started = time.monotonic()
            chunks = []
            for response in stream_generate(model, tokenizer, prompt, max_tokens=96,
                                            prefill_step_size=128):
                chunks.append(response.text)
            elapsed = time.monotonic() - started
            output = ''.join(chunks).strip()
            if phase != 'baseline':
                drain(response.prompt_tokens, phase, entry['index'])
            log('case', phase=phase, index=entry['index'], input=text, output=output,
                expected=entry['expected_output'], prompt_tokens=response.prompt_tokens,
                generated_tokens=response.generation_tokens, finish_reason=response.finish_reason,
                min_cer=utils.calculate_MinCER(entry['expected_output'], output),
                seconds=round(elapsed, 3), memory=memory())
            outputs.append(output)
        return outputs

    baseline = run('baseline')
    try:
        Router.__call__ = observe
        profiled = run('profile')
        log('profile_comparison', matching=sum(a == b for a, b in zip(baseline, profiled)),
            expert_hits=sum(map(len, seen)), expert_slots=len(routers) * num_experts,
            prefill_plus_decode_selections=sum(sum(layer.values()) for layer in seen))
        if baseline != profiled:
            log('mask_skipped', reason='profiling changed output')
            return
        current = system_memory()
        swap_growth = current['cumulative_swapout_mib'] - initial['cumulative_swapout_mib']
        if (current['free_percent'] < limits['mask_min_free_percent']
                or swap_growth >= limits['mask_max_swapout_growth_mib']):
            log('mask_skipped', reason='insufficient memory margin', system=current,
                swapout_growth_mib=swap_growth)
            return
        masks = [set(expert for expert in range(num_experts) if expert not in layer)
                 for layer in seen]
        masks = [set(sorted(layer)[:8]) for layer in masks]
        mask_method = 'up to eight unselected experts per layer'
        if not any(masks):
            # Even with full coverage, exercise the wiring with just one low-use expert.
            count, layer, expert = min((count, layer, expert)
                                       for layer, hits in enumerate(seen)
                                       for expert, count in hits.items())
            masks[layer].add(expert)
            mask_method = f'one least-used expert ({count} observed selections)'
        log('mask', method=mask_method, removed=[sorted(layer) for layer in masks],
            count=sum(map(len, masks)))
        mask_arrays = [mx.array([expert in layer for expert in range(num_experts)])
                       for layer in masks]
        masked = run('masked')
        log('mask_comparison', matching=sum(a == b for a, b in zip(baseline, masked)),
            removed=sum(map(len, masks)), memory=memory())
    finally:
        Router.__call__ = original_router


if __name__ == '__main__':
    main()
