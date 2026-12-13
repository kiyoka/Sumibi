"""Single-request latency and memory of the #225 joint_1248 checkpoint."""
import argparse
from importlib.metadata import version
import json
from math import ceil
from pathlib import Path
from statistics import mean, median
from time import perf_counter

from gemma4_generate import guard, MAX_TOKENS
from gemma4_inputs import CONVERTERS, prompt_tokens
from gemma4_validation import PROFILE, FINAL_MASK_SHA


def stats(values):
    return dict(mean=round(mean(values), 3), median=round(median(values), 3),
                p95=sorted(values)[ceil(len(values)*0.95)-1])


def main():
    import mlx.core as mx
    from mlx_lm import stream_generate
    from gemma4_layer_profile import memory
    from gemma4_moe_smoke import system_memory
    from gemma4_paged import load_paged

    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('model', type=Path)
    parser.add_argument('mode', choices=('full', 'paged', 'original-paged'))
    parser.add_argument('output', type=Path)
    args = parser.parse_args()
    config = json.loads((args.model / 'config.json').read_text())
    if args.mode == 'original-paged':
        if 'sumibi_expert_ids' in config or config['text_config']['num_experts'] != 128:
            raise ValueError('Expected original checkpoint')
    elif config.get('sumibi_mask_sha256') != FINAL_MASK_SHA or not config.get('sumibi_expert_ids'):
        raise ValueError('Expected joint_1248 checkpoint')
    if args.output.exists():
        parser.error('Output exists')
    samples = []

    def emit(event, **fields):
        if event == 'sample':
            samples.append(fields)
        else:
            print(event, fields, flush=True)

    inputs = []
    for mode in CONVERTERS:
        data = json.loads((PROFILE.parent / f'validation24-{mode}.json').read_text())
        items = list(data['inputs'].items())
        if mode == 'romaji':
            key, row = items[4]
            warmup = (mode, key, row['context'], row[mode])
        for key, row in items[:4]:
            inputs.append((mode, key, row['context'], row[mode]))
    mx.set_cache_limit(128 * 2**20)
    keep = None if args.mode == 'full' else 36
    rows = []
    with guard(emit):
        start = perf_counter()
        model, tokenizer = load_paged(args.model, PROFILE, keep, emit)
        mx.synchronize()
        load_s = round(perf_counter()-start, 3)
        loaded = memory()
        emit('loaded', load_s=load_s, **loaded)
        for i, (mode, key, context, text) in enumerate([warmup, *inputs]):
            mx.synchronize()
            start = perf_counter()
            prompt = prompt_tokens(tokenizer, context, text)
            stream = stream_generate(model, tokenizer, prompt, max_tokens=MAX_TOKENS)
            first = next(stream)
            first_s = perf_counter() - start
            tokens = [first, *stream]
            output = ''.join(t.text for t in tokens).strip()
            mx.synchronize()
            elapsed = perf_counter()-start
            if not output or tokens[-1].finish_reason == 'length':
                raise ValueError(f'Empty or truncated output: {mode} {key}')
            emit(mode, index=key, seconds=round(elapsed, 3))
            if i:
                rows.append(dict(mode=mode, index=key, output=output, prompt_tokens=len(prompt),
                                 tokens=tokens[-1].generation_tokens, first_s=round(first_s, 4),
                                 seconds=round(elapsed, 4)))
        peak = memory()
        final = system_memory()
    if len(rows) != 12 or not samples:
        raise ValueError('Incomplete measurement')
    result = dict(mode=args.mode, device=mx.device_info()['device_name'], mlx=version('mlx'),
                  mlx_lm=version('mlx-lm'), mask_sha256=config.get('sumibi_mask_sha256'), resident=keep,
                  load_s=load_s, loaded=loaded, peak=peak, warmup_id=warmup[1],
                  swapout_growth_mib=final['cumulative_swapout_mib'] - samples[0]['cumulative_swapout_mib']
                  + samples[0]['swapout_growth_mib'],
                  first_s=stats([r['first_s'] for r in rows]),
                  seconds=stats([r['seconds'] for r in rows]))
    print(result)
    with args.output.open('x') as f:
        json.dump(dict(result, rows=rows), f, indent=2, ensure_ascii=False)
        f.write('\n')


if __name__ == '__main__':
    main()
