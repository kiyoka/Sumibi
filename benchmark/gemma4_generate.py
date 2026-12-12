"""Issue #225: evaluate greedy generation, never passing references to the model."""
import argparse
from contextlib import contextmanager
import hashlib
from importlib.metadata import version
import json
import os
from pathlib import Path
import threading
import time

from gemma4_mask_sweep import sweep_masks, sweep_set
from jwtd_v2 import DATA_HASH, REVISION, load_dataset
from katakana_to_hiragana_converter import KatakanaToHiraganaConverter
from katakana_to_romaji_converter import KatakanaToRomajiConverter
from sumibi_typical_convert_client import conversion_messages


PROFILE = Path(__file__).parent / 'issue225/romaji200-experts.csv'
CONDITIONS = ('baseline', 'low_100', 'low_200', 'low_400')
MAX_TOKENS = 96
CONVERTERS = {
    'romaji': KatakanaToRomajiConverter().convert,
    'hiragana': KatakanaToHiraganaConverter().convert,
    'katakana': lambda text: text,
}


def prompt_tokens(tokenizer, context, text):
    messages = conversion_messages(context + text, text)
    prompt = tokenizer.apply_chat_template(messages, tokenize=False,
                                           add_generation_prompt=True, enable_thinking=False)
    return tokenizer.encode(prompt, add_special_tokens=False)


@contextmanager
def guard(emit):
    from gemma4_moe_smoke import system_memory

    initial = system_memory()
    if initial['free_percent'] < 25:
        raise SystemExit('Insufficient memory margin')
    stop = threading.Event()

    def monitor():
        low = 0
        while not stop.is_set():
            try:
                now = system_memory()
                growth = now['cumulative_swapout_mib'] - initial['cumulative_swapout_mib']
                low = low + 1 if now['free_percent'] < 16 else 0
                emit('sample', **now, swapout_growth_mib=growth)
                if growth >= 256 or low >= 3:
                    emit('stopped_for_memory', **now, swapout_growth_mib=growth)
                    os._exit(75)
            except Exception as exc:
                emit('monitor_failed', error=str(exc))
                os._exit(76)
            stop.wait(1)

    watcher = threading.Thread(target=monitor, daemon=True)
    watcher.start()
    try:
        yield
    finally:
        stop.set()
        watcher.join()


@contextmanager
def masked(model, plan):
    import mlx.core as mx
    from mlx_lm.models.gemma4_text import Router

    routers = [layer.router for layer in model.layers]
    if len(routers) != 30 or any(type(r) is not Router or r.config.num_experts != 128
                                 or r.config.top_k_experts != 8 for r in routers):
        raise ValueError('Unexpected Gemma 4 router layout')
    original = [r.proj for r in routers]
    try:
        for i, ids in plan.items():
            blocked = mx.array([j in ids for j in range(128)])
            routers[i].proj = lambda x, p=original[i], m=blocked: mx.where(m, -float('inf'), p(x))
        yield
    finally:
        for r, p in zip(routers, original):
            r.proj = p


def generate(model, tokenizer, prompts, batch_size):
    import mlx.core as mx
    from mlx_lm.generate import batch_generate

    n = min(len(os.path.commonprefix(prompts)), min(map(len, prompts)) - 1)
    cache = model.make_cache()
    if n:
        model(mx.array([prompts[0][:n]]), cache=cache)
        mx.eval([c.state for c in cache])
    # Bound per-batch KV memory and retain only the read-only prefix between batches.
    for i in range(0, len(prompts), batch_size):
        batch = [p[n:] for p in prompts[i:i + batch_size]]
        result = batch_generate(model, tokenizer, batch, max_tokens=MAX_TOKENS,
                                prompt_caches=[cache] * len(batch) if n else None,
                                return_token_ids=True, prefill_step_size=128,
                                prefill_batch_size=min(4, batch_size), completion_batch_size=batch_size)
        if len(result.texts) != len(batch) or any(c.offset != n for c in cache):
            raise RuntimeError('Missing output or mutated common prefix')
        for text, ids in zip(result.texts, result.token_ids, strict=True):
            yield text.strip(), len(ids)
        del result
        mx.synchronize()
        mx.clear_cache()


def run(args, emit):
    import mlx.core as mx
    from gemma4_paged import load_paged
    from gemma4_layer_profile import memory, release

    if version('mlx-lm') != '0.32.2':
        raise RuntimeError('Recheck MLX-LM router and batch APIs')
    entries, utils = load_dataset()
    selected = sweep_set('legacy-v1', entries)[:args.limit]
    masks = sweep_masks(PROFILE)
    emit('start', method='greedy', model=args.model_dir.name, device=mx.device_info()['device_name'],
         mlx=version('mlx'), mlx_lm=version('mlx-lm'), dataset='legacy-v1', revision=REVISION,
         data_sha256=DATA_HASH, profile_sha256=hashlib.sha256(PROFILE.read_bytes()).hexdigest(),
         limit=args.limit, batch_size=args.batch_size, max_tokens=MAX_TOKENS,
         resident=args.resident, input_mode=args.input_mode)
    mx.set_cache_limit(128 * 2**20)
    with guard(emit):
        model, tokenizer = load_paged(args.model_dir, PROFILE, args.resident, emit)
        emit('loaded', eos=sorted(tokenizer.eos_token_ids), **memory())
        inputs = [CONVERTERS[args.input_mode](e['input']) for e in selected]
        prompts = [prompt_tokens(tokenizer, e.get('context_text', ''), text)
                   for e, text in zip(selected, inputs, strict=True)]
        for name in CONDITIONS:
            plan = masks[name]
            emit('condition', name=name, removed=sum(map(len, plan.values())))
            with masked(model, plan):
                outputs = generate(model, tokenizer, prompts, args.batch_size)
                for i, (entry, (text, size)) in enumerate(zip(selected, outputs, strict=True), 1):
                    refs = entry['expected_output']
                    emit('case', condition=name, index=str(entry['index']), input_text=inputs[i-1],
                         output=text,
                         generated_tokens=size, truncated=size == MAX_TOKENS,
                         min_cer=utils.calculate_MinCER(refs, text),
                         exact=utils.calculate_accuracy_at1(refs, text))
                    if i % 20 == 0 or i == len(selected):
                        emit('progress', condition=name, cases=i, **memory())
            release()
    emit('complete', **memory())


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('model_dir', type=Path)
    parser.add_argument('log', type=Path)
    parser.add_argument('--input-mode', choices=CONVERTERS, default='romaji')
    parser.add_argument('--limit', type=int, default=200)
    parser.add_argument('--batch-size', type=int, default=4)
    parser.add_argument('--resident', type=int, default=36, choices=range(4, 49))
    args = parser.parse_args()
    if not 1 <= args.limit <= 200 or not 1 <= args.batch_size <= 8:
        parser.error('Invalid limit or batch size')
    lock = threading.Lock()
    start = time.monotonic()
    with args.log.open('x', encoding='utf-8') as stream:
        def emit(event, **fields):
            with lock:
                line = json.dumps(dict(event=event, seconds=round(time.monotonic() - start, 3),
                                       **fields), ensure_ascii=False, allow_nan=False)
                print(line, file=stream, flush=True)
                if event not in ('case', 'sample'):
                    print(line, flush=True)
        run(args, emit)


if __name__ == '__main__':
    main()
