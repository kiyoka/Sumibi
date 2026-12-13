"""Layer-streamed teacher forcing for the MLX Gemma 4 26B-A4B 4-bit checkpoint."""
import argparse
from dataclasses import replace
import gc
import hashlib
from importlib.metadata import version
import json
import os
from pathlib import Path
import resource
import struct
import threading
import time

import mlx.core as mx
import mlx.nn as nn
from mlx_lm.models.base import create_attention_mask
from mlx_lm.models.gemma4_text import DecoderLayer, ModelArgs, logit_softcap
from mlx_lm.utils import load_tokenizer
import numpy as np

from gemma4_inputs import CONVERTERS, prompt_tokens
from gemma4_mask_sweep import sweep_set, sweep_masks
from gemma4_moe_smoke import system_memory
from jwtd_v2 import DATA_HASH, REVISION, load_dataset


class Checkpoint:
    """Read only the selected tensors. Preserve BF16 bits without a float32 copy."""
    def __init__(self, root, *, uniform88_layout=False):
        config = json.loads((root / 'config.json').read_text())
        self.expert_ids = config.get('sumibi_expert_ids')
        if uniform88_layout:
            from gemma4_prune import uniform88
            if self.expert_ids is not None:
                raise ValueError('Unexpected variable layout')
            self.expert_ids = json.loads((root / 'retained_ids.json').read_text())
            if self.expert_ids != uniform88():
                raise ValueError('Invalid 88E expert mapping')
        elif self.expert_ids is not None:
            from gemma4_prune import retained, FINAL_MASK_SHA
            if self.expert_ids != retained() or config.get('sumibi_mask_sha256') != FINAL_MASK_SHA:
                raise ValueError('Invalid compact expert mapping')
        self.args = a = ModelArgs.from_dict(config['text_config'])
        self.q = config['quantization']
        if (a.num_hidden_layers, a.num_experts, a.top_k_experts, a.num_kv_shared_layers,
                a.hidden_size_per_layer_input, a.tie_word_embeddings,
                self.q['bits'], self.q['group_size'], self.q['mode']) != (
                    30, 88 if uniform88_layout else 128, 8, 0, 0, True, 4, 64, 'affine'):
            raise ValueError('Expected the Gemma 4 26B-A4B MLX 4-bit layout')
        self.tensors = {}
        for shard in sorted(root.glob('model-*.safetensors')):
            with shard.open('rb') as stream:
                length, = struct.unpack('<Q', stream.read(8))
                if not 0 < length < 16 * 2**20:
                    raise ValueError('Invalid header length')
                header = json.loads(stream.read(length))
                size = shard.stat().st_size
                for name, spec in header.items():
                    if not name.startswith('language_model.model.'):
                        continue
                    lo, hi = spec['data_offsets']
                    if name in self.tensors or not 0 <= lo < hi <= size - length - 8:
                        raise ValueError(name)
                    self.tensors[name] = (shard, length + 8 + lo, hi - lo, spec)

    def load(self, module, path):
        prefix = 'language_model.model.' + path + '.'
        weights = []
        for key, (shard, offset, size, spec) in self.tensors.items():
            if not key.startswith(prefix):
                continue
            dtype = {'BF16': '<u2', 'U32': '<u4'}[spec['dtype']]
            with shard.open('rb') as stream:
                stream.seek(offset)
                raw = stream.read(size)
            arr = mx.array(np.frombuffer(raw, dtype=dtype).reshape(spec['shape']))
            if spec['dtype'] == 'BF16':
                arr = arr.view(mx.bfloat16)
            weights.append((key[len(prefix):], arr))
        module.load_weights(weights, strict=True)
        module.eval()
        mx.eval(module.parameters())
        return module

    def embedding(self):
        return self.load(nn.QuantizedEmbedding(self.args.vocab_size, self.args.hidden_size,
                                               group_size=64, bits=4), 'embed_tokens')

    def layer(self, idx):
        path = f'layers.{idx}'
        router = self.q[f'language_model.model.{path}.router.proj']
        if router['bits'] != 8:
            raise ValueError('Expected 8-bit router')
        args = self.args if self.expert_ids is None else replace(
            self.args, num_experts=len(self.expert_ids[idx]))
        layer = DecoderLayer(args, idx)
        nn.quantize(layer, group_size=64, bits=4, class_predicate=lambda name, mod:
                    router if name == 'router.proj' else hasattr(mod, 'to_quantized'))
        return self.load(layer, path)


def samples(root, dataset, input_mode='romaji'):
    tokenizer = load_tokenizer(root)
    convert = CONVERTERS[input_mode]
    entries, _ = load_dataset()
    rows = []
    if dataset in ('mask-dev', 'legacy-v1'):
        selected = sweep_set(dataset, entries)
    else:
        selected = [e for e in entries if e['source'] == 'v2-add'][:5]
    for entry in selected:
        text = convert(entry['input'])
        if not text or (input_mode == 'romaji' and any(c.isspace() for c in text)):
            raise ValueError(f"Invalid {input_mode} input: {entry['index']}")
        prefix = prompt_tokens(tokenizer, entry.get('context_text', ''), text)
        target = entry['expected_output'][0]
        suffix = tokenizer.encode(target, add_special_tokens=False)
        if not prefix or not suffix or tokenizer.decode(suffix) != target:
            raise ValueError(f"Tokenization failed for {entry['index']}")
        rows.append((str(entry['index']), prefix, suffix))
    return rows


def memory():
    return dict(active_mib=round(mx.get_active_memory() / 2**20, 2),
                cache_mib=round(mx.get_cache_memory() / 2**20, 2),
                peak_mib=round(mx.get_peak_memory() / 2**20, 2),
                max_rss_mib=round(resource.getrusage(resource.RUSAGE_SELF).ru_maxrss / 2**20, 2))


def release():
    mx.synchronize()
    gc.collect()
    mx.clear_cache()


def embed(checkpoint, rows):
    embedding = checkpoint.embedding()
    states = []
    for _, prefix, suffix in rows:
        x = embedding(mx.array([prefix + suffix])) * checkpoint.args.hidden_size**0.5
        mx.eval(x)
        states.append(x)
    return states


def forward(layer, x, window):
    mask = create_attention_mask(x, window_size=window if layer.layer_type == 'sliding_attention' else None)
    y = layer(x, mask=mask)[0]
    mx.eval(y)
    return y


def probe(checkpoint, rows, emit):
    states = embed(checkpoint, rows[:1])
    release()
    emit('embedded', **memory())
    layer = checkpoint.layer(0)
    emit('loaded', **memory())
    y = forward(layer, states[0], checkpoint.args.sliding_window)
    if not mx.isfinite(y).all().item():
        raise ValueError('Non-finite output')
    del layer
    release()
    emit('released', shape=y.shape, **memory())


def inspect_layer(layer, states, rows, window, excluded):
    """Observe the native router, optionally masking logits before its top-k."""
    router = layer.router
    projection = router.proj
    if excluded:
        mask = mx.array([i in excluded for i in range(128)])
        router.proj = lambda x: mx.where(mask, -float('inf'), projection(x))
    captured = []

    def observe(x):
        pair = router(x)
        captured.append(pair)
        return pair

    layer.router = observe
    routes = {}
    try:
        for i, (key, prefix, suffix) in enumerate(rows):
            states[i] = forward(layer, states[i], window)
            if len(captured) != 1:
                raise ValueError('Expected one router call per case')
            ids, weights = captured.pop()
            ids = np.array(ids).reshape(-1, 8)
            weights = np.array(weights.astype(mx.float32)).reshape(-1, 8)
            if (len(ids) != len(prefix) + len(suffix) or weights.shape != ids.shape
                    or ids.max() >= 128 or np.any(np.diff(np.sort(ids, axis=1), axis=1) == 0)
                    or not np.isfinite(weights).all() or np.isin(ids, list(excluded)).any()):
                raise ValueError('Invalid router output')
            routes[key] = {}
            for name, region in [('prompt', slice(None, len(prefix))),
                                 ('reference', slice(len(prefix), None))]:
                indices = ids[region].ravel().astype(np.int64)
                counts = np.bincount(indices, minlength=128)
                mass = np.bincount(indices, weights=weights[region].ravel(), minlength=128)
                routes[key][name] = dict(counts=counts.tolist(), weight_sum=mass.tolist())
    finally:
        layer.router = router
        router.proj = projection
    return routes


def next_token_check(checkpoint, rows, states):
    """Score only positions predicting reference tokens, not the entire prompt."""
    a = checkpoint.args
    norm = checkpoint.load(nn.RMSNorm(a.hidden_size, eps=a.rms_norm_eps), 'norm')
    embed_tokens = checkpoint.embedding()
    predictions = {}
    for (key, _, suffix), h in zip(rows, states):
        logits = embed_tokens.as_linear(norm(h[:, -len(suffix) - 1:-1]))
        if a.final_logit_softcapping is not None:
            logits = logit_softcap(a.final_logit_softcapping, logits)
        if not mx.isfinite(logits).all().item():
            raise ValueError('Invalid logits')
        predictions[key] = mx.argmax(logits, axis=-1)[0].tolist()
    return predictions


def profile(checkpoint, rows, emit, masks):
    states = embed(checkpoint, rows)
    release()
    # 200 retained hidden states alone exceed the five-case leak guard.
    # Bound allocations beyond the live states, not the states themselves.
    state_bytes = sum(x.nbytes for x in states)
    emit('embedded', states_mib=round(state_bytes / 2**20, 2), **memory())
    totals = []
    for i in range(checkpoint.args.num_hidden_layers):
        layer = checkpoint.layer(i)
        routes = inspect_layer(layer, states, rows, checkpoint.args.sliding_window, masks.get(i, []))
        del layer
        release()
        emit('routes', layer=i, cases=routes)
        hist = np.array([[case[side]['counts'] for side in ('prompt', 'reference')]
                         for case in routes.values()]).sum(axis=0)
        totals.append(hist)
        emit('layer', index=i, used=int(np.count_nonzero(hist.sum(axis=0))),
             reference_used=int(np.count_nonzero(hist[1])), **memory())
        if mx.get_active_memory() > state_bytes + 256 * 2**20:
            raise RuntimeError('Layer memory not released')
    predictions = next_token_check(checkpoint, rows, states)
    totals = np.array(totals)
    matches = {key: sum(x == y for x, y in zip(predictions[key], suffix))
               for key, _, suffix in rows}
    expected = sum(len(p) + len(s) for _, p, s in rows) * 30 * 8
    if int(totals.sum()) != expected or any(len(predictions[k]) != len(s) for k, _, s in rows):
        raise RuntimeError('Incomplete routing or next-token observations')
    emit('summary', prompt=int(np.count_nonzero(totals[:, 0])),
         reference=int(np.count_nonzero(totals[:, 1])),
         combined=int(np.count_nonzero(totals.sum(axis=1))),
         selections=int(totals.sum()), matches=matches, next_tokens=predictions)


def sweep(checkpoint, rows, emit, masks, batched=False):
    if batched:
        from gemma4_prefix import batched_states
        states = batched_states(checkpoint, rows, emit, masks, release, memory)
    else:
        states = serial_states(checkpoint, rows, emit, masks)
    emit('targets', tokens={key: s for key, _, s in rows})
    for name, plan in masks.items():
        predictions = next_token_check(checkpoint, rows, states.pop(name))
        if any(len(predictions[k]) != len(s) for k, _, s in rows):
            raise RuntimeError('Incomplete next-token observations')
        emit('predictions', condition=name, next_tokens=predictions)
        emit('score', condition=name, removed=sum(map(len, plan.values())),
             correct=sum(x == y for k, _, s in rows for x, y in zip(predictions[k], s)),
             total=sum(len(s) for _, _, s in rows))
        release()


def serial_states(checkpoint, rows, emit, masks):
    # MLX arrays are immutable: only the initial embeddings are shared.
    initial = embed(checkpoint, rows)
    states = {name: initial.copy() for name in masks}
    state_bytes = sum(x.nbytes for x in initial) * len(states)
    del initial
    release()
    emit('embedded', states_mib=round(state_bytes / 2**20, 2), **memory())
    for i in range(checkpoint.args.num_hidden_layers):
        layer = checkpoint.layer(i)
        for name, plan in masks.items():
            inspect_layer(layer, states[name], rows, checkpoint.args.sliding_window, plan.get(i, []))
        del layer
        release()
        emit('layer', index=i, **memory())
        if mx.get_active_memory() > state_bytes + 256 * 2**20:
            raise RuntimeError('Layer memory not released')
    return states


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('model_dir', type=Path)
    parser.add_argument('output', type=Path)
    parser.add_argument('--input-mode', choices=CONVERTERS, default='romaji')
    parser.add_argument('--dataset', choices=('smoke', 'legacy-v1'), default='smoke',
                        help='Five v2 additions (default), or all 200 original v1 items')
    mode = parser.add_mutually_exclusive_group()
    mode.add_argument('--probe', action='store_true')
    mode.add_argument('--mask', type=int, nargs=2, metavar=('LAYER', 'EXPERT'))
    mode.add_argument('--sweep', type=Path, metavar='ROMAJI200_CSV',
                      help='Compare masks on 24 development cases or --dataset legacy-v1')
    parser.add_argument('--batch-prefix', action='store_true',
                        help='Share the common prompt per condition and batch suffixes')
    args = parser.parse_args()
    if args.input_mode != 'romaji' and (args.sweep or args.mask or args.probe or args.dataset != 'legacy-v1'):
        parser.error('Kana modes require an unmasked --dataset legacy-v1 profile')
    masks = {}
    if args.batch_prefix and not args.sweep:
        parser.error('--batch-prefix requires --sweep')
    if args.sweep:
        if args.dataset == 'smoke':
            args.dataset = 'mask-dev'
        masks = sweep_masks(args.sweep)
    if args.mask:
        layer, expert = args.mask
        if not 0 <= layer < 30 or not 0 <= expert < 128:
            parser.error('Invalid layer or expert index')
        masks[layer] = [expert]
    if version('mlx-lm') != '0.32.2':
        raise RuntimeError('Validate the decoder layer API before changing mlx-lm')
    started = time.monotonic()
    initial = system_memory()
    lock = threading.Lock()
    stop = threading.Event()
    with args.output.open('x', encoding='utf-8') as stream:
        def emit(event, **values):
            with lock:
                line = json.dumps(dict(event=event, seconds=round(time.monotonic() - started, 3),
                                       **values), ensure_ascii=False, allow_nan=False)
                print(line, file=stream, flush=True)
                if event not in ('routes', 'sample', 'cases', 'summary', 'targets', 'predictions', 'plans'):
                    print(line, flush=True)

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

        if initial['free_percent'] < (25 if masks else 16):
            raise SystemExit('Insufficient memory margin')
        mx.set_cache_limit(128 * 2**20)
        emit('start', device=mx.device_info()['device_name'], mlx=version('mlx'),
             dataset=args.dataset, revision=REVISION, data_sha256=DATA_HASH,
             method='teacher_forcing', input_mode=args.input_mode, reference_index=0,
             mode='romaji_direct_input' if args.input_mode == 'romaji' else args.input_mode + '_input',
             mlx_lm=version('mlx-lm'), probe=args.probe, masks='sweep' if args.sweep else masks, **initial)
        if args.sweep:
            emit('plans', masks=masks, profile_sha256=hashlib.sha256(args.sweep.read_bytes()).hexdigest())
        watcher = threading.Thread(target=monitor, daemon=True)
        watcher.start()
        try:
            checkpoint = Checkpoint(args.model_dir)
            if checkpoint.expert_ids is not None:
                raise ValueError('Profiling expects original expert IDs')
            rows = samples(args.model_dir, args.dataset, args.input_mode)
            emit('cases', tokens=[(key, len(p), len(s)) for key, p, s in rows])
            if args.probe:
                probe(checkpoint, rows, emit)
            elif args.sweep:
                sweep(checkpoint, rows, emit, masks, args.batch_prefix)
            else:
                profile(checkpoint, rows, emit, masks)
        finally:
            stop.set()
            watcher.join()
        release()
        emit('complete', **system_memory(), **memory())


if __name__ == '__main__':
    main()
