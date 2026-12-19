"""Page unmodified Qwen3.6 and Qwen3-Next routed experts from MLX 4-bit weights."""
import argparse
import fcntl
import hashlib
from importlib.metadata import version
import json
import os
from pathlib import Path
import struct
import time

import mlx.core as mx
import mlx.nn as nn
import numpy as np
from mlx_lm import stream_generate
from mlx_lm.models.qwen3_5_moe import Model, ModelArgs
from mlx_lm.models import qwen3_next
from mlx_lm.models.switch_layers import SwitchGLU
from mlx_lm.sample_utils import make_sampler
from mlx_lm.utils import load_tokenizer

from gemma4_generate import guard
from gemma4_layer_profile import memory, release
from run_qwen38_romaji import (
    DATASET_HASH, MODE_SUFFIXES, ajimee_utils, conversion_messages, prepare,
    remove_reasoning_tags, render_prompt,
)


DTYPES = {'BF16': '<u2', 'F16': '<f2', 'F32': '<f4', 'U32': '<u4'}
PROJECTIONS = ('gate_proj', 'up_proj', 'down_proj')
FIELDS = ('weight', 'scales', 'biases')


class Tensors:
    def __init__(self, root, text_prefix='language_model.'):
        self.entries = {}
        index = json.loads((root / 'model.safetensors.index.json').read_text())['weight_map']
        for name in sorted(set(index.values())):
            if Path(name).name != name:
                raise ValueError(name)
            path = root / name
            with path.open('rb') as f:
                length, = struct.unpack('<Q', f.read(8))
                if not 0 < length < 16 << 20:
                    raise ValueError(name)
                header = json.loads(f.read(length))
                available = path.stat().st_size - length - 8
            for key, spec in header.items():
                if (not key.startswith((text_prefix+'model.', text_prefix+'lm_head.'))
                        or '.mtp.' in key):
                    continue
                lo, hi = spec['data_offsets']
                size = np.prod(spec['shape'], dtype=np.int64) * np.dtype(DTYPES[spec['dtype']]).itemsize
                if (key in self.entries or index[key] != name
                        or not 0 <= lo < hi <= available or hi-lo != size):
                    raise ValueError(key)
                self.entries[key] = (path, length + 8 + lo, spec)

    def tensor(self, key):
        path, offset, spec = self.entries[key]
        return np.memmap(path, mode='r', dtype=DTYPES[spec['dtype']],
                         offset=offset, shape=tuple(spec['shape'])), spec['dtype']


def mlx_array(raw, dtype):
    arr = mx.array(raw)
    return arr.view(mx.bfloat16) if dtype == 'BF16' else arr


class PagedSwitch(nn.Module):
    def __init__(self, tensors, prefix, hidden, intermediate, count, quantization):
        super().__init__()
        self.kernel = SwitchGLU(hidden, intermediate, 1)
        parts = {}
        for p in PROJECTIONS:
            for f in FIELDS:
                key = f'{prefix}.{p}.{f}'
                data, dtype = tensors.tensor(key)
                if data.shape[0] != count:
                    raise ValueError(key)
                parts[p, f] = data, dtype
        self._parts = parts
        self._count = count
        self._observer = None
        params = dict(bits=4, group_size=64, mode='affine')
        nn.quantize(self.kernel, **params, class_predicate=lambda p, m:
                    quantization.get(f'{prefix}.{p}', params) if p in PROJECTIONS else False)
        self._placeholder = [(p, f, getattr(getattr(self.kernel, p), f))
                             for p, f in parts]

    def populate(self, ids):
        for (p, f), (data, dtype) in self._parts.items():
            setattr(getattr(self.kernel, p), f, mlx_array(np.asarray(data[ids]), dtype))

    def restore(self):
        for p, f, original in self._placeholder:
            setattr(getattr(self.kernel, p), f, original)

    def __call__(self, x, ids):
        raw = np.asarray(ids)
        if self._observer is not None:
            self._observer(raw)
        unique, inverse = np.unique(raw, return_inverse=True)
        local = mx.array(inverse.reshape(raw.shape)).astype(ids.dtype)
        try:
            self.populate(unique)
            y = self.kernel(x, local)
            mx.eval(y)
            return y
        finally:
            self.restore()

    def verify(self, hidden, top_k):
        # Compare ascending, repeated and non-contiguous slots against an
        # unpaged evaluation using all original expert rows in one layer.
        checks = []
        for tokens in (1, 9):
            x = mx.random.normal((1, tokens, hidden)).astype(mx.bfloat16)
            slots = [self._count-1, 0, 151, 36, 8, 100, 170, 5, 117, 56]
            ids = mx.array([[slots[:top_k]] * tokens])
            mx.eval(x, ids)
            try:
                self.populate(np.arange(self._count))
                expected = self.kernel(x, ids)
                mx.eval(expected)
            finally:
                self.restore()
            actual = self(x, ids)
            err = mx.abs(expected.astype(mx.float32) - actual.astype(mx.float32))
            peak = mx.max(mx.abs(expected)).item()
            maximum, average = mx.max(err).item(), mx.mean(err).item()
            exact = mx.array_equal(expected, actual).item()
            # The gather kernel may accumulate differently for the compact
            # batch. Bound this difference relative to reference output peak.
            if not (maximum <= .012 * peak and average <= .0015 * peak):
                raise ValueError(f'Unexpected rounding difference: {tokens=} {maximum=} {average=} {peak=}')
            checks.append(dict(tokens=tokens, exact=exact, max_abs=maximum,
                               mean_abs=average, reference_peak=peak))
            release()
        return checks


def load_paged(root, emit):
    config = json.loads((root / 'config.json').read_text())
    is_next = config['model_type'] == 'qwen3_next'
    if is_next:
        t = config
        text_prefix = ''
        layout = ('qwen3_next', 48, 512, 10)
        model_class, args_class = qwen3_next.Model, qwen3_next.ModelArgs
    else:
        t = config['text_config']
        text_prefix = 'language_model.'
        layout = ('qwen3_5_moe', 40, 256, 8)
        model_class, args_class = Model, ModelArgs
    q = config['quantization']
    if (version('mlx-lm'), config['model_type'], t['num_hidden_layers'], t['num_experts'],
            t['num_experts_per_tok'], q['bits'], q['group_size'], q.get('mode', 'affine')) != (
                '0.32.2', *layout, 4, 64, 'affine'):
        raise ValueError('Unverified checkpoint or MLX-LM layout')
    source = Tensors(root, text_prefix)
    model = model_class(args_class.from_dict(config))
    switches = []
    for layer in model.layers:
        layer.mlp.switch_mlp = nn.Module()
        switches.append(layer.mlp)
    entries = source.entries
    nn.quantize(model, group_size=64, bits=4, mode='affine',
                class_predicate=lambda p, m: q.get(p, True)
                if hasattr(m, 'to_quantized') and p+'.scales' in entries else False)
    weights = []
    for key, (_, _, spec) in entries.items():
        if '.switch_mlp.' in key:
            continue
        if key.endswith('conv1d.weight') and spec['shape'][-1] != 1:
            raise ValueError('Expected sanitized convolution weights')
        raw, dtype = source.tensor(key)
        arr = mlx_array(np.array(raw), dtype)
        mx.eval(arr)
        weights.append((key, arr))
    model.load_weights(weights, strict=True)
    del weights
    for i, mlp in enumerate(switches):
        prefix = f'{text_prefix}model.layers.{i}.mlp.switch_mlp'
        mlp.switch_mlp = PagedSwitch(source, prefix, t['hidden_size'], t['moe_intermediate_size'],
                                    t['num_experts'], q)
        if i in (0, 3):
            emit('expert check', layer=i,
                 checks=mlp.switch_mlp.verify(t['hidden_size'], t['num_experts_per_tok']))
    model.eval()
    release()
    emit('verified and loaded', **memory())
    return model, load_tokenizer(root, eos_token_ids=config['eos_token_id'])


def read_checkpoint(f, settings, jobs):
    records = []
    f.seek(0)
    for line in f:
        if not line.endswith(b'\n'):
            break  # The memory guard may have interrupted the last write.
        records.append(json.loads(line))
    if not records or records[0] != dict(kind='metadata', **settings):
        raise ValueError('Checkpoint settings differ')
    rows = []
    completed = False
    for record in records[1:]:
        if completed:
            raise ValueError('Unexpected data after summary')
        if record['kind'] == 'warmup':
            continue
        if record['kind'] == 'summary':
            if len(rows) != settings['limit'] or record['n'] != len(rows):
                raise ValueError('Incomplete checkpoint summary')
            completed = True
            continue
        if (record['kind'] != 'result' or record['position'] != len(rows)+1
                or len(rows) >= settings['limit']
                or any(record[k] != v for k, v in jobs[len(rows)].items())):
            raise ValueError('Checkpoint cases differ or are out of order')
        rows.append(record)
    # Use the original byte offsets, not the length of re-serialized records.
    f.seek(0)
    end = 0
    for _ in records:
        end += len(f.readline())
    if not completed:
        f.truncate(end)
    return rows, completed


def run(root, out, limit, prefill, resume=False, *, mode='hiragana_input'):
    jobs, _ = prepare(mode)
    if limit > len(jobs):
        raise ValueError('Requested cases exceed pinned dataset')
    settings = dict(model=root.name, runtime='MLX-LM expert paging', mlx=version('mlx'),
                    mlx_lm=version('mlx-lm'), thinking=False, warmups=2,
                    limit=limit, prefill=prefill, dataset_sha256=DATASET_HASH,
                    index_sha256=hashlib.sha256((root / 'model.safetensors.index.json').read_bytes()).hexdigest(),
                    input_mode=mode, experts_masked=0, max_tokens=256)
    def emit(event, **fields):
        if event != 'sample':
            print(event, fields, flush=True)
    mx.set_cache_limit(128 << 20)
    with out.open('r+b' if resume else 'x+b') as f:
        fcntl.flock(f, fcntl.LOCK_EX | fcntl.LOCK_NB)
        rows, completed = read_checkpoint(f, settings, jobs) if resume else ([], False)
        if completed:
            emit('already complete', rows=len(rows))
            return
        def save(kind, **fields):
            f.write((json.dumps(dict(kind=kind, **fields), ensure_ascii=False)+'\n').encode('utf-8'))
            f.flush()
            os.fsync(f.fileno())
        if not resume:
            save('metadata', **settings)
        with guard(emit):
            measure(root, limit, prefill, jobs, rows, save, emit)


def measure(root, limit, prefill, jobs, rows, save, emit):
    if len(rows) < limit:
        model, tok = load_paged(root, emit)
        pending = [(-1, jobs[0]), (0, jobs[0])]
        pending += list(enumerate(jobs[len(rows):limit], len(rows)+1))
        for i, job in pending:
            if model.model_type == 'qwen3_next':
                messages = conversion_messages(job['surrounding_text'], job['henkan_text'])
                prompt = tok.apply_chat_template(messages, tokenize=False, add_generation_prompt=True)
                ids = tok.encode(prompt, add_special_tokens=False)
            else:
                ids = tok.encode(render_prompt(job, 'qwen3.5'), add_special_tokens=False)
            start = time.perf_counter()
            responses = list(stream_generate(model, tok, ids, max_tokens=256,
                                             sampler=make_sampler(temp=0), prefill_step_size=prefill))
            elapsed = time.perf_counter() - start
            raw = ''.join(r.text for r in responses)
            if any(tag in raw for tag in ('<think>', '</think>', '<reasoning>')):
                raise ValueError('Unexpected thinking markers')
            answer = remove_reasoning_tags(raw)
            row = dict(position=i, **job, result=answer, elapsed_sec=elapsed,
                       finish_reason=responses[-1].finish_reason,
                       cer=ajimee_utils.calculate_MinCER(job['expect'], answer),
                       at1=ajimee_utils.calculate_accuracy_at1(job['expect'], answer))
            save('result' if i > 0 else 'warmup', **row)
            if i > 0:
                rows.append(row)
            emit('row', position=i, elapsed=elapsed, **memory())
            release()
    save('summary', n=len(rows), min_cer=sum(r['cer'] for r in rows)/len(rows),
         mean_s=sum(r['elapsed_sec'] for r in rows)/len(rows),
         exact=sum(r['at1'] for r in rows),
         truncated=sum(r['finish_reason'] == 'length' for r in rows),
         empty=sum(not r['result'] for r in rows), **memory())


if __name__ == '__main__':
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('model', type=Path)
    p.add_argument('output', type=Path)
    p.add_argument('--limit', type=int, choices=range(1, 201), default=5, metavar='1..200')
    p.add_argument('--prefill', type=int, choices=(8, 16, 32), default=16)
    p.add_argument('--resume', action='store_true')
    p.add_argument('--mode', choices=tuple(MODE_SUFFIXES), default='hiragana_input')
    a = p.parse_args()
    run(a.model, a.output, a.limit, a.prefill, a.resume, mode=a.mode)
