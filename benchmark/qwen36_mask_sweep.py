"""Compare nested Expert masks without changing Qwen3.6 checkpoint files."""
import argparse
from contextlib import contextmanager
import fcntl
import hashlib
from importlib.metadata import version
import json
import os
from pathlib import Path
from statistics import mean
import time

import mlx.core as mx
import mlx.nn as nn
from mlx_lm import stream_generate
from mlx_lm.sample_utils import make_sampler
import numpy as np

from gemma4_generate import guard
from gemma4_inputs import CONVERTERS
from gemma4_layer_profile import memory, release
from gemma4_validation import validation_set
from jwtd_v2 import load_dataset
from qwen36_paged import load_paged
from run_qwen38_romaji import (
    DATASET_HASH, ajimee_utils, prepare, remove_reasoning_tags, render_prompt,
)


LEVELS = (256, 192, 128)
LAYERS, EXPERTS, TOP_K = 40, 256, 8
PREFILL, MAX_TOKENS = 16, 256


class MaskedGate(nn.Module):
    def __init__(self, original, allow):
        super().__init__()
        self.original = original
        self.allowed = mx.array(allow)

    def __call__(self, x):
        return mx.where(self.allowed, self.original(x), -float('inf'))


def ranked(counts):
    # Stable on ties; the lower original ID ranks first.
    return np.argsort(-counts, axis=1, kind='stable')


@contextmanager
def routing(model, counts=None, allowed=None):
    mlps = [layer.mlp for layer in model.layers]
    gates = [m.gate for m in mlps]
    try:
        for i, m in enumerate(mlps):
            if allowed is not None:
                m.gate = MaskedGate(gates[i], allowed[i])
            def observe(ids, i=i):
                if ids.shape[-1] != TOP_K:
                    raise ValueError('Unexpected top-k')
                if allowed is not None and not allowed[i, ids].all():
                    raise ValueError('Router selected a masked expert')
                if counts is not None:
                    counts[i] += np.bincount(ids.ravel(), minlength=EXPERTS)
            m.switch_mlp._observer = observe
        yield
    finally:
        for m, gate in zip(mlps, gates, strict=True):
            m.gate = gate
            m.switch_mlp._observer = None


def cases():
    legacy, _ = prepare('hiragana_input')
    # Take 24 evenly spread indices from the original 200-item corpus.
    positions = [(i*len(legacy))//24 for i in range(24)]
    profile = [dict(id=str(i+1), **legacy[i]) for i in positions]
    entries, _ = load_dataset()
    holdout = []
    # validation_set excludes legacy readings, references and duplicates.
    for e in validation_set(entries):
        text = CONVERTERS['hiragana'](e['input'])
        holdout.append(dict(id=str(e['index']), henkan_text=text,
                            surrounding_text=e.get('context_text', '') + text,
                            expect=e['expected_output']))
    return profile, holdout


def generate_one(model, tok, job):
    prompt = tok.encode(render_prompt(job, 'qwen3.5'), add_special_tokens=False)
    start = time.perf_counter()
    responses = list(stream_generate(model, tok, prompt, max_tokens=MAX_TOKENS,
                                     sampler=make_sampler(temp=0), prefill_step_size=PREFILL))
    elapsed = time.perf_counter() - start
    raw = ''.join(r.text for r in responses)
    if any(tag in raw for tag in ('<think>', '</think>', '<reasoning>')):
        raise ValueError('Unexpected thinking marker')
    answer = remove_reasoning_tags(raw)
    return dict(**job, result=answer, elapsed_sec=elapsed,
                finish_reason=responses[-1].finish_reason,
                cer=ajimee_utils.calculate_MinCER(job['expect'], answer),
                exact=ajimee_utils.calculate_accuracy_at1(job['expect'], answer))


def emit(event, **fields):
    if event != 'sample':
        print(event, fields, flush=True)


def run(root, out):
    profile, evaluation = cases()
    if len(profile) != 24 or len(evaluation) != 24:
        raise ValueError('Unexpected dataset size')
    digest = lambda x: hashlib.sha256(json.dumps(x, ensure_ascii=False, sort_keys=True)
                                     .encode('utf-8')).hexdigest()
    stages = [('profile', profile), *((n, evaluation) for n in LEVELS)]
    schedule = [(stage, job) for stage, jobs in stages for job in jobs]
    index = root / 'model.safetensors.index.json'
    metadata = dict(kind='metadata', model=root.name, mlx=version('mlx'), mlx_lm=version('mlx-lm'),
                    model_index=hashlib.sha256(index.read_bytes()).hexdigest(),
                    profile_dataset=DATASET_HASH, cases_sha256=digest(schedule),
                    levels=list(LEVELS), prefill=PREFILL, max_tokens=MAX_TOKENS, thinking=False)
    mx.set_cache_limit(128 << 20)
    with out.open('a+b') as f:
        fcntl.flock(f, fcntl.LOCK_EX | fcntl.LOCK_NB)
        f.seek(0)
        rows = []
        end = 0
        for line in f:
            if not line.endswith(b'\n'):
                break
            rows.append(json.loads(line))
            end += len(line)
        if rows and rows.pop(0) != metadata:
            raise ValueError('Cannot resume with different settings')
        if len(rows) > len(schedule):
            raise ValueError('Unexpected extra results')
        totals = np.zeros((LAYERS, EXPERTS), dtype=np.int64)
        for record, (stage, job) in zip(rows, schedule):
            if record['stage'] != stage or any(record[k] != v for k, v in job.items()):
                raise ValueError('Resume row differs from schedule')
            if stage == 'profile':
                totals += np.array(record['counts'], dtype=np.int64)
        f.truncate(end)
        def save(record):
            f.write((json.dumps(record, ensure_ascii=False)+'\n').encode('utf-8'))
            f.flush()
            os.fsync(f.fileno())
        if not end:
            save(metadata)
        todo = len(rows)
        if todo < len(schedule):
            with guard(emit):
                model, tok = load_paged(root, emit)
                if model.model_type != 'qwen3_5_moe' or len(model.layers) != LAYERS:
                    raise ValueError('Expected Qwen3.6 35B checkpoint')
                for stage, jobs in stages:
                    done = sum(r['stage'] == stage for r in rows)
                    if done == len(jobs):
                        continue
                    allow = None
                    if stage in (192, 128):
                        allow = np.zeros_like(totals, dtype=bool)
                        np.put_along_axis(allow, ranked(totals)[:, :stage], True, axis=1)
                    current = np.zeros_like(totals) if stage == 'profile' else None
                    with routing(model, counts=current, allowed=allow):
                        for i, job in enumerate(jobs[done:], done+1):
                            if current is not None:
                                current.fill(0)
                            row = dict(stage=stage, **generate_one(model, tok, job))
                            if current is not None:
                                if not (current.sum(axis=1) == current.sum(axis=1)[0]).all():
                                    raise ValueError('Different token counts across layers')
                                totals += current
                                row['counts'] = current.tolist()
                            save(row)
                            rows.append(row)
                            emit('case', stage=stage, position=i, elapsed=row['elapsed_sec'])
                            release()
                emit('memory', **memory())
        for stage in LEVELS:
            group = [r for r in rows if r['stage'] == stage]
            assert len(group) == len(evaluation)
            emit('summary', experts=stage, n=len(group),
                 mincer_percent=100*mean(r['cer'] for r in group),
                 exact=sum(r['exact'] for r in group),
                 truncated=sum(r['finish_reason'] == 'length' for r in group),
                 mean_s=mean(r['elapsed_sec'] for r in group))


if __name__ == '__main__':
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument('checkpoint', type=Path)
    p.add_argument('output', type=Path)
    args = p.parse_args()
    run(args.checkpoint, args.output)
