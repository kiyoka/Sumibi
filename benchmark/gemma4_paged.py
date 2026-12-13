"""Memory-bounded, lossless expert paging for the MLX 4-bit Gemma 4 checkpoint."""
import csv
import json

import mlx.core as mx
import mlx.nn as nn
from mlx_lm.models.gemma4_text import Model
from mlx_lm.utils import load_tokenizer
import numpy as np

from gemma4_layer_profile import Checkpoint, memory, release


class PagedExperts:
    """Retain frequent experts and append any other selected rows for one call."""

    def __init__(self, checkpoint, layer, experts, resident):
        self.experts = experts
        n = len(checkpoint.expert_ids[layer]) if checkpoint.expert_ids else 128
        self.slots = np.full(n, -1, dtype=np.int32)
        self.slots[resident] = np.arange(len(resident))
        self.pages = []
        for name in ('up_proj', 'gate_proj', 'down_proj'):
            projection = getattr(experts.switch_glu, name)
            for field in ('weight', 'scales', 'biases'):
                key = f'language_model.model.layers.{layer}.experts.switch_glu.{name}.{field}'
                path, offset, size, spec = checkpoint.tensors[key]
                original = getattr(projection, field)
                dtype = {'BF16': '<u2', 'U32': '<u4'}[spec['dtype']]
                disk = np.memmap(path, mode='r', offset=offset, dtype=dtype, shape=tuple(spec['shape']))
                if disk.shape != original.shape or disk.shape[0] != n or disk.nbytes != size:
                    raise ValueError(key)
                hot = mx.contiguous(original[mx.array(resident)])
                mx.eval(hot)
                setattr(projection, field, hot)
                self.pages.append((projection, field, hot, disk))

    def __call__(self, x, ids, weights):
        selected = np.asarray(ids)
        remap = self.slots.copy()
        missing = np.unique(selected[remap[selected] < 0])
        if len(missing):
            remap[missing] = np.arange(len(missing)) + self.pages[0][2].shape[0]
        local = mx.array(remap[selected]).astype(ids.dtype)
        if not len(missing):
            return self.experts(x, local, weights)
        try:
            for projection, field, hot, disk in self.pages:
                extra = mx.array(disk[missing]).view(hot.dtype)
                setattr(projection, field, mx.concatenate([hot, extra], axis=0))
            result = self.experts(x, local, weights)
            mx.eval(result)
            return result
        finally:
            for projection, field, hot, _ in self.pages:
                setattr(projection, field, hot)


def load_paged(root, profile, keep, emit, *, uniform88_layout=False):
    """Load full layers when keep is None, otherwise page expert rows."""
    checkpoint = Checkpoint(root, uniform88_layout=uniform88_layout)
    args = checkpoint.args
    model = Model(args)
    model.model.embed_tokens = checkpoint.embedding()
    model.model.norm = checkpoint.load(nn.RMSNorm(args.hidden_size, eps=args.rms_norm_eps), 'norm')
    with profile.open(encoding='utf-8') as stream:
        counts = np.array([int(r['prompt']) + int(r['reference'])
                           for r in csv.DictReader(stream)]).reshape(30, 128)
    for i in range(30):
        layer = checkpoint.layer(i)
        if keep is None:
            model.model.layers[i] = layer
            release()
            if (i + 1) % 5 == 0:
                emit('loading', layers=i + 1, **memory())
            continue
        freq = counts[i, checkpoint.expert_ids[i]] if checkpoint.expert_ids else counts[i]
        resident = np.argsort(-freq, kind='stable')[:keep].tolist()
        if i == 0:
            # Force both resident and nonresident rows into the same native top-8 call.
            ids = mx.array([[resident[:4] + sorted(set(range(len(freq))) - set(resident))[:4]]])
            weights = mx.full(ids.shape, 0.125, dtype=mx.bfloat16)
            x = mx.ones((1, 1, args.hidden_size), dtype=mx.bfloat16)
            expected = layer.experts(x, ids, weights)
            mx.eval(expected)
        layer.experts = PagedExperts(checkpoint, i, layer.experts, resident)
        if i == 0 and not mx.array_equal(expected, layer.experts(x, ids, weights)).item():
            raise ValueError('Paging changed expert output')
        model.model.layers[i] = layer
        release()
        if (i + 1) % 5 == 0:
            emit('loading', layers=i + 1, **memory())
    model.eval()
    eos = json.loads((root / 'config.json').read_text())['eos_token_id']
    return model, load_tokenizer(root, eos_token_ids=eos)
