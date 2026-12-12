"""Shared causal prefix for layer-streamed Gemma 4 teacher forcing."""
import os

import mlx.core as mx


class Prefix:
    """Read-only per-layer KV prefix. Never append another case's tokens."""
    def __init__(self, kv):
        self.kv = kv
        self.offset = kv[0].shape[2]

    def update_and_fetch(self, keys, values):
        return tuple(mx.concatenate([mx.broadcast_to(p, (x.shape[0], *p.shape[1:])), x], axis=2)
                     for p, x in zip(self.kv, (keys, values)))


def advance(layer, states, excluded):
    router = layer.router
    projection = router.proj
    blocked = mx.array([i in excluded for i in range(128)])
    if excluded:
        router.proj = lambda x: mx.where(blocked, -float('inf'), projection(x))
    checks = []

    def observe(x):
        ids, weights = router(x)
        checks.append(mx.any(blocked[ids]) | ~mx.all(mx.isfinite(weights)))
        return ids, weights

    layer.router = observe
    try:
        states[0], kv, _ = layer(states[0], mask='causal')
        cache = Prefix(kv)
        mx.eval(states[0], kv)
        for i in range(1, len(states)):
            states[i] = layer(states[i], cache=cache, mask='causal')[0]
            mx.eval(states[i], checks[-1])
        if len(checks) != len(states) or mx.any(mx.stack(checks)).item():
            raise ValueError('Invalid batched routing')
    finally:
        layer.router = router
        router.proj = projection


def batched_states(checkpoint, rows, emit, masks, release, memory):
    common = os.path.commonprefix([p for _, p, _ in rows])
    # Always retain the last prompt token to predict the first reference token.
    n = min(len(common), min(len(p) for _, p, _ in rows) - 1)
    tails = [p[n:] + s for _, p, s in rows]
    if not n or max(map(len, tails)) + n > checkpoint.args.sliding_window:
        raise ValueError('Expected a common prefix and no sliding-window truncation')
    order = sorted(range(len(rows)), key=lambda j: len(tails[j]))
    groups = [order[i:i + 8] for i in range(0, len(order), 8)]
    embedding = checkpoint.embedding()
    scale = checkpoint.args.hidden_size**0.5
    initial = [embedding(mx.array([common[:n]])) * scale]
    for group in groups:
        # Causal attention keeps future padding invisible to all scored positions.
        width = max(len(tails[j]) for j in group)
        batch = [tails[j] + [0] * (width - len(tails[j])) for j in group]
        initial.append(embedding(mx.array(batch)) * scale)
    mx.eval(initial)
    states = {name: initial.copy() for name in masks}
    state_bytes = sum(x.nbytes for x in initial) * len(states)
    del initial, embedding
    release()
    emit('embedded', shared_tokens=n, batch_size=8, states_mib=round(state_bytes / 2**20, 2), **memory())
    for i in range(checkpoint.args.num_hidden_layers):
        layer = checkpoint.layer(i)
        for name, plan in masks.items():
            advance(layer, states[name], plan.get(i, []))
        del layer
        release()
        emit('layer', index=i, **memory())
        if mx.get_active_memory() > state_bytes + 256 * 2**20:
            raise RuntimeError('Layer memory not released')
    result = {}
    for name, batches in states.items():
        result[name] = [None] * len(rows)
        for group, batch in zip(groups, batches[1:]):
            for i, j in enumerate(group):
                result[name][j] = batch[i:i+1, :len(tails[j])]
    return result
