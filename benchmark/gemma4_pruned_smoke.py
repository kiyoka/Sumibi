"""Compare the first batch of each saved validation run with compact weights."""
import argparse
from itertools import islice
import json
from pathlib import Path

from gemma4_generate import generate, guard
from gemma4_inputs import CONVERTERS, prompt_tokens
from gemma4_validation import PROFILE, FINAL_MASK_SHA


def main():
    import mlx.core as mx
    from gemma4_paged import load_paged
    from gemma4_layer_profile import memory, release

    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('model', type=Path)
    args = parser.parse_args()
    config = json.loads((args.model / 'config.json').read_text())
    if config.get('sumibi_mask_sha256') != FINAL_MASK_SHA or not config.get('sumibi_expert_ids'):
        raise ValueError('Expected the joint_1248 export')

    def emit(event, **fields):
        if event != 'sample':
            print(event, fields, flush=True)

    mx.set_cache_limit(128 * 2**20)
    mismatches = []
    with guard(emit):
        model, tokenizer = load_paged(args.model, PROFILE, 36, emit)
        for mode in CONVERTERS:
            ref = json.loads((PROFILE.parent / f'validation24-{mode}.json').read_text())
            if ref['settings']['joint_sha256'] != FINAL_MASK_SHA:
                raise ValueError('Reference mask mismatch')
            prompts = [prompt_tokens(tokenizer, x['context'], x[mode]) for x in ref['inputs'].values()]
            expected = ref['results']['joint_1248']['outputs'][:4]
            batch = list(islice(generate(model, tokenizer, prompts, 4), 4))
            for (text, n), row in zip(batch, expected, strict=True):
                match = (text, n) == (row['output'], row['generated_tokens'])
                if not match:
                    mismatches.append((mode, row['index']))
                emit(mode, index=row['index'], match=match,
                     text=text, expected=row['output'])
            release()
        emit('complete', **memory())
    if mismatches:
        raise SystemExit(f'Output mismatch: {mismatches}')


if __name__ == '__main__':
    main()
