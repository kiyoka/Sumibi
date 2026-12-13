"""Explore nested masks on the physical 88E checkpoint, validation only."""
import argparse
from importlib.metadata import version
import json
from pathlib import Path
from statistics import mean

from gemma4_generate import MAX_TOKENS, generate, guard, masked
from gemma4_inputs import CONVERTERS, prompt_tokens
from gemma4_joint_profile import MODES
from gemma4_prune import uniform_ids
from gemma4_validation import PROFILE, validation_set
from jwtd_v2 import DATA_HASH, load_dataset

LEVELS = (88, 80, 72, 64, 56, 48, 40, 32)


def compact_mask(count):
    if count == 88:
        return {}
    plan = {}
    for i, (base, keep) in enumerate(zip(uniform_ids(88), uniform_ids(count), strict=True)):
        if not set(keep) <= set(base):
            raise ValueError('Not a subset of 88E')
        plan[i] = [slot for slot, original in enumerate(base) if original not in keep]
    return plan


def emit(event, **fields):
    if event != 'sample':
        print(event, fields, flush=True)


def main():
    import mlx.core as mx
    from gemma4_paged import load_paged
    from gemma4_layer_profile import release

    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('model', type=Path)
    parser.add_argument('--out', type=Path, default=PROFILE.parent / 'uniform-validation24')
    args = parser.parse_args()
    if version('mlx-lm') != '0.32.2':
        raise RuntimeError('Recheck router API')
    entries, utils = load_dataset()
    cases = validation_set(entries)
    args.out.mkdir(parents=True, exist_ok=True)
    mx.set_cache_limit(128 * 2**20)
    with guard(emit):
        model, tok = load_paged(args.model, PROFILE, 36, emit, uniform88_layout=True)
        for count in LEVELS:
            plan = compact_mask(count)
            for mode in MODES:
                path = args.out / f'{count}-{mode}.json'
                settings = dict(model=args.model.name, experts=count, input_mode=mode,
                                dataset='v2-validation24', data_sha256=DATA_HASH,
                                indices=[str(e['index']) for e in cases], method='greedy',
                                batch_size=4, max_tokens=MAX_TOKENS, resident=36,
                                mlx=version('mlx'), mlx_lm=version('mlx-lm'),
                                blocked_slots={str(i): ids for i, ids in plan.items()})
                if path.exists():
                    previous = json.loads(path.read_text())
                    if previous['settings'] != settings or len(previous['cases']) != len(cases):
                        raise ValueError(f'Incompatible result: {path}')
                    continue
                emit('start', experts=count, mode=mode)
                inputs = [CONVERTERS[mode](e['input']) for e in cases]
                prompts = [prompt_tokens(tok, e.get('context_text', ''), text)
                           for e, text in zip(cases, inputs, strict=True)]
                rows = []
                with masked(model, plan, width=88):
                    outputs = generate(model, tok, prompts, 4)
                    for entry, text, (answer, size) in zip(cases, inputs, outputs, strict=True):
                        refs = entry['expected_output']
                        rows.append(dict(index=str(entry['index']), input_text=text, output=answer,
                                         generated_tokens=size, truncated=size == MAX_TOKENS,
                                         min_cer=utils.calculate_MinCER(refs, answer),
                                         exact=utils.calculate_accuracy_at1(refs, answer)))
                        if len(rows) % 4 == 0:
                            emit('progress', experts=count, mode=mode, cases=len(rows))
                release()
                summary = dict(min_cer=mean(r['min_cer'] for r in rows),
                               exact=sum(r['exact'] for r in rows),
                               truncated=sum(r['truncated'] for r in rows))
                tmp = path.with_suffix('.tmp')
                tmp.write_text(json.dumps(dict(settings=settings, summary=summary, cases=rows),
                                          ensure_ascii=False, indent=2) + '\n')
                tmp.rename(path)
                emit('complete', experts=count, mode=mode, **summary)


if __name__ == '__main__':
    main()
