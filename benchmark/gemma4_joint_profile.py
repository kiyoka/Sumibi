"""Select three-mode Gemma 4 masks at the original per-layer removal budgets."""
import argparse
import csv
import hashlib
import json
import math
from pathlib import Path

from gemma4_mask_sweep import sweep_masks


MODES = ('romaji', 'hiragana', 'katakana')
# Pinned legacy-v1 run with the same chat template and first references.
PROMPT_TOKENS = {'romaji': 83270, 'hiragana': 83239, 'katakana': 83877}
REFERENCE_TOKENS = 2695
LIMITS = (100, 200, 400)


def load_counts(path, mode):
    """Read the pinned 200-case teacher-forced aggregates, in model order."""
    with path.open(encoding='utf-8') as stream:
        rows = list(csv.DictReader(stream))
    if [(int(r['layer']), int(r['expert'])) for r in rows] != [
            (i, j) for i in range(30) for j in range(128)]:
        raise ValueError(f'Expected 30 x 128 ordered experts in {path}')
    result = []
    for i in range(30):
        layer = []
        block = rows[128*i:128*(i+1)]
        for r in block:
            p, ref, cases = (int(r[k]) for k in ('prompt', 'reference', 'cases'))
            weight = float(r['prompt_weight']) + float(r['reference_weight'])
            if (min(p, ref, cases) < 0 or cases > min(200, p + ref)
                    or (p + ref > 0) != (cases > 0) or not math.isfinite(weight)):
                raise ValueError(f'Invalid expert observation in {path}')
            layer.append((p + ref, cases, weight))
        lengths = tuple(sum(int(r[k]) for r in block) for k in ('prompt', 'reference'))
        if lengths != (PROMPT_TOKENS[mode] * 8, REFERENCE_TOKENS * 8):
            raise ValueError(f'Unexpected {mode} token totals in {path}')
        result.append(layer)
    return result


def ranking(layers):
    """Protect an expert used heavily in even one mode, without pooling tokens."""
    totals = [sum(row[0] for row in layer) for layer in layers]

    def key(j):
        observations = [layer[j] for layer in layers]
        peak = max(row[0] / total for row, total in zip(observations, totals))
        return (peak, sum(row[1] for row in observations),
                sum(row[2] for row in observations), j)

    return sorted(range(len(layers[0])), key=key)


def select(profiles, original):
    """Preserve the old layer budgets and report usage before any masking."""
    orders = [ranking([profiles[m][i] for m in MODES]) for i in range(30)]

    def shares(plan):
        result = {}
        for mode, layers in profiles.items():
            total = sum(row[0] for layer in layers for row in layer)
            hits = sum(layers[i][j][0] for i, ids in plan.items() for j in ids)
            result[mode] = round(100 * hits / total, 6)
        return result

    candidates = {}
    for limit in LIMITS:
        before = original[f'low_{limit}']
        plan = {i: sorted(order[:len(before[i])]) for i, order in enumerate(orders)}
        restored = sum(len(set(before[i]) - set(plan[i])) for i in plan)
        removed = sum(map(len, plan.values()))
        candidates[f'joint_{removed}'] = dict(
            removed=removed, restored=restored, romaji_limit=limit,
            selection_pct=dict(original=shares(before), joint=shares(plan)), masks=plan)
    return candidates


def build(directory):
    files = {m: directory / f'{m}200-experts.csv' for m in MODES}
    profiles = {m: load_counts(path, m) for m, path in files.items()}
    original = sweep_masks(files['romaji'])
    used = {m: {(i, j) for i, layer in enumerate(profile)
                for j, row in enumerate(layer) if row[0]} for m, profile in profiles.items()}
    coverage = {m: len(ids) for m, ids in used.items()}
    coverage['any'] = len(set.union(*used.values()))
    coverage['all'] = len(set.intersection(*used.values()))
    return dict(method='max_selection_share_then_cases_weight_id', coverage=coverage,
                sha256={m: hashlib.sha256(p.read_bytes()).hexdigest() for m, p in files.items()},
                candidates=select(profiles, original))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('directory', type=Path, help='Directory with the three 200-case CSVs')
    parser.add_argument('output', type=Path, help='New JSON mask file')
    args = parser.parse_args()
    result = build(args.directory)
    with args.output.open('x', encoding='utf-8') as stream:
        json.dump(result, stream, indent=2)
        stream.write('\n')
    print(result['coverage'])
    for name, plan in result['candidates'].items():
        print(name, 'restored:', plan['restored'])


if __name__ == '__main__':
    main()
