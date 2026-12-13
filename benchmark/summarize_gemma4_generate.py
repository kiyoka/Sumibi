"""Re-score every unassisted Gemma response using the pinned AJIMEE references."""
import argparse
import hashlib
import json
from pathlib import Path
from statistics import mean

from gemma4_generate import CONDITIONS, CONVERTERS, MAX_TOKENS, PROFILE
from gemma4_mask_sweep import sweep_masks, sweep_set
from gemma4_validation import FINAL, VALIDATION, evaluation
from jwtd_v2 import DATA_HASH, REVISION, load_dataset


def paired(baseline, variant):
    """Count improvements and regressions for the same inputs, including failures."""
    pairs = list(zip(baseline, variant, strict=True))
    if any(a['index'] != b['index'] for a, b in pairs):
        raise ValueError('Unpaired case IDs')
    return dict(improved=sum(b['min_cer'] < a['min_cer'] for a, b in pairs),
                worsened=sum(b['min_cer'] > a['min_cer'] for a, b in pairs),
                tied=sum(b['min_cer'] == a['min_cer'] for a, b in pairs),
                lost_exact=sum(a['exact'] and not b['exact'] for a, b in pairs),
                gained_exact=sum(b['exact'] and not a['exact'] for a, b in pairs))


def summarize(events):
    if not events or events[-1]['event'] != 'complete':
        raise ValueError('Incomplete run')
    entries, utils = load_dataset()
    dataset = events[0].get('dataset')
    if dataset in (VALIDATION, FINAL):
        cases, masks, extra = evaluation(entries, dataset)
        if 'input_mode' not in events[0]:
            raise ValueError('Missing input mode')
    elif dataset == 'legacy-v1':
        cases = sweep_set('legacy-v1', entries)
        original = sweep_masks(PROFILE)
        masks = {k: original[k] for k in CONDITIONS}
        extra = {}
    else:
        raise ValueError('Unexpected dataset')
    settings = dict(event='start', method='greedy', dataset=dataset,
                    revision=REVISION, data_sha256=DATA_HASH, limit=len(cases), max_tokens=MAX_TOKENS,
                    **extra,
                    profile_sha256=hashlib.sha256(PROFILE.read_bytes()).hexdigest())
    if any(events[0].get(k) != v for k, v in settings.items()):
        raise ValueError('Unexpected measurement settings')
    # Original #225 logs predate input_mode and were exclusively romaji.
    mode = events[0].get('input_mode', 'romaji')
    if mode not in CONVERTERS:
        raise ValueError('Unexpected input mode')
    inputs = {str(e['index']): {mode: CONVERTERS[mode](e['input']),
                                'context': e.get('context_text', ''),
                                'references': e['expected_output']} for e in cases}
    records = [e for e in events if e['event'] in ('condition', 'case')]
    results = {}
    expected = len(cases) + 1
    if len(records) != expected * len(masks):
        raise ValueError('Unexpected number of cases')
    for i, name in enumerate(masks):
        start, *rows = records[i*expected:(i+1)*expected]
        removed = sum(map(len, masks[name].values()))
        if start['event'] != 'condition' or start['name'] != name or start['removed'] != removed:
            raise ValueError('Unexpected mask')
        outputs = []
        for entry, row in zip(cases, rows, strict=True):
            if row['condition'] != name or row['index'] != str(entry['index']):
                raise ValueError('Unexpected condition or case order')
            if ('input_mode' in events[0] or 'input_text' in row) and (
                    row.get('input_text') != inputs[row['index']][mode]):
                raise ValueError('Unexpected input text: ' + row['index'])
            text, n = row['output'], row['generated_tokens']
            refs = entry['expected_output']
            if (not 0 <= n <= MAX_TOKENS or row['truncated'] != (n == MAX_TOKENS)
                    or utils.calculate_MinCER(refs, text) != row['min_cer']
                    or utils.calculate_accuracy_at1(refs, text) != row['exact']):
                raise ValueError('Inconsistent score: ' + row['index'])
            outputs.append({k: row[k] for k in ('index', 'output', 'generated_tokens',
                                               'truncated', 'min_cer', 'exact')})
        results[name] = dict(removed=removed, n=len(rows), min_cer=mean(r['min_cer'] for r in rows),
                             exact=sum(r['exact'] for r in rows),
                             empty=sum(not r['output'] for r in rows),
                             truncated=sum(r['truncated'] for r in rows), outputs=outputs)
        if name != 'baseline':
            results[name]['vs_baseline'] = paired(results['baseline']['outputs'], outputs)
        if dataset == VALIDATION and name.startswith('joint_'):
            old, = (r for k, r in results.items() if k.startswith('low_') and r['removed'] == removed)
            results[name]['vs_romaji_mask'] = paired(old['outputs'], outputs)
    return dict(settings=events[0], elapsed_seconds=events[-1]['seconds'], inputs=inputs,
                peak_mib=events[-1]['peak_mib'],
                swapout_growth_mib=max(e['swapout_growth_mib'] for e in events if e['event'] == 'sample'),
                results=results)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('log', type=Path)
    parser.add_argument('output', type=Path)
    args = parser.parse_args()
    with args.log.open(encoding='utf-8') as stream:
        report = summarize([json.loads(line) for line in stream])
    with args.output.open('x', encoding='utf-8') as stream:
        json.dump(report, stream, indent=2, ensure_ascii=False, allow_nan=False)
        stream.write('\n')
    for name, data in report['results'].items():
        print(name, {k: v for k, v in data.items() if k != 'outputs'})


if __name__ == '__main__':
    main()
