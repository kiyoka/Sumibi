"""Validate layer-streamed teacher-forcing logs and export compact per-expert counts."""
import argparse
import csv
import json
import math
from pathlib import Path

from gemma4_inputs import CONVERTERS
from jwtd_v2 import DATA_HASH, REVISION, load_dataset


def read_profile(path, input_mode='romaji'):
    with path.open(encoding='utf-8') as stream:
        events = [json.loads(line) for line in stream]
    if not events or events[0]['event'] != 'start' or events[-1]['event'] != 'complete':
        raise ValueError('Incomplete profile: expected start and complete')
    start = events[0]
    if start['probe'] or start['masks']:
        raise ValueError('Expected an unmasked profile, not a probe or mask experiment')
    mode = 'romaji_direct_input' if input_mode == 'romaji' else input_mode + '_input'
    # Only the original romaji smoke profile predates the dataset metadata.
    if input_mode != 'romaji' and (start.get('dataset') != 'legacy-v1'
                                   or not {'method', 'reference_index', 'revision', 'data_sha256'} <= start.keys()):
        raise ValueError('Unexpected measurement settings')
    if (input_mode not in CONVERTERS or start.get('input_mode', 'romaji') != input_mode
            or start.get('method', 'teacher_forcing') != 'teacher_forcing'
            or start.get('mode', 'romaji_direct_input') != mode
            or start.get('reference_index', 0) != 0
            or start.get('data_sha256', DATA_HASH) != DATA_HASH
            or start.get('revision', REVISION) != REVISION):
        raise ValueError('Unexpected measurement settings')
    # The first five-case experiment predates the dataset flag.
    entries, _ = load_dataset()
    if start.get('dataset', 'smoke') == 'smoke':
        selected = [e for e in entries if e['source'] == 'v2-add'][:5]
    elif start['dataset'] == 'legacy-v1':
        selected = [e for e in entries if e['source'] == 'v1']
    else:
        raise ValueError('Unknown dataset')
    cases, = [event['tokens'] for event in events if event['event'] == 'cases']
    if [key for key, _, _ in cases] != [str(e['index']) for e in selected]:
        raise ValueError('Unexpected cases or order')
    layers = [e for e in events if e['event'] == 'routes']
    if [layer['layer'] for layer in layers] != list(range(30)):
        raise ValueError('Missing or repeated layer')
    summary, = [e for e in events if e['event'] == 'summary']
    for key, _, target_len in cases:
        if not (len(summary['next_tokens'][key]) == target_len
                and 0 <= summary['matches'][key] <= target_len):
            raise ValueError(f'Invalid predictions for {key}')
    return cases, layers, summary


def aggregate(path, input_mode='romaji'):
    cases, layers, summary = read_profile(path, input_mode)
    records = []
    for layer in layers:
        if set(layer['cases']) != {key for key, _, _ in cases}:
            raise ValueError('Missing or extra case in layer')
        rows = [dict(layer=layer['layer'], expert=i, prompt=0, reference=0,
                     prompt_weight=0.0, reference_weight=0.0, cases=0) for i in range(128)]
        for key, prompt_len, target_len in cases:
            seen = set()
            for side, size in [('prompt', prompt_len), ('reference', target_len)]:
                part = layer['cases'][key][side]
                counts, weights = part['counts'], part['weight_sum']
                if (len(counts) != 128 or len(weights) != 128 or sum(counts) != size * 8
                        or not all(type(n) is int and 0 <= n <= size for n in counts)
                        or not all(math.isfinite(w) for w in weights)):
                    raise ValueError(f"Invalid top-8 totals: {key}, layer {layer['layer']}, {side}")
                for i, (count, weight) in enumerate(zip(counts, weights)):
                    if count:
                        seen.add(i)
                        rows[i][side] += count
                        rows[i][side + '_weight'] += weight
            for i in seen:
                rows[i]['cases'] += 1
        records.extend(rows)
    for field in ('prompt', 'reference'):
        if sum(row[field] > 0 for row in records) != summary[field]:
            raise ValueError(f'Inconsistent coverage for {field}')
    total = sum(row['prompt'] + row['reference'] for row in records)
    if (total != summary['selections']
            or sum(row['cases'] > 0 for row in records) != summary['combined']):
        raise ValueError('Inconsistent combined summary')
    return records, summary


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('log', type=Path)
    parser.add_argument('output', type=Path, help='New CSV with one row per layer/expert pair')
    parser.add_argument('--input-mode', choices=CONVERTERS, default='romaji')
    args = parser.parse_args()
    rows, summary = aggregate(args.log, args.input_mode)
    with args.output.open('x', newline='', encoding='utf-8') as output:
        writer = csv.DictWriter(output, fieldnames=list(rows[0]), lineterminator='\n')
        writer.writeheader()
        writer.writerows(rows)
    print(json.dumps({field: summary[field] for field in
                      ('prompt', 'reference', 'combined', 'selections')}))


if __name__ == '__main__':
    main()
