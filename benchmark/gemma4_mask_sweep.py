"""Plan and validate the Gemma 4 teacher-forced mask experiment without Metal."""
import argparse
import csv
import hashlib
import json
from pathlib import Path

import numpy as np

from jwtd_v2 import DATA_HASH, REVISION, load_dataset
from katakana_to_romaji_converter import KatakanaToRomajiConverter


def development_set(entries, convert):
    """Fixed development split, disjoint from calibration and the five-case smoke."""
    additions = [e for e in entries if e['source'] == 'v2-add']
    used = [e for e in entries if e['source'] == 'v1'] + additions[:5]
    inputs = {convert(e['input']) for e in used}
    targets = {s for e in used for s in e['expected_output']}
    selected = []
    for e in sorted(additions[5:], key=lambda e: hashlib.sha256(str(e['index']).encode()).digest()):
        text = convert(e['input'])
        if text in inputs or targets.intersection(e['expected_output']) or any(c.isspace() for c in text):
            continue
        inputs.add(text)
        targets.update(e['expected_output'])
        selected.append(e)
        if len(selected) == 24:
            return selected
    raise ValueError('Not enough distinct development examples')


def sweep_masks(path):
    """Nested masks; the random control matches each layer's removed count."""
    with path.open(encoding='utf-8') as stream:
        rows = list(csv.DictReader(stream))
    if [(int(r['layer']), int(r['expert'])) for r in rows] != list(np.ndindex(30, 128)):
        raise ValueError('Expected all 30 x 128 experts in order')
    counts = np.array([int(r['prompt']) + int(r['reference']) for r in rows]).reshape(30, 128)
    if counts.min() < 0 or counts.sum() != 20631600:
        raise ValueError('Expected the romaji200 calibration profile')
    rng = np.random.default_rng(225)
    orders = [rng.permutation(128) for _ in range(30)]
    masks = {'baseline': {}}
    for limit in (0, 10, 50, 100, 200, 400, 800):
        removal = {i: np.flatnonzero(row <= limit).tolist() for i, row in enumerate(counts)}
        if any(len(ids) > 120 for ids in removal.values()):
            raise ValueError('Cannot leave fewer than eight experts')
        masks[f'low_{limit}'] = removal
        if limit in (0, 100, 400):
            masks[f'random_{limit}'] = {
                i: sorted(orders[i][:len(ids)].tolist()) for i, ids in removal.items()}
    return masks


def sweep_set(dataset, entries):
    if dataset == 'mask-dev':
        return development_set(entries, KatakanaToRomajiConverter().convert)
    if dataset == 'legacy-v1':
        selected = [e for e in entries if e['source'] == 'v1']
        if len(selected) == 200:
            return selected
    raise ValueError('Unexpected sweep dataset')


def validate_setup(events, profile):
    start = events[0]
    settings = dict(event='start', method='teacher_forcing', mode='romaji_direct_input',
                    reference_index=0, masks='sweep', probe=False,
                    revision=REVISION, data_sha256=DATA_HASH)
    if any(start.get(k) != v for k, v in settings.items()):
        raise ValueError('Unexpected sweep settings')
    plans, = (e for e in events if e['event'] == 'plans')
    masks = sweep_masks(profile)
    if (plans['profile_sha256'] != hashlib.sha256(profile.read_bytes()).hexdigest()
            or plans['masks'] != json.loads(json.dumps(masks))):
        raise ValueError('Mask plans do not match calibration')
    entries, _ = load_dataset()
    selected = sweep_set(start['dataset'], entries)
    cases, = (e['tokens'] for e in events if e['event'] == 'cases')
    if [k for k, _, _ in cases] != [str(e['index']) for e in selected]:
        raise ValueError('Unexpected sweep cases or order')
    return masks, {k: n for k, _, n in cases}


def compare(events, profile):
    if not events or events[-1]['event'] != 'complete':
        raise ValueError('Incomplete sweep')
    masks, lengths = validate_setup(events, profile)
    if [e['index'] for e in events if e['event'] == 'layer'] != list(range(30)):
        raise ValueError('Missing or repeated layer')
    targets, = (e['tokens'] for e in events if e['event'] == 'targets')
    predictions = [e for e in events if e['event'] == 'predictions']
    scores = [e for e in events if e['event'] == 'score']
    for series in (predictions, scores):
        if [e['condition'] for e in series] != list(masks):
            raise ValueError('Missing or repeated condition')
    for tokens in [targets] + [e['next_tokens'] for e in predictions]:
        if {k: len(v) for k, v in tokens.items()} != lengths:
            raise ValueError('Missing or extra token predictions')

    baseline = predictions[0]['next_tokens']
    records = []
    for event, score in zip(predictions, scores):
        condition = event['condition']
        removed = sum(map(len, masks[condition].values()))
        rows = []
        for key, size in lengths.items():
            ref = np.array(targets[key])
            before = np.array(baseline[key])
            after = np.array(event['next_tokens'][key])
            rows.append(dict(condition=condition, masked=removed, case_id=key, tokens=size,
                             correct=np.count_nonzero(after == ref),
                             lost=np.count_nonzero((before == ref) & (after != ref)),
                             gained=np.count_nonzero((before != ref) & (after == ref)),
                             changed=np.count_nonzero(before != after)))
        if (score['removed'] != removed or score['total'] != sum(lengths.values())
                or score['correct'] != sum(row['correct'] for row in rows)):
            raise ValueError('Inconsistent score: ' + condition)
        records.extend(rows)
    return records


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('log', type=Path)
    parser.add_argument('profile', type=Path)
    parser.add_argument('output', type=Path)
    args = parser.parse_args()
    with args.log.open(encoding='utf-8') as stream:
        rows = compare([json.loads(line) for line in stream], args.profile)
    with args.output.open('x', newline='', encoding='utf-8') as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0]), lineterminator='\n')
        writer.writeheader()
        writer.writerows(rows)
    for name in dict.fromkeys(r['condition'] for r in rows):
        subset = [r for r in rows if r['condition'] == name]
        totals = {k: sum(r[k] for r in subset)
                  for k in ('tokens', 'correct', 'lost', 'gained', 'changed')}
        print(name, subset[0]['masked'], totals)


if __name__ == '__main__':
    main()
