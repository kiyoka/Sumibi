"""Independent v2 validation split and matched masks for Issue #225."""
import hashlib
import json
from pathlib import Path
import unicodedata

from gemma4_inputs import CONVERTERS
from gemma4_joint_profile import build
from gemma4_mask_sweep import sweep_masks, sweep_set


PROFILE = Path(__file__).parent / 'issue225/romaji200-experts.csv'
JOINT = PROFILE.with_name('joint200-masks.json')
VALIDATION = 'v2-validation24'
FINAL = 'v2-final'
FINAL_MASK_SHA = 'c4b8297d1584370060f3d4e5a3c733127fc5312d322e6b2224fef9114884ade0'
SIZE = 24


def validation_set(entries, *, final=False):
    """Exclude calibration, smoke, mask-dev and duplicate readings or answers."""
    additions = [e for e in entries if e['source'] == 'v2-add']
    used = sweep_set('legacy-v1', entries) + additions[:5] + sweep_set('mask-dev', entries)

    def keys(e):
        texts = [f(e['input']) for f in CONVERTERS.values()] + e['expected_output']
        return {unicodedata.normalize('NFKC', s).casefold().strip()
                for s in texts + [e['original_text']] if s}

    seen = set().union(*(keys(e) for e in used))
    blocked = {e['index'] for e in used}
    selected = []
    for e in sorted(additions, key=lambda e: hashlib.sha256(
            f"225-validation:{e['index']}".encode()).digest()):
        text = CONVERTERS['romaji'](e['input'])
        values = keys(e)
        if (e['index'] in blocked or seen & values or not text
                or any(c.isspace() for c in text)):
            continue
        seen.update(values)
        blocked.add(e['index'])
        selected.append(e)
        if not final and len(selected) == SIZE:
            return selected
    if final and len(selected) > SIZE:
        return selected[SIZE:]
    raise ValueError('Insufficient distinct v2 additions')


def validation_masks():
    """Rebuild the checked-in plans; MLX needs integer layer keys, not JSON strings."""
    joint = build(PROFILE.parent)
    if json.loads(json.dumps(joint)) != json.loads(JOINT.read_text(encoding='utf-8')):
        raise ValueError('Joint masks do not match calibration')
    old = sweep_masks(PROFILE)
    plans = {'baseline': {}}
    for name, item in joint['candidates'].items():
        original = 'low_' + str(item['romaji_limit'])
        plans[original] = old[original]
        plans[name] = item['masks']
    return plans


def validation_settings(cases):
    return dict(joint_sha256=hashlib.sha256(JOINT.read_bytes()).hexdigest(),
                case_ids=[str(e['index']) for e in cases])


def evaluation(entries, dataset):
    cases = validation_set(entries, final=dataset == FINAL)
    masks = validation_masks()
    settings = validation_settings(cases)
    if dataset == FINAL:
        if settings['joint_sha256'] != FINAL_MASK_SHA:
            raise ValueError('Changed final mask')
        masks = {name: masks[name] for name in ('baseline', 'joint_1248')}
    return cases, masks, settings
