"""Offline checks for the Issue #225 calibration and development split."""
from pathlib import Path
import json
import unittest
from unittest.mock import patch

import gemma4_mask_sweep as sweep


PROFILE = Path(__file__).parent / 'issue225/romaji200-experts.csv'


class MaskSweepTest(unittest.TestCase):
    def test_legacy_matches_historical_romaji(self):
        entries, _ = sweep.load_dataset()
        selected = sweep.sweep_set('legacy-v1', entries)
        convert = sweep.KatakanaToRomajiConverter().convert
        path = PROFILE.parents[1] / 'result_ver2.4.0/gemma-4-26b-a4b-it-mlx.json'
        historical = json.loads(path.read_text(encoding='utf-8'))
        self.assertEqual(len(selected), 200)
        self.assertEqual(len(historical), 200)
        for entry, original in zip(selected, historical):
            text = convert(entry['input'])
            self.assertEqual(text, original['henkan_text'])
            self.assertEqual(entry.get('context_text', '') + text, original['surrounding_text'])
            self.assertEqual(entry['expected_output'], original['expect'])
        with self.assertRaises(ValueError):
            sweep.sweep_set('legacy-v1', [e for e in entries if e != selected[-1]])

    def test_masks_are_nested_and_layer_matched(self):
        plans = sweep.sweep_masks(PROFILE)
        self.assertEqual(plans, sweep.sweep_masks(PROFILE))
        previous = [set() for _ in range(30)]
        for name, plan in plans.items():
            if name.startswith('low_'):
                for i in range(30):
                    self.assertTrue(previous[i] <= set(plan[i]))
                    self.assertLessEqual(len(plan[i]), 120)
                    previous[i] = set(plan[i])
            elif name.startswith('random_'):
                low = plans[name.replace('random_', 'low_')]
                for i in range(30):
                    self.assertEqual(len(set(plan[i])), len(low[i]))
        self.assertEqual(sum(map(len, plans['low_0'].values())), 351)
        self.assertEqual(sum(map(len, plans['low_800'].values())), 2023)

    def test_dev_disjoint(self):
        entries, _ = sweep.load_dataset()
        convert = sweep.KatakanaToRomajiConverter().convert
        dev = sweep.development_set(entries, convert)
        used = [e for e in entries if e['source'] == 'v1']
        used += [e for e in entries if e['source'] == 'v2-add'][:5]
        self.assertEqual(len({convert(e['input']) for e in dev}), 24)
        self.assertFalse({convert(e['input']) for e in dev} & {convert(e['input']) for e in used})
        self.assertFalse({s for e in dev for s in e['expected_output']}
                         & {s for e in used for s in e['expected_output']})

    def test_paired_changes(self):
        events = [dict(event='layer', index=i) for i in range(30)]
        events.append(dict(event='targets', tokens={'a': [1, 2, 3]}))
        plans = {'baseline': {}, 'low_0': {0: [0]}}
        for i, (name, ids) in enumerate(zip(plans, ([1, 0, 0], [0, 2, 4]))):
            events.append(dict(event='predictions', condition=name, next_tokens={'a': ids}))
            events.append(dict(event='score', condition=name, correct=1, total=3, removed=i))
        with self.assertRaisesRegex(ValueError, 'Incomplete'):
            sweep.compare(events, PROFILE)
        events.append(dict(event='complete'))
        with patch.object(sweep, 'validate_setup', return_value=(plans, {'a': 3})):
            row = sweep.compare(events, PROFILE)[1]
            self.assertEqual((row['correct'], row['lost'], row['gained'], row['changed']), (1, 1, 1, 3))
            events[-2]['correct'] = 2
            with self.assertRaisesRegex(ValueError, 'Inconsistent score'):
                sweep.compare(events, PROFILE)
