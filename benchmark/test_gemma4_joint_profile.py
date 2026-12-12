"""Offline checks for the three-mode calibration in Issue #225."""
import json
from pathlib import Path
import tempfile
import unittest

from gemma4_joint_profile import LIMITS, build, load_counts, ranking
from gemma4_mask_sweep import sweep_masks
from jwtd_v2 import DATA_HASH, REVISION
from summarize_gemma4_profile import read_profile


DIRECTORY = Path(__file__).parent / 'issue225'
ROMAJI = DIRECTORY / 'romaji200-experts.csv'


class JointProfileTest(unittest.TestCase):
    def test_profile_log_must_match_input_mode(self):
        events = [dict(event='start', probe=False, masks={}, dataset='legacy-v1',
                       method='teacher_forcing', reference_index=0, revision=REVISION, data_sha256=DATA_HASH,
                       input_mode='hiragana', mode='hiragana_input'),
                  dict(event='complete')]
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / 'profile.jsonl'
            path.write_text('\n'.join(map(json.dumps, events)), encoding='utf-8')
            for mode in ('romaji', 'katakana'):
                with self.assertRaisesRegex(ValueError, 'measurement settings'):
                    read_profile(path, mode)

    def test_ranking_protects_one_mode_and_normalizes_counts(self):
        # Expert 1 is only active in the shorter second mode. Its peak
        # share is higher than expert 0 even though its raw count is lower.
        a = [(20, 1, 2), (0, 0, 0), (80, 5, 7)]
        b = [(0, 0, 0), (6, 1, 1), (14, 5, 7)]
        self.assertEqual(ranking([a, b, a]), [0, 1, 2])

    def test_ties_break_by_cases_then_weight_then_id(self):
        layer = [(3, 2, 1), (3, 1, 1), (3, 1, 0.5), (3, 1, 0.5)]
        self.assertEqual(ranking([layer] * 3), [2, 3, 1, 0])

    def test_reject_swapped_csv(self):
        with self.assertRaisesRegex(ValueError, 'token totals'):
            load_counts(ROMAJI, 'hiragana')

    def test_saved_masks_match_calibration(self):
        old = sweep_masks(ROMAJI)
        result = build(DIRECTORY)
        saved = json.loads((DIRECTORY / 'joint200-masks.json').read_text(encoding='utf-8'))
        self.assertEqual(json.loads(json.dumps(result)), saved)
        prior = [set() for _ in range(30)]
        for limit, count in zip(LIMITS, (1044, 1248, 1612), strict=True):
            plan = result['candidates'][f'joint_{count}']
            restored = 0
            for i, ids in plan['masks'].items():
                before = old[f'low_{limit}'][i]
                self.assertEqual(len(ids), len(before))
                self.assertEqual(ids, sorted(set(ids)))
                self.assertTrue(prior[i] <= set(ids) <= set(range(128)))
                self.assertGreaterEqual(128 - len(ids), 8)
                prior[i] = set(ids)
                restored += len(set(before) - set(ids))
            self.assertEqual(sum(map(len, prior)), count)
            self.assertEqual(restored, plan['restored'])
