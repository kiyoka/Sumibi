"""Offline checks of unassisted generation inputs and rescoring."""
import hashlib
import unittest

from gemma4_generate import CONDITIONS, CONVERTERS, MAX_TOKENS, PROFILE
from gemma4_mask_sweep import sweep_set
from jwtd_v2 import DATA_HASH, REVISION, load_dataset
from summarize_gemma4_generate import summarize


class GenerationTest(unittest.TestCase):
    def test_kana_inputs(self):
        entries, _ = load_dataset()
        cases = sweep_set('legacy-v1', entries)
        for mode, first in [('hiragana', 'せいねんし'), ('katakana', 'セイネンシ')]:
            with self.subTest(mode=mode):
                texts = [CONVERTERS[mode](entry['input']) for entry in cases]
                self.assertTrue(texts[0].startswith(first))
                self.assertEqual(len(texts), 200)
                self.assertTrue(all(texts))
                if mode == 'katakana':
                    self.assertEqual(texts, [entry['input'] for entry in cases])

    def test_recompute_scores_and_reject_partial_or_mixed_runs(self):
        entries, _ = load_dataset()
        events = [dict(event='start', method='greedy', dataset='legacy-v1', revision=REVISION,
                       data_sha256=DATA_HASH, limit=200, max_tokens=MAX_TOKENS,
                       profile_sha256=hashlib.sha256(PROFILE.read_bytes()).hexdigest()),
                  dict(event='sample', swapout_growth_mib=0)]
        for name, removed in zip(CONDITIONS, (0, 1044, 1248, 1612), strict=True):
            events.append(dict(event='condition', name=name, removed=removed))
            for i, entry in enumerate(sweep_set('legacy-v1', entries)):
                events.append(dict(event='case', condition=name, index=str(entry['index']),
                                   output=entry['expected_output'][-1] if i else '',
                                   generated_tokens=1 if i else 0, truncated=False,
                                   min_cer=0 if i else 1, exact=1 if i else 0))
        with self.assertRaisesRegex(ValueError, 'Incomplete'):
            summarize(events)
        events.append(dict(event='complete', seconds=1, peak_mib=1))
        data = summarize(events)['results']['low_200']
        self.assertEqual((data['exact'], data['min_cer'], data['empty']), (199, 0.005, 1))
        cases = {str(e['index']): e['input'] for e in sweep_set('legacy-v1', entries)}
        for mode in ('hiragana', 'katakana'):
            events[0]['input_mode'] = mode
            for row in events:
                if row['event'] == 'case':
                    row['input_text'] = CONVERTERS[mode](cases[row['index']])
            report = summarize(events)
            self.assertEqual(report['inputs'][events[3]['index']][mode], events[3]['input_text'])
            events[3]['input_text'] = 'wrong'
            with self.assertRaisesRegex(ValueError, 'Unexpected input text'):
                summarize(events)
        events[3]['input_text'] = cases[events[3]['index']]
        events[3]['min_cer'] = 0
        with self.assertRaisesRegex(ValueError, 'Inconsistent score'):
            summarize(events)
        events[3]['condition'] = 'low_400'
        with self.assertRaisesRegex(ValueError, 'Unexpected condition'):
            summarize(events)
