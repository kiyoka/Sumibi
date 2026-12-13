"""Offline checks of unassisted generation inputs and rescoring."""
import hashlib
import unittest
import unicodedata

from gemma4_generate import CONDITIONS, CONVERTERS, MAX_TOKENS, PROFILE
from gemma4_mask_sweep import sweep_set
from gemma4_validation import FINAL, VALIDATION, evaluation, validation_masks, validation_set, validation_settings
from jwtd_v2 import DATA_HASH, REVISION, load_dataset
from summarize_gemma4_generate import summarize


class GenerationTest(unittest.TestCase):
    def test_v2_validation_disjoint_and_reproducible(self):
        entries, _ = load_dataset()
        cases = validation_set(entries)
        self.assertEqual(cases, validation_set(entries))
        self.assertEqual(len(cases), 24)
        final, masks, settings = evaluation(entries, FINAL)
        self.assertEqual(len(final), 364)
        self.assertEqual(settings['case_ids'], [str(e['index']) for e in final])
        self.assertEqual(list(masks), ['baseline', 'joint_1248'])
        self.assertEqual(sum(map(len, masks['joint_1248'].values())), 1248)
        used = sweep_set('legacy-v1', entries) + sweep_set('mask-dev', entries)
        used += [e for e in entries if e['source'] == 'v2-add'][:5]
        ids = {e['index'] for e in used}

        def values(e):
            texts = [c(e['input']) for c in CONVERTERS.values()]
            texts.extend([e['original_text'], *e['expected_output']])
            return {unicodedata.normalize('NFKC', s).casefold().strip() for s in texts if s}

        seen = set().union(*(values(e) for e in used))
        for e in cases + final:
            self.assertEqual(e['source'], 'v2-add')
            self.assertNotIn(e['index'], ids)
            self.assertFalse(seen & values(e))
            self.assertFalse(any(c.isspace() for c in CONVERTERS['romaji'](e['input'])))
            ids.add(e['index'])
            seen.update(values(e))

    def test_final_paired_scoring(self):
        entries, _ = load_dataset()
        cases, masks, extra = evaluation(entries, FINAL)
        events = [dict(event='start', method='greedy', dataset=FINAL, revision=REVISION,
                       input_mode='katakana', data_sha256=DATA_HASH, limit=len(cases),
                       max_tokens=MAX_TOKENS, **extra,
                       profile_sha256=hashlib.sha256(PROFILE.read_bytes()).hexdigest()),
                  dict(event='sample', swapout_growth_mib=0)]
        for name, mask in masks.items():
            events.append(dict(event='condition', name=name, removed=sum(map(len, mask.values()))))
            for e in cases:
                events.append(dict(event='case', index=str(e['index']), condition=name,
                                   input_text=e['input'], generated_tokens=1, truncated=False,
                                   output=e['expected_output'][0], min_cer=0, exact=1))
        events.append(dict(event='complete', seconds=1, peak_mib=1))
        scored = summarize(events)['results']['joint_1248']
        self.assertEqual(scored['vs_baseline']['tied'], len(cases))
        self.assertNotIn('vs_romaji_mask', scored)
        events[0]['dataset'] = VALIDATION
        with self.assertRaisesRegex(ValueError, 'measurement settings'):
            summarize(events)

    def test_v2_matched_masks_and_scoring(self):
        entries, _ = load_dataset()
        cases = validation_set(entries)
        events = [dict(event='start', method='greedy', dataset=VALIDATION, revision=REVISION,
                       input_mode='katakana', data_sha256=DATA_HASH, limit=24, max_tokens=MAX_TOKENS,
                       profile_sha256=hashlib.sha256(PROFILE.read_bytes()).hexdigest(),
                       **validation_settings(cases)),
                  dict(event='sample', swapout_growth_mib=0)]
        plans = validation_masks()
        self.assertEqual(list(plans), ['baseline', 'low_100', 'joint_1044', 'low_200',
                                       'joint_1248', 'low_400', 'joint_1612'])
        for name, mask in plans.items():
            if name != 'baseline':
                self.assertEqual(set(mask), set(range(30)))
            events.append(dict(event='condition', name=name, removed=sum(map(len, mask.values()))))
            for e in cases:
                ok = name != 'low_200'
                events.append(dict(event='case', index=str(e['index']), condition=name,
                                   input_text=e['input'], generated_tokens=int(ok), truncated=False,
                                   output=e['expected_output'][0] if ok else '',
                                   min_cer=int(not ok), exact=int(ok)))
        events.append(dict(event='complete', seconds=1, peak_mib=1))
        report = summarize(events)['results']['joint_1248']
        self.assertEqual(report['vs_romaji_mask']['gained_exact'], 24)
        self.assertEqual(report['vs_baseline']['tied'], 24)
        for key in ('joint_sha256', 'case_ids'):
            with self.assertRaisesRegex(ValueError, 'measurement settings'):
                summarize([{**events[0], key: None}, *events[1:]])
        with self.assertRaisesRegex(ValueError, 'number of cases'):
            summarize(events[:-2] + events[-1:])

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
