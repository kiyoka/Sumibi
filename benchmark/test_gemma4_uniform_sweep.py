import unittest

from gemma4_prune import uniform_ids
from gemma4_uniform_sweep import compact_mask, LEVELS


class UniformSweepTest(unittest.TestCase):
    def test_compact_slots_recover_ranked_experts(self):
        base = uniform_ids(88)
        self.assertEqual(len(base), 30)
        previous = base
        for count in LEVELS:
            plan = compact_mask(count)
            actual = [[expert for slot, expert in enumerate(ids)
                       if slot not in plan.get(layer, ())]
                      for layer, ids in enumerate(base)]
            self.assertEqual(actual, uniform_ids(count))
            for ids, before in zip(actual, previous, strict=True):
                self.assertEqual(len(set(ids)), count)
                self.assertTrue(set(ids) <= set(before))
            previous = actual
