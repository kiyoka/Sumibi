"""Offline checks of the physical expert row layout."""
import unittest

from gemma4_prune import compact_rows, retained, slices, uniform88, uniform_ids


class PruneTest(unittest.TestCase):
    def test_recompact_88(self):
        base = uniform88()
        for n in (80, 64):
            target = uniform_ids(n)
            slots = compact_rows(base, target)
            for i in range(30):
                key = f'language_model.model.layers.{i}.router.per_expert_scale'
                spec = dict(shape=[88], data_offsets=[0, 176])
                shape, spans = slices(key, spec, slots, 88)
                self.assertEqual(shape, [n])
                self.assertEqual([base[i][start // 2] for start, end in spans], target[i])
        with self.assertRaises(ValueError):
            compact_rows([[1, 3]], [[1, 2]])

    def test_uniform_experts(self):
        ids = uniform88()
        self.assertEqual(len(ids), 30)
        for layer in ids:
            self.assertEqual(len(layer), 88)
            self.assertEqual(layer, sorted(set(layer)))
            self.assertTrue(set(layer) <= set(range(128)))

    def test_shared_and_compact_rows(self):
        ids = retained()
        self.assertEqual(sum(map(len, ids)), 2592)
        spec = dict(shape=[128, 2], data_offsets=[8, 520])
        prefix = 'language_model.model.layers.0.'
        for suffix in ('router.proj.weight', 'router.per_expert_scale',
                       'experts.switch_glu.gate_proj.scales', 'experts.switch_glu.up_proj.biases'):
            shape, spans = slices(prefix + suffix, spec, ids)
            self.assertEqual(shape, [len(ids[0]), 2])
            self.assertEqual(spans, [(8 + 4*j, 12 + 4*j) for j in ids[0]])
        for suffix in ('router.scale', 'mlp.down_proj.weight'):
            self.assertEqual(slices(prefix + suffix, spec, ids), ([128, 2], [(8, 520)]))
        with self.assertRaises(ValueError):
            slices(prefix + 'router.proj.weight', dict(spec, shape=[127, 2]), ids)
