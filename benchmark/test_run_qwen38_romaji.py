import argparse
import json
from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

import run_qwen38_romaji as bench


class Qwen38RomajiTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.jobs, cls.baselines = bench.prepare()

    def test_matches_both_gemma_runs(self):
        self.assertEqual(len(self.jobs), 200)
        self.assertAlmostEqual(self.baselines[bench.BASELINES[0]]["mean_cer_capped"], 0.424769)
        self.assertAlmostEqual(self.baselines[bench.BASELINES[1]]["accuracy_at_1"], 0.075)

    def test_prompt_and_scoring(self):
        job = self.jobs[0]
        expected = job["expect"][0]
        response = {"model": bench.MODEL, "choices": [{"text": f" {expected}\n", "finish_reason": "stop"}]}
        with patch.object(bench, "request", return_value=response) as post:
            row = bench.completion(None, bench.MODEL, job)
        _, endpoint, body = post.call_args.args
        self.assertEqual(endpoint, "/v1/completions")
        self.assertTrue(body["prompt"].endswith("<|im_start|>assistant\n" + bench.NO_THINK))
        self.assertEqual(body["prompt"].count("<|im_start|>assistant\n" + bench.NO_THINK), 3)
        self.assertIn(job["surrounding_text"], body["prompt"])
        self.assertEqual(row["raw_output"], f" {expected}\n")
        self.assertEqual((row["cer"], row["at1"]), (0, 1))

    def test_rejects_thinking_output(self):
        response = {"model": bench.MODEL, "choices": [{"text": "<think>analysis"}]}
        with patch.object(bench, "request", return_value=response):
            with self.assertRaisesRegex(ValueError, "Unexpected thinking"):
                bench.completion(None, bench.MODEL, self.jobs[0])

    def test_qwen35_omits_thinking_blocks_in_few_shot_examples(self):
        prompt = bench.render_prompt(self.jobs[0], "qwen3.5")
        self.assertEqual(prompt.count(bench.NO_THINK), 1)
        self.assertIn("<|im_start|>assistant\n私の名前は中野です。<|im_end|>", prompt)
        self.assertTrue(prompt.endswith("<|im_start|>assistant\n" + bench.NO_THINK))

    def test_smoke_records_two_warmups_and_one_scored_row(self):
        job = self.jobs[0]
        response = {"model": bench.MODEL,
                    "choices": [{"text": job["expect"][0], "finish_reason": "stop"}]}
        with tempfile.TemporaryDirectory() as directory:
            output = Path(directory) / "smoke.jsonl"
            args = argparse.Namespace(model=bench.MODEL, port=1234, limit=1, output=output,
                                      revision="test", lm_studio_version="test", template="qwen3.8")
            replies = [{"data": [{"id": bench.MODEL}]}] + [response] * 3
            with patch.object(bench, "request", side_effect=replies) as request:
                bench.run(args, self.jobs, self.baselines)
            self.assertEqual(request.call_count, 4)
            rows = [json.loads(line) for line in output.read_text(encoding="utf-8").splitlines()]
            self.assertEqual([row["kind"] for row in rows],
                             ["metadata", "warmup", "warmup", "result", "summary"])
            self.assertFalse(rows[-1]["complete_dataset"])
            self.assertNotIn("baselines", rows[-1])


if __name__ == "__main__":
    unittest.main()
