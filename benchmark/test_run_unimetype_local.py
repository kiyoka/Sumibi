"""Offline protocol, data isolation and local request tests for Issue #219."""
import json
from pathlib import Path
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch, MagicMock

import run_unimetype_local as runner


class UnimeTypeTests(unittest.TestCase):
    def test_official_json_contract_no_prompt_or_labels(self):
        p = runner.payload("test-model", "<hashi>", "川を渡ります。")
        self.assertEqual(len(p["messages"]), 1)
        message = p["messages"][0]
        self.assertEqual(message["role"], "user")
        self.assertNotIn("<", message["content"])
        self.assertNotIn("\n", message["content"])
        self.assertIn("\\u003c", message["content"])
        state = json.loads(message["content"])
        self.assertEqual(state["enabled_languages"], ["english", "japanese"])
        self.assertEqual(state["japanese_output_style"], "natural")
        self.assertEqual(state["context"], "川を渡ります。")
        self.assertEqual(state["input"], "<hashi>")
        self.assertNotIn("expected", state)
        self.assertNotIn("context", json.loads(runner.payload("m", "a")["messages"][0]["content"]))
        self.assertEqual(p["temperature"], 0)

    def test_pinned_datasets_separate_and_scoring_does_not_strip(self):
        self.assertEqual(len(runner.jobs("v1", "romaji", 628)), 200)
        self.assertEqual(len(runner.jobs("v2", "romaji", 628)), 628)
        self.assertTrue(all(e["source"] == "v1" for e in runner.jobs("v1", "romaji", 628)))
        self.assertEqual(runner.evaluate("橋", ["箸", "橋"])["min_cer"], 0)
        self.assertFalse(runner.evaluate("橋\n", ["橋"])["accuracy_at_1"])
        self.assertGreater(runner.evaluate("橋です。", ["橋"])["min_cer"], 1)

    def test_smoke_loopback_audit_and_no_overwrite(self):
        with tempfile.TemporaryDirectory() as temp, patch.object(runner, "HTTPConnection") as factory:
            response = MagicMock()
            response.status = 200
            response.read.return_value = json.dumps({
                "model": "local-test", "choices": [{"message": {"content": "ありがとうございます。"},
                                                   "finish_reason": "stop"}]}).encode()
            factory.return_value.getresponse.return_value = response
            args = SimpleNamespace(dataset="probes", mode="romaji", limit=1, model="local-test",
                                   revision="v2.6", quantization="MLX-6bit", runtime="test",
                                   port=1234, timeout=3, without_context=False,
                                   output=Path(temp) / "results.jsonl")
            stats = runner.run(args)
            self.assertEqual(stats["accuracy_at_1"], 1)
            self.assertEqual(factory.call_args.args, ("127.0.0.1", 1234))
            self.assertEqual(factory.return_value.request.call_count, 3)
            records = [json.loads(line) for line in args.output.read_text().splitlines()]
            self.assertEqual([r["kind"] for r in records], ["metadata", "warmup", "warmup", "result", "summary"])
            self.assertEqual(records[0]["revision"], "v2.6")
            before = args.output.read_bytes()
            with self.assertRaises(FileExistsError):
                runner.run(args)
            self.assertEqual(args.output.read_bytes(), before)
            response.read.return_value = b'{"model":"wrong"}'
            args.output = Path(temp) / "wrong.jsonl"
            with self.assertRaises(RuntimeError):
                runner.run(args)
            self.assertEqual(json.loads(args.output.read_text().splitlines()[-1])["kind"], "error")


if __name__ == "__main__":
    unittest.main()
