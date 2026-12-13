"""Run the existing SumibiBench against the local #225 API, legacy 200 only."""
import argparse
from hashlib import sha256
from http.client import HTTPConnection
import json
import os
import re
import subprocess
import time
from pathlib import Path
from statistics import mean

from gemma4_local_api import MODEL
from run_plamo_local import DATASET, DATASET_HASH
from sumibi_bench import SumibiBench


def swap():
    text = subprocess.check_output(['/usr/bin/vm_stat'], text=True)
    return tuple(int(re.search(r'^'+key+r':\s+(\d+)', text, re.M)[1])
                 for key in ('Swapins', 'Swapouts'))


class RecordedBench(SumibiBench):
    initial = None
    allow_swap = False

    def henkan(self, *args, **kwargs):
        measured = not kwargs.get('skip_save')
        for attempt in range(4):
            before = swap()
            if measured and self.initial is None:
                self.initial = before
                self.rejected = 0
            super().henkan(*args, **kwargs)
            current = swap()
            meta = self.client.last_response_metadata
            if meta.get('model') != self.client.model or meta.get('finish_reason') not in ('stop', 'length'):
                raise RuntimeError(f"Unexpected model or finish reason: {meta.get('model')} {meta.get('finish_reason')}")
            if not measured or self.allow_swap or before == current:
                break
            dropped = self.result_arr.pop()
            self.rejected += 1
            print(json.dumps(dict(index=len(self.result_arr), attempt=attempt+1,
                                  before=before, after=current, elapsed_sec=dropped['elapsed_sec'])),
                  file=self.audit, flush=True)
            if attempt == 3 or current[1] - self.initial[1] >= 16384:
                raise RuntimeError('Persistent swap activity; run incomplete')
            time.sleep(2)
        if measured:
            row = self.result_arr[-1]
            row.update(swap_before=before, swap_after=current, retries=attempt)
            if not row['result'] or row['result'] == '[TIMEOUT]':
                raise RuntimeError('Missing conversion')
            row['finish_reason'] = meta['finish_reason']
            print(json.dumps(row, ensure_ascii=False), file=self.log, flush=True)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('output', type=Path)
    parser.add_argument('--lmstudio', type=int, choices=(88, 80, 64), nargs='?', const=88)
    parser.add_argument('--allow-swap', action='store_true',
                        help='Record swap activity without excluding or retrying conversions')
    args = parser.parse_args()
    model, port = (f'sumibi-gemma4-{args.lmstudio}e', 1234) if args.lmstudio else (MODEL, 12225)
    raw = DATASET.read_bytes()
    cases = json.loads(raw)
    if sha256(raw).hexdigest() != DATASET_HASH or len(cases) != 200:
        raise ValueError('Expected legacy AJIMEE-Bench data')
    api = HTTPConnection('127.0.0.1', port, timeout=10)
    api.request('GET', '/v1/models')
    if model not in [m['id'] for m in json.load(api.getresponse())['data']]:
        raise ValueError('Unexpected local model')
    api.close()
    os.environ.update(SUMIBI_AI_MODEL=model, SUMIBI_AI_API_KEY='local-only',
                      SUMIBI_AI_BASEURL=f'http://127.0.0.1:{port}/v1',
                      NO_PROXY='127.0.0.1', no_proxy='127.0.0.1')
    args.output.mkdir()
    summary = {}
    for mode in ('romaji_direct_input', 'hiragana_input', 'katakana_input'):
        bench = RecordedBench(mode=mode)
        bench.allow_swap = args.allow_swap
        with (args.output / (mode+'.jsonl')).open('x', encoding='utf-8') as bench.log, \
                (args.output / (mode+'-excluded.jsonl')).open('x') as bench.audit:
            bench.benchmark(cases)
        rows = bench.result_arr
        if len(rows) != len(cases):
            raise ValueError('Incomplete run')
        with (args.output / (mode+'.json')).open('x', encoding='utf-8') as f:
            json.dump(rows, f, ensure_ascii=False, indent=2)
        summary[mode] = dict(n=len(rows), swap_start=bench.initial, swap_end=swap(), excluded=bench.rejected,
                             swap_affected=sum(r['swap_before'] != r['swap_after'] for r in rows),
                             min_cer=mean(r['cer'] for r in rows),
                             exact=sum(r['at1'] for r in rows),
                             mean_s=mean(r['elapsed_sec'] for r in rows),
                             truncated=sum(r['finish_reason']=='length' for r in rows))
    with (args.output / 'summary.json').open('x') as f:
        json.dump(dict(model=model, dataset_sha256=DATASET_HASH, allow_swap=args.allow_swap,
                       results=summary), f, indent=2)


if __name__ == '__main__':
    main()
