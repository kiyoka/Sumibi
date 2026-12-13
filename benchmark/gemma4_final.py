"""Run all final comparisons sequentially, then publish a paired summary."""
import argparse
import json
from pathlib import Path
import subprocess
import sys

from gemma4_inputs import CONVERTERS
from gemma4_validation import FINAL
from summarize_gemma4_generate import summarize


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('model', type=Path)
    parser.add_argument('directory', type=Path)
    args = parser.parse_args()
    args.directory.mkdir(parents=True, exist_ok=True)
    table = []
    settings = None
    for mode in CONVERTERS:
        log = args.directory / f'{mode}.jsonl'
        if not log.exists():
            subprocess.run([sys.executable, Path(__file__).with_name('gemma4_generate.py'),
                            args.model, log, '--dataset', FINAL, '--input-mode', mode],
                           check=True)
        with log.open(encoding='utf-8') as stream:
            report = summarize([json.loads(line) for line in stream])
        header = report['settings']
        common = {k: v for k, v in header.items() if k not in ('seconds', 'input_mode')}
        if (header['dataset'] != FINAL or header['input_mode'] != mode
                or (settings is not None and settings != common)):
            raise ValueError('Incompatible final logs')
        settings = common
        dest = args.directory / f'{mode}.json'
        if dest.exists():
            if json.loads(dest.read_text(encoding='utf-8')) != report:
                raise ValueError(f'Conflicting report: {dest}')
        else:
            with dest.open('x', encoding='utf-8') as stream:
                json.dump(report, stream, ensure_ascii=False, indent=2, allow_nan=False)
                stream.write('\n')
        base = report['results']['baseline']
        mask = report['results']['joint_1248']
        delta = (mask['min_cer'] - base['min_cer']) * 100
        paired = mask['vs_baseline']
        line = (f"| [{mode}]({mode}.json) | {base['min_cer']:.2%} | {mask['min_cer']:.2%} "
                f"| {delta:+.2f} | {base['exact']} → {mask['exact']} "
                f"| {paired['improved']} / {paired['worsened']} / {paired['tied']} |")
        print(line, flush=True)
        table.append(line)
    with (args.directory / 'REPORT.md').open('x', encoding='utf-8') as stream:
        stream.write(f"# STEP 5 最終評価（#225）\n\nJWTD_v2 未使用{settings['limit']}文。"
                     "平均MinCERは低いほどよい。差は新32.50%マスクからマスクなしを引いた値。"
                     "完全一致は文数、改善・悪化は文ごとのMinCERで判定。\n\n"
                     "| 入力 | なし | 新32.50% | 差（ポイント） | 完全一致 | 改善 / 悪化 / 同率 |\n"
                     "|---|---:|---:|---:|---:|---:|\n" + '\n'.join(table) + '\n')


if __name__ == '__main__':
    main()
