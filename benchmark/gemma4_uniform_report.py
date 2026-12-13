"""Summarize completed validation24 triplets, optionally as they arrive."""
import argparse
import json
from pathlib import Path
from statistics import mean
import time

from gemma4_uniform_sweep import LEVELS, MODES, PROFILE


def build(folder):
    lines = [
        '# Gemma 4：各層のExpert数と変換精度',
        '',
        'AJIMEE-Bench JWTD_v2 の探索用24文を3入力方式で通常生成。'
        '128個は過去の元モデル実測、88個は物理削減版、80個以下は88個版の選択候補を制限。'
        '各トークンの選択数は8個。実メモリ・速度の比較ではありません。',
        '',
        '数値はMinCER（%、低いほど良好）。平均は3方式の単純平均。'
        '完全一致・96トークン到達は延べ72件中の件数。3方式が揃った段階のみ掲載します。',
        '',
        '| Expert数 | ローマ字 | ひらがな | カタカナ | 平均 | 完全一致 | 96到達 |',
        '|---:|---:|---:|---:|---:|---:|---:|',
    ]
    originals = [json.loads((PROFILE.parent / f'validation24-{m}.json').read_text())
                 for m in MODES]
    completed = []
    for count in (128, *LEVELS):
        stats = []
        for mode, original in zip(MODES, originals, strict=True):
            if count == 128:
                stats.append(original['results']['baseline'])
                continue
            path = folder / f'{count}-{mode}.json'
            if not path.exists():
                break
            result = json.loads(path.read_text())
            settings = result['settings']
            keys = ('data_sha256', 'input_mode', 'batch_size', 'max_tokens', 'method',
                    'mlx', 'mlx_lm', 'resident', 'dataset')
            if (settings['experts'] != count or len(result['cases']) != 24
                    or [r['index'] for r in result['cases']] != original['settings']['case_ids']
                    or any(settings[k] != original['settings'][k] for k in keys)):
                raise ValueError(f'Incompatible data: {path}')
            stats.append(result['summary'])
        if len(stats) != 3:
            continue
        completed.append(count)
        rates = [s['min_cer'] * 100 for s in stats]
        cells = [str(count), *(f'{v:.2f}' for v in [*rates, mean(rates)]),
                 *(str(sum(s[k] for s in stats)) for k in ('exact', 'truncated'))]
        lines.append('| ' + ' | '.join(cells) + ' |')
    return '\n'.join(lines) + '\n', completed


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--watch', action='store_true')
    args = parser.parse_args()
    folder = PROFILE.parent / 'uniform-validation24'
    report = folder / 'REPORT.md'
    deadline = time.monotonic() + 7200
    while True:
        content, done = build(folder)
        if not report.exists() or report.read_text() != content:
            tmp = report.with_suffix('.tmp')
            tmp.write_text(content)
            tmp.replace(report)
            print('Reported:', done, flush=True)
        if not args.watch or len(done) == len(LEVELS) + 1 or time.monotonic() >= deadline:
            break
        time.sleep(10)
