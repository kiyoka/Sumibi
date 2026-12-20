"""Compare Gemma and Qwen on the same 200 hiragana items (Matplotlib)."""
import hashlib
import json
from pathlib import Path
from statistics import mean

import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt

from katakana_to_hiragana_converter import KatakanaToHiraganaConverter
from katakana_to_romaji_converter import KatakanaToRomajiConverter

ROOT = Path(__file__).resolve().parent
OUT = ROOT / 'issue225'
SOURCE = 'AJIMEE-Bench/JWTD_v2/v1/evaluation_items.json'
DATASET_HASH = 'e9eb668fd6aa14b1e26436f429b5550108af0a1dfd443b8cea0bcb3ab3028fca'
MODELS = (
    ('Gemma 4 6-bit 80E', 'standard load 6bit', 'issue225/ajimee-6bit-80e/hiragana_input.json'),
    ('Gemma 4 8-bit 64E', 'standard load 8bit', 'issue225/ajimee-8bit-64e/hiragana_input.json'),
    ('Gemma 4 6-bit 64E', 'standard load 6bit', 'issue225/ajimee-6bit-64e/hiragana_input.json'),
    ('Gemma 4 26B (4-bit)', 'standard load', 'result_ver2.4.0/gemma-4-26b-a4b-it-mlx_hiragana.json'),
    ('Gemma 4 4-bit 88E', 'standard load', 'issue225/ajimee-88e-reboot/hiragana_input.json'),
    ('Gemma 4 4-bit 80E', 'standard load', 'issue225/ajimee-80e/hiragana_input.json'),
    ('Gemma 4 4-bit 64E', 'standard load', 'issue225/ajimee-64e/hiragana_input.json'),
    ('Qwen3-Next 80B', 'expert paging', 'issue225/qwen3-next-80b-a3b-4bit-hiragana200-paged.jsonl'),
    ('Qwen4 35B (Q4_K_M)', 'ec2 gguf', 'issue225/phase2-ec2/qwen4-35b-a3b-q4km-hiragana200.jsonl'),
    ('Qwen3.6 35B', 'expert paging', 'issue225/qwen36-35b-a3b-4bit-hiragana200-paged.jsonl'),
)


def collect():
    dataset = (ROOT / SOURCE).read_bytes()
    if hashlib.sha256(dataset).hexdigest() != DATASET_HASH:
        raise ValueError('Unexpected AJIMEE dataset')
    items = json.loads(dataset)
    if len(items) != 200:
        raise ValueError('Expected 200 items')
    results = []
    for name, runtime, path in MODELS:
        saved = (ROOT / path).read_text(encoding='utf-8')
        if runtime in ('expert paging', 'ec2 gguf'):
            records = [json.loads(line) for line in saved.splitlines()]
            meta = records[0]
            if (meta['kind'], meta['dataset_sha256'], meta['input_mode'], meta['experts_masked']) != (
                    'metadata', DATASET_HASH, 'hiragana_input', 0):
                raise ValueError(path)
            rows = [r for r in records if r['kind'] == 'result']
            if (records[-1]['kind'] != 'summary' or records[-1]['n'] != len(items)
                    or [r['position'] for r in rows] != list(range(1, len(items)+1))):
                raise ValueError('Incomplete or unordered run: ' + path)
            convert = KatakanaToHiraganaConverter().convert
        else:
            rows = json.loads(saved)
            # Older Gemma logs record the romaji form even when sending kana.
            convert = KatakanaToRomajiConverter().convert
        if len(rows) != len(items):
            raise ValueError('Wrong number of saved results: ' + path)
        for item, row in zip(items, rows):
            reading = convert(item['input'])
            if (row['henkan_text'], row['surrounding_text'], row['expect']) != (
                    reading, item['context_text'] + reading, item['expected_output']):
                raise ValueError('Input, context or reference mismatch: ' + path)
        results.append(dict(
            model=name, runtime=runtime, source=path, n=len(rows),
            mincer_raw_pct=100*mean(r['cer'] for r in rows),
            mincer_capped_pct=100*mean(min(1, r['cer']) for r in rows),
            exact=sum(r['at1'] for r in rows), mean_s=mean(r['elapsed_sec'] for r in rows),
            empty=sum(not r['result'] for r in rows),
            truncated=sum(r.get('finish_reason') == 'length' for r in rows)
            if all('finish_reason' in r for r in rows) else None,
            max_cer_pct=100*max(r['cer'] for r in rows),
        ))
    return results


def plot(results):
    fig, axes = plt.subplots(1, 2, figsize=(10.8, 5.5), sharey=True, layout='constrained')
    fig.suptitle('AJIMEE-Bench  |  Hiragana input, 200 sentences', weight='bold')
    palette = {
        'standard load 6bit': '#08786F',
        'standard load 8bit': '#7C3AED',
        'standard load': '#176699',
        'expert paging': '#B65121',
        'ec2 gguf': '#2E7D5B',
    }
    colors = [palette[r['runtime']] for r in results]
    labels = [r['model'] for r in results]
    positions = range(len(results))
    for ax, key, title in zip(axes, ('mincer_capped_pct', 'mincer_raw_pct'),
                              ('Per-item CER capped at 100%', 'Uncapped MinCER')):
        bars = ax.barh(positions, [r[key] for r in results], height=.56, color=colors)
        ax.bar_label(bars, fmt='%.2f%%', padding=4)
        ax.set(xlim=(0, 82), yticks=positions, yticklabels=labels, xlabel='Mean error rate (%)')
        ax.set_title(title, weight='bold')
        ax.grid(axis='x', alpha=.25)
        ax.set_axisbelow(True)
        for side in ('top', 'left', 'right'):
            ax.spines[side].set_visible(False)
    axes[0].invert_yaxis()
    fig.savefig(OUT / 'hiragana200-model-comparison.png', dpi=160)
    plt.close(fig)


if __name__ == '__main__':
    rows = collect()
    plot(rows)
    print(json.dumps(dict(dataset=SOURCE, sha256=DATASET_HASH, results=rows), indent=2))
