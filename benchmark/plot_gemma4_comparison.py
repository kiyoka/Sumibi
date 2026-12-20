"""Rebuild the two independent #225 figures from saved JSON (Matplotlib)."""
import json
from pathlib import Path
from statistics import mean

import matplotlib
matplotlib.use('Agg')
import matplotlib.pyplot as plt

ROOT = Path(__file__).resolve().parent
DATA = ROOT / 'issue225'
WEIGHTS = {128: 15340981404, 88: 11322899004, 80: 10519282524, 64: 8912049564}
WEIGHTS_6BIT = {80: 14684439388, 64: 12363519388, 56: 11203059388, 48: 10042599388}
WEIGHTS_8BIT = {64: 15814989212, 56: 14297685692}
COLORS = ['#516379', '#176699', '#08786F', '#B65121']


def physical():
    metrics = []
    for n, size in WEIGHTS.items():
        if n == 128:
            path = ROOT / 'result_ver2.4.0' / 'gemma-4-26b-a4b-it-mlx_hiragana.json'
        else:
            folder = 'ajimee-88e-reboot' if n == 88 else f'ajimee-{n}e'
            path = DATA / folder / 'hiragana_input.json'
        rows = json.loads(path.read_text())
        if len(rows) != 200:
            raise ValueError(path)
        keys = [(r['henkan_text'], r['surrounding_text'], r['expect']) for r in rows]
        if n == 128:
            reference = keys
        elif keys != reference:
            raise ValueError(f'Input mismatch: {n}E')
        metrics.append((size / 1e9, 100 * mean(r['cer'] for r in rows),
                        mean(r['elapsed_sec'] for r in rows)))
    fig, axes = plt.subplots(1, 3, figsize=(11, 3.9), layout='constrained', sharey=True)
    fig.suptitle('Hiragana input  |  AJIMEE-Bench  ·  200 sentences', weight='bold')
    for ax, series, title in zip(axes, zip(*metrics),
                                 ['Weights (GB)', 'Mean MinCER (%)', 'Mean response (s)']):
        bars = ax.barh(range(4), series, height=.54, color=COLORS)
        ax.bar_label(bars, fmt='%.2f', padding=4, fontsize=12)
        ax.set_xlim(0, max(series)*1.32)
        ax.set_title(title, loc='left', weight='bold', pad=10)
        ax.set_yticks(range(4), [f'{n}E' for n in WEIGHTS], fontsize=12)
        ax.grid(axis='x')
    axes[0].invert_yaxis()
    fig.savefig(DATA / 'physical-comparison.png', dpi=160)
    plt.close(fig)


def validation():
    levels = [128, 88, 80, 72, 64, 56, 48, 40, 32]
    fig, ax = plt.subplots(figsize=(10, 4.4), layout='constrained')
    for mode, marker, color in zip(('romaji', 'hiragana', 'katakana'), 'os^', COLORS[1:]):
        base = json.loads((DATA / f'validation24-{mode}.json').read_text())
        rates = [base['results']['baseline']['min_cer'] * 100]
        for n in levels[1:]:
            data = json.loads((DATA / 'uniform-validation24' / f'{n}-{mode}.json').read_text())
            if [r['index'] for r in data['cases']] != base['settings']['case_ids']:
                raise ValueError(f'Validation mismatch: {n}E {mode}')
            rates.append(data['summary']['min_cer'] * 100)
        ax.plot(levels, rates, marker=marker, color=color, lw=2.3, label=mode.title())
    ax.set(xticks=levels, xlim=(132, 28), ylim=(0, 55), xlabel='Experts per layer',
           ylabel='Mean MinCER (%)')
    ax.grid(axis='y')
    ax.legend(loc='upper left', frameon=False)
    fig.savefig(DATA / 'validation-sweep.png', dpi=150)
    plt.close(fig)


def sixbit():
    pts_4bit = []
    reference = None
    for n, size in WEIGHTS.items():
        if n == 128:
            path = ROOT / 'result_ver2.4.0' / 'gemma-4-26b-a4b-it-mlx_hiragana.json'
        else:
            folder = 'ajimee-88e-reboot' if n == 88 else f'ajimee-{n}e'
            path = DATA / folder / 'hiragana_input.json'
        rows = json.loads(path.read_text())
        keys = [(r['henkan_text'], r['surrounding_text'], r['expect']) for r in rows]
        if reference is None:
            reference = keys
        elif keys != reference:
            raise ValueError(f'Input mismatch: 4bit {n}E')
        pts_4bit.append((n, size / 1e9, 100 * mean(r['cer'] for r in rows)))

    pts_6bit = []
    for n, size in WEIGHTS_6BIT.items():
        rows = json.loads((DATA / f'ajimee-6bit-{n}e' / 'hiragana_input.json').read_text())
        keys = [(r['henkan_text'], r['surrounding_text'], r['expect']) for r in rows]
        if keys != reference:
            raise ValueError(f'Input mismatch: 6bit {n}E')
        pts_6bit.append((n, size / 1e9, 100 * mean(r['cer'] for r in rows)))

    pts_8bit = []
    for n, size in WEIGHTS_8BIT.items():
        rows = json.loads((DATA / f'ajimee-8bit-{n}e' / 'hiragana_input.json').read_text())
        keys = [(r['henkan_text'], r['surrounding_text'], r['expect']) for r in rows]
        if keys != reference:
            raise ValueError(f'Input mismatch: 8bit {n}E')
        pts_8bit.append((n, size / 1e9, 100 * mean(r['cer'] for r in rows)))

    # Unseen 364 sentences (v2-final, hiragana, greedy)
    fin4 = json.loads((DATA / 'final' / 'hiragana.json').read_text())
    fin4_outs = fin4['results']['baseline']['outputs']
    unseen_specs = [
        ('4-bit 128E\n(15.34 GB)', None, '#516379',
         100 * mean(o['min_cer'] for o in fin4_outs),
         100 * mean(min(1.0, o['min_cer']) for o in fin4_outs)),
        ('8-bit 64E\n(15.81 GB)', 'final364-8bit-64e', '#7C3AED', None, None),
        ('6-bit 80E\n(14.68 GB)', 'final364-6bit-80e', '#08786F', None, None),
        ('6-bit 64E\n(12.36 GB)', 'final364-6bit-64e', '#08786F', None, None),
        ('8-bit 56E\n(14.30 GB)', 'final364-8bit-56e', '#B794F4', None, None),
        ('6-bit 56E\n(11.20 GB)', 'final364-6bit-56e', '#8FA9A5', None, None),
        ('6-bit 48E\n(10.04 GB)', 'final364-6bit-48e', '#8FA9A5', None, None),
    ]
    unseen_labels, unseen_uncapped, unseen_capped, unseen_colors = [], [], [], []
    for label, folder, color, u_val, c_val in unseen_specs:
        if folder is not None:
            rows = json.loads((DATA / folder / 'hiragana_input.json').read_text())
            if len(rows) != 364:
                raise ValueError(f'Expected 364 unseen rows: {folder}')
            u_val = 100 * mean(r['cer'] for r in rows)
            c_val = 100 * mean(min(1.0, r['cer']) for r in rows)
        unseen_labels.append(label)
        unseen_uncapped.append(u_val)
        unseen_capped.append(c_val)
        unseen_colors.append(color)

    fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(12.6, 5.1), layout='constrained')
    fig.suptitle('Gemma 4 26B-A4B  |  4-bit vs 6-bit vs 8-bit Expert Pruning (Hiragana)', weight='bold')

    # Left: Weight vs MinCER Pareto curve (Legacy 200)
    ax1.plot([p[1] for p in pts_4bit], [p[2] for p in pts_4bit],
             marker='o', lw=2.2, color='#516379', label='MLX 4-bit (128E -> 64E)')
    ax1.plot([p[1] for p in pts_6bit], [p[2] for p in pts_6bit],
             marker='s', lw=2.5, color='#08786F', label='MLX 6-bit (80E -> 48E)')
    ax1.plot([p[1] for p in pts_8bit], [p[2] for p in pts_8bit],
             marker='D', lw=2.3, color='#7C3AED', label='MLX 8-bit (64E -> 56E)')
    offsets_4 = {128: (2, 12), 88: (14, 10), 80: (14, 10), 64: (18, 8)}
    for n, gb, cer in pts_4bit:
        ax1.annotate(f'4b-{n}E\n{cer:.2f}%', (gb, cer), xytext=offsets_4[n],
                     textcoords='offset points', fontsize=9.2, color='#3A4A5B', ha='center')
    offsets_6 = {80: (-10, -25), 64: (-2, -25), 56: (-30, -18), 48: (-30, -20)}
    for n, gb, cer in pts_6bit:
        ax1.annotate(f'6b-{n}E\n{cer:.2f}%', (gb, cer), xytext=offsets_6[n],
                     textcoords='offset points', fontsize=9.2, color='#065F58', weight='bold', ha='center')
    offsets_8 = {64: (2, -26), 56: (-26, -12)}
    for n, gb, cer in pts_8bit:
        ax1.annotate(f'8b-{n}E\n{cer:.2f}%', (gb, cer), xytext=offsets_8[n],
                     textcoords='offset points', fontsize=9.2, color='#6D28D9', weight='bold', ha='center')
    ax1.set(xlim=(8.1, 16.9), ylim=(14.5, 25.8), xlabel='Model weights (GB, smaller is better)',
            ylabel='Uncapped Mean MinCER (%)  [lower is better]')
    ax1.set_title('Legacy AJIMEE-Bench (200 sentences)', loc='left', weight='bold', fontsize=12, pad=8)
    ax1.grid(True, alpha=0.4)
    ax1.legend(loc='upper right', frameon=False, fontsize=9.8)

    # Right: Unseen 364 sentences (v2-final)
    y = range(len(unseen_labels))
    bars = ax2.barh(y, unseen_uncapped, height=0.58, color=unseen_colors)
    bar_texts = [f'{unseen_uncapped[0]:.2f}%\n(cap {unseen_capped[0]:.2f}%)'] + [
        f'{v:.2f}%' for v in unseen_uncapped[1:]
    ]
    ax2.bar_label(bars, labels=bar_texts, padding=5, fontsize=10)
    ax2.set(xlim=(0, 21.8), yticks=y, yticklabels=unseen_labels,
            xlabel='Uncapped Mean MinCER (%)  [lower is better]')
    ax2.set_title('Unseen JWTD_v2 (364 sentences, greedy)', loc='left', weight='bold', fontsize=12, pad=8)
    ax2.invert_yaxis()
    ax2.grid(axis='x', alpha=0.4)

    fig.savefig(DATA / 'physical-6bit-comparison.png', dpi=160)
    plt.close(fig)


if __name__ == '__main__':
    plt.rcParams.update({'axes.spines.top': False, 'axes.spines.right': False,
                         'axes.spines.left': False, 'axes.axisbelow': True,
                         'grid.color': '#DEE5EB', 'font.size': 12})
    physical()
    validation()
    sixbit()
