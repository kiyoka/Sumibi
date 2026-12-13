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
    base = json.loads((DATA / 'validation24-hiragana.json').read_text())
    rates = [base['results']['baseline']['min_cer'] * 100]
    for n in levels[1:]:
        data = json.loads((DATA / 'uniform-validation24' / f'{n}-hiragana.json').read_text())
        if [r['index'] for r in data['cases']] != base['settings']['case_ids']:
            raise ValueError(f'Validation mismatch: {n}E')
        rates.append(data['summary']['min_cer'] * 100)
    ax.plot(levels, rates, marker='o', color=COLORS[2], lw=2.3)
    for n, rate in zip(levels, rates):
        offset = -21 if n in (48, 32) else 9
        ax.annotate(f'{rate:.2f}', (n, rate), xytext=(0, offset),
                    textcoords='offset points', ha='center', fontsize=11,
                    bbox=dict(facecolor='white', edgecolor='none', pad=0.5))
    ax.set(xticks=levels, xlim=(132, 28), ylim=(0, 38), xlabel='Experts per layer',
           ylabel='Mean MinCER (%)')
    ax.set_title('Hiragana input  |  JWTD_v2  ·  24 sentences', weight='bold', pad=12)
    ax.grid(axis='y')
    fig.savefig(DATA / 'validation-sweep.png', dpi=150)
    plt.close(fig)


if __name__ == '__main__':
    plt.rcParams.update({'axes.spines.top': False, 'axes.spines.right': False,
                         'axes.spines.left': False, 'axes.axisbelow': True,
                         'grid.color': '#DEE5EB', 'font.size': 12})
    physical()
    validation()
