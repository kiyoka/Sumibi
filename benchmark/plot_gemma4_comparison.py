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

    # Post-Pruning LoRA points on the exact same 200 v1 sentences (greedy temp=0)
    lora_specs_200 = [
        ('48e-bf16', 48, 10.85, 'all628-6bit-48e-lora-s120-sc1-bf16'),
        ('64e-8bg32', 64, 11.77, 'all628-6bit-64e-lora-poc3-s300-8bit-g32'),
        ('64e-bf16', 64, 13.21, 'all628-6bit-64e-lora-poc3-s300-bf16'),
    ]
    pts_lora = {}
    for key, n, gb, folder in lora_specs_200:
        rows = json.loads((DATA / folder / 'hiragana_input.json').read_text())[:200]
        keys = [(r['henkan_text'], r['surrounding_text'], r['expect']) for r in rows]
        if keys != reference:
            raise ValueError(f'Input mismatch: LoRA {key}')
        pts_lora[key] = (n, gb, 100 * mean(r['cer'] for r in rows))

    # Unseen 364 sentences (v2-final, hiragana, greedy)
    fin4 = json.loads((DATA / 'final' / 'hiragana.json').read_text())
    fin4_outs = fin4['results']['baseline']['outputs']
    final364_ids = set(json.loads((DATA / 'final364-6bit-64e' / 'summary.json').read_text())['case_ids'])

    def load_unseen_364(folder):
        rows = json.loads((DATA / folder / 'hiragana_input.json').read_text())
        if len(rows) == 364:
            return rows
        cids = json.loads((DATA / folder / 'summary.json').read_text())['case_ids']
        sub = [r for cid, r in zip(cids, rows) if cid in final364_ids]
        if len(sub) != 364:
            raise ValueError(f'Expected 364 unseen rows: {folder}')
        return sub

    # (label, folder, color, u_val, c_val, base_idx_for_arrow)
    unseen_specs = [
        ('4-bit 128E\n(15.34 GB)', None, '#516379',
         100 * mean(o['min_cer'] for o in fin4_outs),
         100 * mean(min(1.0, o['min_cer']) for o in fin4_outs), None),
        ('8-bit 64E\n(15.81 GB)', 'final364-8bit-64e', '#7C3AED', None, None, None),
        ('6-bit 80E\n(14.68 GB)', 'final364-6bit-80e', '#08786F', None, None, None),
        ('6-bit 64E\n(12.36 GB)', 'final364-6bit-64e', '#08786F', None, None, None),
        ('  + LoRA PoC3 8b-g32\n  (11.77 GB)', 'all628-6bit-64e-lora-poc3-s300-8bit-g32', '#DC2626', None, None, 3),
        ('  + LoRA PoC3 bf16\n  (13.21 GB)', 'all628-6bit-64e-lora-poc3-s300-bf16', '#991B1B', None, None, 3),
        ('8-bit 56E\n(14.30 GB)', 'final364-8bit-56e', '#B794F4', None, None, None),
        ('6-bit 56E\n(11.20 GB)', 'final364-6bit-56e', '#8FA9A5', None, None, None),
        ('6-bit 48E\n(10.04 GB)', 'final364-6bit-48e', '#8FA9A5', None, None, None),
        ('  + LoRA bf16\n  (10.85 GB)', 'final364-6bit-48e-lora-s120-sc1-bf16', '#DC2626', None, None, 8),
    ]
    unseen_labels, unseen_uncapped, unseen_capped, unseen_colors, unseen_base = [], [], [], [], []
    for label, folder, color, u_val, c_val, base_idx in unseen_specs:
        if folder is not None:
            rows = load_unseen_364(folder)
            u_val = 100 * mean(r['cer'] for r in rows)
            c_val = 100 * mean(min(1.0, r['cer']) for r in rows)
        unseen_labels.append(label)
        unseen_uncapped.append(u_val)
        unseen_capped.append(c_val)
        unseen_colors.append(color)
        unseen_base.append(base_idx)

    fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(13.8, 5.8), layout='constrained')
    fig.suptitle('Gemma 4 26B-A4B  |  4-bit vs 6-bit vs 8-bit Pruning + Post-Pruning LoRA (Hiragana)',
                 weight='bold', fontsize=13)

    # Left: Weight vs MinCER Pareto curve (Legacy 200)
    ax1.plot([p[1] for p in pts_4bit], [p[2] for p in pts_4bit],
             marker='o', lw=2.1, color='#516379', label='MLX 4-bit (128E -> 64E)')
    ax1.plot([p[1] for p in pts_6bit], [p[2] for p in pts_6bit],
             marker='s', lw=2.4, color='#08786F', label='MLX 6-bit (80E -> 48E)')
    ax1.plot([p[1] for p in pts_8bit], [p[2] for p in pts_8bit],
             marker='D', lw=2.2, color='#7C3AED', label='MLX 8-bit (64E -> 56E)')

    # Distinct crimson line & markers for Post-Pruning LoRA
    lora_line = [pts_lora['48e-bf16'], pts_lora['64e-8bg32'], pts_lora['64e-bf16']]
    ax1.plot([p[1] for p in lora_line], [p[2] for p in lora_line],
             marker='*', markersize=11.5, lw=2.5, color='#DC2626', zorder=5,
             label='MLX 6-bit + LoRA (48E -> 64E PoC3)')

    # Improvement arrows from Base 6-bit -> +LoRA
    base6_map = {n: (gb, cer) for n, gb, cer in pts_6bit}
    # 1) 6b-48E -> 6b-48E + LoRA
    b48_x, b48_y = base6_map[48]
    _, l48_x, l48_y = pts_lora['48e-bf16']
    ax1.annotate('', xy=(l48_x, l48_y), xytext=(b48_x, b48_y),
                 arrowprops=dict(arrowstyle='-|>,head_length=0.65,head_width=0.35',
                                 color='#DC2626', lw=2.0, ls='--', shrinkA=6, shrinkB=7,
                                 connectionstyle='arc3,rad=0.14'), zorder=4)
    ax1.text((b48_x + l48_x) / 2 - 0.55, (b48_y + l48_y) / 2 - 0.35,
             f'{l48_y - b48_y:+.2f} pt', fontsize=8.8, color='#B91C1C', weight='bold',
             ha='right', bbox=dict(boxstyle='round,pad=0.16', fc='white', ec='#FCA5A5', alpha=0.92))

    # 2) 6b-64E -> 6b-64E + LoRA PoC3 (8b-g32)  [moves down AND left!]
    b64_x, b64_y = base6_map[64]
    _, l64_8_x, l64_8_y = pts_lora['64e-8bg32']
    ax1.annotate('', xy=(l64_8_x, l64_8_y), xytext=(b64_x, b64_y),
                 arrowprops=dict(arrowstyle='-|>,head_length=0.7,head_width=0.38',
                                 color='#DC2626', lw=2.3, shrinkA=6, shrinkB=8,
                                 connectionstyle='arc3,rad=0.14'), zorder=4)
    ax1.text(12.02, 15.55,
             f'{l64_8_y - b64_y:+.2f} pt\n({l64_8_x - b64_x:+.2f} GB)', fontsize=8.6,
             color='#B91C1C', weight='bold', ha='center', va='center', zorder=6,
             bbox=dict(boxstyle='round,pad=0.16', fc='#FEF2F2', ec='#F87171', alpha=0.96))

    # 3) 6b-64E -> 6b-64E + LoRA PoC3 (bf16)
    _, l64_16_x, l64_16_y = pts_lora['64e-bf16']
    ax1.annotate('', xy=(l64_16_x, l64_16_y), xytext=(b64_x, b64_y),
                 arrowprops=dict(arrowstyle='-|>,head_length=0.6,head_width=0.32',
                                 color='#991B1B', lw=1.7, ls='--', shrinkA=6, shrinkB=8,
                                 connectionstyle='arc3,rad=-0.12'), zorder=4)
    ax1.text((b64_x + l64_16_x) / 2 + 0.45, (b64_y + l64_16_y) / 2 - 0.15,
             f'{l64_16_y - b64_y:+.2f} pt', fontsize=8.5, color='#991B1B', weight='bold',
             ha='left', va='center', zorder=6,
             bbox=dict(boxstyle='round,pad=0.15', fc='white', ec='#FCA5A5', alpha=0.92))

    offsets_4 = {128: (2, 11), 88: (14, 10), 80: (14, 10), 64: (18, 8)}
    for n, gb, cer in pts_4bit:
        ax1.annotate(f'4b-{n}E\n{cer:.2f}%', (gb, cer), xytext=offsets_4[n],
                     textcoords='offset points', fontsize=8.8, color='#3A4A5B', ha='center')
    offsets_6 = {80: (6, -24), 64: (26, 8), 56: (26, 4), 48: (-34, -8)}
    for n, gb, cer in pts_6bit:
        ax1.annotate(f'6b-{n}E\n{cer:.2f}%', (gb, cer), xytext=offsets_6[n],
                     textcoords='offset points', fontsize=8.9, color='#065F58', weight='bold', ha='center')
    offsets_8 = {64: (6, -25), 56: (-26, -12)}
    for n, gb, cer in pts_8bit:
        ax1.annotate(f'8b-{n}E\n{cer:.2f}%', (gb, cer), xytext=offsets_8[n],
                     textcoords='offset points', fontsize=8.9, color='#6D28D9', weight='bold', ha='center')

    ax1.annotate(f'6b-48E + LoRA\n{l48_y:.2f}%', (l48_x, l48_y), xytext=(-46, -18),
                 textcoords='offset points', fontsize=8.9, color='#B91C1C', weight='bold', ha='center')
    ax1.annotate(f'6b-64E + PoC3 (8b-g32)\n{l64_8_y:.2f}% (11.77 GB)', (l64_8_x, l64_8_y), xytext=(-42, -29),
                 textcoords='offset points', fontsize=9.0, color='#B91C1C', weight='bold', ha='center')
    ax1.annotate(f'6b-64E + PoC3 (bf16)\n{l64_16_y:.2f}% (13.21 GB)', (l64_16_x, l64_16_y), xytext=(52, -26),
                 textcoords='offset points', fontsize=8.8, color='#991B1B', weight='bold', ha='center')

    ax1.set(xlim=(8.1, 16.9), ylim=(11.5, 25.8), xlabel='Model weights (GB, smaller is better)',
            ylabel='Uncapped Mean MinCER (%)  [lower is better]')
    ax1.set_title('Legacy AJIMEE-Bench (200 sentences)', loc='left', weight='bold', fontsize=11.8, pad=8)
    ax1.grid(True, alpha=0.4)
    ax1.legend(loc='upper right', frameon=False, fontsize=9.2)

    # Right: Unseen 364 sentences (v2-final) with Base -> +LoRA improvement arrows
    y = list(range(len(unseen_labels)))
    bars = ax2.barh(y, unseen_uncapped, height=0.60, color=unseen_colors)
    for idx_i, (u_val, c_val, base_idx) in enumerate(zip(unseen_uncapped, unseen_capped, unseen_base)):
        if idx_i == 0:
            ax2.text(u_val + 0.35, idx_i, f'{u_val:.2f}% (cap {c_val:.2f}%)',
                     va='center', ha='left', fontsize=9.2)
        elif base_idx is not None:
            b_val = unseen_uncapped[base_idx]
            delta = u_val - b_val
            # Dashed reference line from Base bar tip down to LoRA bar row
            ax2.plot([b_val, b_val], [base_idx + 0.30, idx_i + 0.22],
                     color='#94A3B8', ls=':', lw=1.2, zorder=2)
            # Crisp left-pointing crimson arrow from Base value -> LoRA bar tip
            ax2.annotate('', xy=(u_val + 0.08, idx_i), xytext=(b_val, idx_i),
                         arrowprops=dict(arrowstyle='-|>,head_length=0.55,head_width=0.30',
                                         color='#DC2626', lw=1.9), zorder=4)
            ax2.text(b_val + 0.32, idx_i, f'{u_val:.2f}%  ({delta:+.2f} pt)',
                     va='center', ha='left', fontsize=9.3, color='#B91C1C', weight='bold')
        else:
            ax2.text(u_val + 0.35, idx_i, f'{u_val:.2f}%', va='center', ha='left', fontsize=9.3)

    ax2.set(xlim=(0, 22.8), yticks=y, yticklabels=unseen_labels,
            xlabel='Uncapped Mean MinCER (%)  [lower is better]')
    ax2.tick_params(axis='y', labelsize=9.3)
    ax2.set_title('Unseen JWTD_v2 (364 sentences, greedy)', loc='left', weight='bold', fontsize=11.8, pad=8)
    ax2.invert_yaxis()
    ax2.grid(axis='x', alpha=0.4)

    fig.savefig(DATA / 'physical-6bit-comparison.png', dpi=160)
    plt.close(fig)


def lora_poc():
    """Plot Phase 4 Post-Pruning LoRA PoC results (unseen 364 + full 628)."""
    fin4 = json.loads((DATA / 'final' / 'hiragana.json').read_text())
    fin4_outs = fin4['results']['baseline']['outputs']
    u4_uncap = 100 * mean(o['min_cer'] for o in fin4_outs)
    u4_cap = 100 * mean(min(1.0, o['min_cer']) for o in fin4_outs)
    u4_ex = sum(o['exact'] for o in fin4_outs)

    final364_ids = set(json.loads((DATA / 'final364-6bit-64e' / 'summary.json').read_text())['case_ids'])

    def load_unseen_364(folder):
        rows = json.loads((DATA / folder / 'hiragana_input.json').read_text())
        if len(rows) == 364:
            return rows
        cids = json.loads((DATA / folder / 'summary.json').read_text())['case_ids']
        sub = [r for cid, r in zip(cids, rows) if cid in final364_ids]
        if len(sub) != 364:
            raise ValueError(f'Expected 364 unseen rows in {folder}, got {len(sub)}')
        return sub

    specs_364 = [
        ('4-bit 128E (Base)\n15.34 GB', None, '#516379'),
        ('6-bit 64E (Base)\n11.54 GiB', 'final364-6bit-64e', '#08786F'),
        ('8-bit 64E (Base)\n14.76 GiB', 'final364-8bit-64e', '#7C3AED'),
        ('6b-64E + PoC1 (6-bit fuse)\n10.48 GiB', 'final364-6bit-64e-lora-poc1-s4', '#94A3B8'),
        ('6b-64E + PoC2 (bf16 mixed)\n12.30 GiB', 'final364-6bit-64e-lora-poc2-s120-bf16', '#EA580C'),
        ('6b-64E + PoC3 (8-bit g32)\n10.96 GiB, med 1.92s', 'all628-6bit-64e-lora-poc3-s300-8bit-g32', '#059669'),
        ('6b-64E + PoC3 (bf16 mixed)\n12.30 GiB, med 2.33s', 'all628-6bit-64e-lora-poc3-s300-bf16', '#B91C1C'),
        ('6b-64E + PoC4 (Mac JSON*)\n10.96 GiB, med 1.07s', 'all628-6bit-64e-lora-poc4-mac-8bit-g32', '#0284C7'),
    ]
    labels_364, vals_364, texts_364, cols_364 = [], [], [], []
    for label, folder, color in specs_364:
        labels_364.append(label)
        cols_364.append(color)
        if folder is None:
            vals_364.append(u4_uncap)
            texts_364.append(f'{u4_uncap:.2f}% (cap {u4_cap:.2f}%)\nexact {u4_ex}/364')
        else:
            rows = load_unseen_364(folder)
            u = 100 * mean(r['cer'] for r in rows)
            c = 100 * mean(min(1.0, r['cer']) for r in rows)
            ex = sum(r['at1'] for r in rows)
            if abs(u - c) > 0.01:
                vals_364.append(c)
                texts_364.append(f'{c:.2f}% cap (exact {ex}/364)\nJSON 99.2%, 3 loops')
            else:
                vals_364.append(u)
                texts_364.append(f'{u:.2f}%  (exact {ex}/364)')

    specs_628 = [
        ('6-bit 64E (Base)\n11.54 GiB, med 1.67s', 'jwtd-v2-628-6bit-64e', '#08786F'),
        ('8-bit 64E (Base)\n14.76 GiB, med 1.78s', 'jwtd-v2-628-8bit-64e', '#7C3AED'),
        ('6b-48E + LoRA (bf16)\n10.14 GiB, med 2.26s', 'all628-6bit-48e-lora-s120-sc1-bf16', '#D97706'),
        ('6b-64E + PoC2 (bf16)\n12.30 GiB, med 2.37s', 'all628-6bit-64e-lora-poc2-s120-bf16', '#EA580C'),
        ('6b-64E + PoC3 (8-bit g32)\n10.96 GiB, med 1.92s', 'all628-6bit-64e-lora-poc3-s300-8bit-g32', '#059669'),
        ('6b-64E + PoC3 (bf16)\n12.30 GiB, med 2.33s', 'all628-6bit-64e-lora-poc3-s300-bf16', '#B91C1C'),
        ('6b-64E + PoC4 (Mac JSON*)\n10.96 GiB, med 1.03s', 'all628-6bit-64e-lora-poc4-mac-8bit-g32', '#0284C7'),
    ]
    labels_628, vals_628, texts_628, cols_628 = [], [], [], []
    for label, folder, color in specs_628:
        rows = json.loads((DATA / folder / 'hiragana_input.json').read_text())
        if len(rows) != 628:
            raise ValueError(f'Expected 628 rows: {folder}')
        u = 100 * mean(r['cer'] for r in rows)
        c = 100 * mean(min(1.0, r['cer']) for r in rows)
        ex = sum(r['at1'] for r in rows)
        labels_628.append(label)
        vals_628.append(c)
        cols_628.append(color)
        if 'poc4' in folder:
            jok = sum(r.get('json_ok', False) for r in rows)
            texts_628.append(f'{c:.2f}% cap (exact {ex}/628)\nJSON {jok}/628 (99.5%), med 1.03s')
        elif abs(u - c) > 0.01:
            texts_628.append(f'{c:.2f}% cap ({u:.2f}% uncap)\nexact {ex}/628 ({100*ex/628:.1f}%)')
        else:
            texts_628.append(f'{c:.2f}%  (exact {ex}/628 = {100*ex/628:.1f}%)')

    fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(14.4, 6.3), layout='constrained')
    fig.suptitle('Phase 4: Post-Pruning Japanese IME LoRA on Gemma 4 6-bit 64E (Hiragana, greedy)',
                 weight='bold', fontsize=13)

    y1 = range(len(labels_364))
    b1 = ax1.barh(y1, vals_364, height=0.58, color=cols_364)
    ax1.bar_label(b1, labels=texts_364, padding=5, fontsize=9.1)
    ax1.set(xlim=(0, 25.5), yticks=y1, yticklabels=labels_364,
            xlabel='Mean MinCER (%)  [lower is better; *Mac 2-msg JSON]')
    ax1.set_title('Unseen JWTD_v2 v2-final (364 sentences)', loc='left', weight='bold', fontsize=11.5, pad=8)
    ax1.invert_yaxis()
    ax1.grid(axis='x', alpha=0.4)

    y2 = range(len(labels_628))
    b2 = ax2.barh(y2, vals_628, height=0.54, color=cols_628)
    ax2.bar_label(b2, labels=texts_628, padding=5, fontsize=9.0)
    ax2.axvline(8.93, color='#2563EB', ls='--', lw=1.8, alpha=0.85)
    ax2.text(9.25, 6.65, 'Cloud ref: Gemini 3.5 Flash-Lite (8.93%, 336/628)',
             color='#1D4ED8', fontsize=9.0, va='center')
    ax2.set(xlim=(0, 31.5), ylim=(7.05, -0.55), yticks=y2, yticklabels=labels_628,
            xlabel='Capped Mean MinCER (%)  [*Mac 2-msg JSON]')
    ax2.set_title('Full JWTD_v2 (628 sentences, inference swapouts=0)', loc='left', weight='bold', fontsize=11.5, pad=8)
    ax2.grid(axis='x', alpha=0.4)

    fig.savefig(DATA / 'lora-poc-comparison.png', dpi=160)
    plt.close(fig)


def lora_healing():
    """Plot 64E -> 48E -> 32E pruning vs LoRA (bf16 mixed) healing curve on unseen 364."""
    def load_364(folder):
        rows = json.loads((DATA / folder / 'hiragana_input.json').read_text())
        if len(rows) != 364:
            raise ValueError(f'Expected 364 rows: {folder}')
        return 100 * mean(r['cer'] for r in rows), sum(r['at1'] for r in rows)

    base_pts = [
        (64, 11.54, *load_364('final364-6bit-64e')),
        (56, 10.46, *load_364('final364-6bit-56e')),
        (48, 9.38, *load_364('final364-6bit-48e')),
        (32, 7.22, *load_364('final364-6bit-32e')),
    ]
    lora_pts = [
        (64, 12.30, *load_364('final364-6bit-64e-lora-poc2-s120-bf16')),
        (48, 10.14, *load_364('final364-6bit-48e-lora-s120-sc1-bf16')),
        (32, 7.98, *load_364('final364-6bit-32e-lora-s150-bf16')),
    ]
    _, ex_8b64 = load_364('final364-8bit-64e')

    fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(13.2, 5.0), layout='constrained')
    fig.suptitle('Phase 4: Pruning vs Post-Pruning LoRA Healing Curve (Unseen v2-final 364, Hiragana)',
                 weight='bold', fontsize=13)

    # Left: Loaded RAM (GiB) vs Uncapped MinCER (%)
    ax1.plot([p[1] for p in base_pts], [p[2] for p in base_pts],
             marker='o', lw=2.3, color='#08786F', label='6-bit Base (no LoRA)')
    ax1.plot([p[1] for p in lora_pts], [p[2] for p in lora_pts],
             marker='s', lw=2.6, color='#DC2626', label='6-bit + LoRA (bf16 mixed)')

    base_offsets = {64: (26, 8), 56: (8, 12), 48: (-34, -22), 32: (8, 12)}
    for e, ram, cer, _ in base_pts:
        ax1.annotate(f'{e}E Base\n{cer:.2f}%', (ram, cer), xytext=base_offsets[e],
                     textcoords='offset points', fontsize=9.2, color='#065F58', ha='center')
    lora_offsets = {64: (-4, -28), 48: (-6, -28), 32: (40, 4)}
    for e, ram, cer, _ in lora_pts:
        ax1.annotate(f'{e}E+LoRA\n{cer:.2f}%', (ram, cer), xytext=lora_offsets[e],
                     textcoords='offset points', fontsize=9.4, color='#B91C1C', weight='bold', ha='center')

    ax1.axvline(11.0, color='#64748B', ls=':', lw=1.4, alpha=0.8)
    ax1.text(10.85, 19.6, '16 GiB Mac\ncomfort zone', color='#475569', fontsize=8.8, ha='right', va='top')
    ax1.set(xlim=(6.5, 13.4), ylim=(9.2, 23.8),
            xlabel='LM Studio Loaded RAM (GiB)  [smaller is better]',
            ylabel='Uncapped Mean MinCER (%)  [lower is better]')
    ax1.set_title('Memory vs MinCER (Pareto Shift)', loc='left', weight='bold', fontsize=11.5, pad=8)
    ax1.grid(True, alpha=0.4)
    ax1.legend(loc='upper right', frameon=False, fontsize=9.8)

    # Right: Exact Match (/ 364) grouped bars for 64E / 48E / 32E
    experts = ['64E\n(11.54 -> 12.30 GiB)', '48E\n(9.38 -> 10.14 GiB)', '32E\n(7.22 -> 7.98 GiB)']
    base_ex = [base_pts[0][3], base_pts[2][3], base_pts[3][3]]
    lora_ex = [lora_pts[0][3], lora_pts[1][3], lora_pts[2][3]]
    x = [0, 1, 2]
    w = 0.34
    bars_b = ax2.bar([i - w / 2 for i in x], base_ex, width=w, color='#08786F', label='6-bit Base')
    bars_l = ax2.bar([i + w / 2 for i in x], lora_ex, width=w, color='#DC2626', label='6-bit + LoRA (bf16)')
    ax2.bar_label(bars_b, labels=[f'{v}\n({100*v/364:.1f}%)' for v in base_ex], padding=4, fontsize=9.2)
    ax2.bar_label(bars_l, labels=[f'{v}\n({100*v/364:.1f}%)' for v in lora_ex], padding=4, fontsize=9.4, weight='bold', color='#991B1B')
    ax2.axhline(ex_8b64, color='#7C3AED', ls='--', lw=1.6, alpha=0.85)
    ax2.text(2.40, ex_8b64 + 3.0, f'8-bit 64E Base: {ex_8b64}\n({100*ex_8b64/364:.1f}%, 14.76 GiB)',
             color='#6D28D9', fontsize=8.8, ha='right', va='bottom')
    ax2.set(ylim=(0, 148), xticks=x, xticklabels=experts,
            ylabel='Exact Match Sentences / 364  [higher is better]')
    ax2.set_title('Exact Match Recovery (48E+LoRA beats 8-bit 64E Base)', loc='left', weight='bold', fontsize=11.5, pad=8)
    ax2.grid(axis='y', alpha=0.4)
    ax2.legend(loc='upper right', frameon=False, fontsize=9.8)

    fig.savefig(DATA / 'lora-healing-curve.png', dpi=160)
    plt.close(fig)


if __name__ == '__main__':
    plt.rcParams.update({'axes.spines.top': False, 'axes.spines.right': False,
                         'axes.spines.left': False, 'axes.axisbelow': True,
                         'grid.color': '#DEE5EB', 'font.size': 11.5})
    physical()
    validation()
    sixbit()
    lora_poc()
    lora_healing()
