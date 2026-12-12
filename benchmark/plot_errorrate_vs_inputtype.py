# -*- coding: utf-8 -*-
"""plot_errorrate_vs_inputtype.py

入力タイプ別（romaji_direct_input、hiragana_input、katakana_input）の
エラー率（CER）を比較する棒グラフを生成する。

3つの入力タイプすべてのデータが存在するモデルのみを対象とする。
"""

from __future__ import annotations

import argparse
import glob
import json
import os
import sys
from typing import Dict, List, Optional, Tuple

import matplotlib.pyplot as plt
from matplotlib.ticker import MaxNLocator
from matplotlib.transforms import offset_copy
import numpy as np

# aggregate_results.pyのsummarize関数をインポート
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from aggregate_results import summarize
from pathlib import Path
from import_pcc_ios import pcc_runs


def calculate_mean_cer(data: List[Dict]) -> float:
    """
    CERの平均値を計算する（aggregate_results.pyと同じ方法）。
    cerが1.0を超える場合は1.0に丸めてから平均を計算。

    Args:
        data: ベンチマーク結果のリスト

    Returns:
        mean_cer: CERの平均値
    """
    if not data:
        return 0.0

    cer_sum = 0.0
    for rec in data:
        cer = rec.get('cer', 0.0)
        # cerが1.0を超える場合は丸める（aggregate_results.pyと同じ）
        if cer > 1.0:
            cer = 1.0
        cer_sum += cer

    return cer_sum / len(data)


def load_model_data(result_dir: str = "result_ver2.4.0") -> List[Dict[str, float]]:
    """
    3つの入力タイプすべてのデータが存在するモデルのCERとレスポンス時間を取得する。
    aggregate_results.pyと同じ方法でmean_cerとmean_elapsed_sec_p95を計算する。

    Returns:
        List of dicts with keys: model, romaji, hiragana, katakana,
                                 romaji_time, hiragana_time, katakana_time
    """
    hiragana_files = glob.glob(f"{result_dir}/*_hiragana.json")
    models_with_variants = []

    for h_file in hiragana_files:
        base_name = h_file.replace("_hiragana.json", "")
        model_name = base_name.replace(f"{result_dir}/", "")

        romaji_file = f"{base_name}.json"
        katakana_file = f"{base_name}_katakana.json"

        # 3つ全てが存在するか確認
        if os.path.exists(romaji_file) and os.path.exists(katakana_file):
            # CERとレスポンス時間を計算
            with open(romaji_file, encoding='utf-8') as f:
                romaji_data = json.load(f)
                romaji_cer = calculate_mean_cer(romaji_data)
                (_, _, _, _, _, _, romaji_time) = summarize(romaji_data)

            with open(h_file, encoding='utf-8') as f:
                hiragana_data = json.load(f)
                hiragana_cer = calculate_mean_cer(hiragana_data)
                (_, _, _, _, _, _, hiragana_time) = summarize(hiragana_data)

            with open(katakana_file, encoding='utf-8') as f:
                katakana_data = json.load(f)
                katakana_cer = calculate_mean_cer(katakana_data)
                (_, _, _, _, _, _, katakana_time) = summarize(katakana_data)

            models_with_variants.append({
                "model": model_name,
                "romaji": romaji_cer,
                "hiragana": hiragana_cer,
                "katakana": katakana_cer,
                "romaji_time": romaji_time,
                "hiragana_time": hiragana_time,
                "katakana_time": katakana_time
            })

    if os.path.basename(result_dir) == "result_ver2.4.0":
        pcc_dir = Path(result_dir).parent / "result_pcc_ios"
        for name, variants in pcc_runs(pcc_dir).items():
            if not all(kind in variants for kind in ("romaji", "hiragana", "katakana")):
                continue
            stats = []
            for path in (variants[kind] for kind in ("romaji", "hiragana", "katakana")):
                with open(path, encoding="utf-8") as source:
                    data = json.load(source)
                cer, _, _, _, _, _, elapsed = summarize(data)
                stats.append((cer, elapsed))
            models_with_variants.append({
                "model": name + " (reference)",
                "romaji": stats[0][0], "romaji_time": stats[0][1],
                "hiragana": stats[1][0], "hiragana_time": stats[1][1],
                "katakana": stats[2][0], "katakana_time": stats[2][1],
            })

    # ひらがな入力のエラー率でソート（小さい順）
    models_with_variants.sort(key=lambda x: x['hiragana'])

    return models_with_variants


def plot_errorrate_comparison(
    models_data: List[Dict[str, float]],
    output_path: str,
    figsize: Optional[Tuple[float, float]] = None,
):
    """
    入力タイプ別のエラー率とレスポンス時間の比較グラフを生成する。

    Args:
        models_data: モデルとCER、レスポンス時間のデータ
        output_path: 出力ファイルパス
        figsize: 図のサイズ（インチ）。省略時はモデル数から高さを決める。
    """
    # データの準備
    models = [d['model'] for d in models_data]
    romaji_cers = [d['romaji'] * 100 for d in models_data]  # パーセント表示
    hiragana_cers = [d['hiragana'] * 100 for d in models_data]
    katakana_cers = [d['katakana'] * 100 for d in models_data]

    # 3つの入力方式のレスポンス時間の平均を計算
    avg_times = [(d['romaji_time'] + d['hiragana_time'] + d['katakana_time']) / 3
                 for d in models_data]

    # グラフの設定
    if figsize is None:
        figsize = (10, max(10.5, 1.6 + len(models) * 0.34))
    fig, error_ax = plt.subplots(figsize=figsize, layout='constrained')
    time_ax = error_ax.twiny()
    y = np.arange(len(models))
    bar_height = 0.24
    for offset, values, label, color in (
        (-bar_height, romaji_cers, 'Romaji', 'tab:blue'),
        (0, katakana_cers, 'Katakana', 'tab:green'),
        (bar_height, hiragana_cers, 'Hiragana', 'tab:red'),
    ):
        error_ax.barh(y + offset, values, height=bar_height, label=label, color=color)
    dots = time_ax.scatter(avg_times, y, s=28, facecolors='white', edgecolors='#222222',
                           linewidths=1.3, label='Response time')

    error_ax.set_yticks(y, models, fontsize=11)
    error_ax.set_ylim(len(models) - 0.45, -0.55)
    error_ax.set_xlim(left=0)
    error_ax.set_xlabel('Character error rate (%)', fontsize=11)
    error_ax.xaxis.tick_top()
    error_ax.xaxis.set_label_position('top')
    error_ax.tick_params(axis='x', labelsize=10)
    error_ax.set_axisbelow(True)
    error_ax.grid(axis='x', color='#dddddd', linewidth=0.6)
    error_ax.grid(axis='y', color='#eeeeee', linewidth=0.6)

    time_ax.set_xlim(left=0)
    time_ax.set_xlabel('Mean response time (s)¹', fontsize=11)
    time_ax.xaxis.tick_bottom()
    time_ax.xaxis.set_label_position('bottom')
    time_ax.tick_params(axis='x', labelsize=10)
    time_ax.xaxis.set_major_locator(MaxNLocator(nbins=8))

    bars, _ = error_ax.get_legend_handles_labels()
    legend_transform = offset_copy(error_ax.transAxes, fig=fig, y=37, units='points')
    error_ax.legend(handles=[*bars, dots], loc='lower center', bbox_to_anchor=(0.5, 1),
                    bbox_transform=legend_transform, ncols=4, frameon=False)

    fig.suptitle(
        'Error rate and response time by input type — AJIMEE-Bench v1\n'
        '¹ Average across the three input types, excluding times above each type’s p95.',
        fontsize=13,
    )
    fig.savefig(output_path, dpi=150, facecolor='white')
    plt.close(fig)
    print(f"Graph saved to: {output_path}")


def main():
    parser = argparse.ArgumentParser(
        description="Plot error rate and response time comparison by input type"
    )
    parser.add_argument(
        "-o", "--output",
        default="../images/plot_errorrate_vs_inputtype.png",
        help="Output file path (default: ../images/plot_errorrate_vs_inputtype.png)"
    )
    parser.add_argument(
        "-d", "--result-dir",
        default="result_ver2.4.0",
        help="Result directory (default: result_ver2.4.0)"
    )
    parser.add_argument(
        "-s", "--size",
        metavar="WIDTHxHEIGHT",
        help="Optional figure size at 100 dpi (default: portrait height based on model count)"
    )

    args = parser.parse_args()

    # サイズをパース
    figsize = None
    if args.size:
        try:
            width_px, height_px = map(int, args.size.split('x'))
            if min(width_px, height_px) <= 0:
                raise ValueError
        except ValueError:
            parser.error("--size must be a positive WIDTHxHEIGHT")
        figsize = (width_px / 100, height_px / 100)

    # データ読み込み
    print(f"Loading data from {args.result_dir}...")
    models_data = load_model_data(args.result_dir)
    if not models_data:
        parser.error("no models with all three input types found")
    print(f"Found {len(models_data)} models with all 3 input types")

    # グラフ生成
    print("Generating graph...")
    plot_errorrate_comparison(models_data, args.output, figsize)

    # 統計情報を表示
    print("\n=== Error Rate and Response Time Summary ===")
    print(f"{'Model':<35} {'Romaji':>15} {'Hiragana':>15} {'Katakana':>15} {'Avg Time':>10}")
    print(f"{'':35} {'CER% / Time(s)':>15} {'CER% / Time(s)':>15} {'CER% / Time(s)':>15} {'(sec)':>10}")
    print("-" * 105)
    for d in models_data:
        avg_time = (d['romaji_time'] + d['hiragana_time'] + d['katakana_time']) / 3
        print(f"{d['model']:<35} "
              f"{d['romaji']*100:>6.1f}% / {d['romaji_time']:>5.2f}s "
              f"{d['hiragana']*100:>6.1f}% / {d['hiragana_time']:>5.2f}s "
              f"{d['katakana']*100:>6.1f}% / {d['katakana_time']:>5.2f}s "
              f"{avg_time:>9.2f}s")


if __name__ == "__main__":
    main()
