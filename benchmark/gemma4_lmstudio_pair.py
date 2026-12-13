"""Run the physical 80E and 64E checkpoints sequentially on LM Studio."""
import json
from pathlib import Path
import subprocess
import sys


def main():
    root = Path(__file__).resolve().parent
    models = json.loads(subprocess.check_output(['lms', 'ls', '--json']))
    for n in (80, 64):
        identifier = f'sumibi-gemma4-{n}e'
        key = f'gemma-4-26b-{n}e-mlx'
        paths = [m['path'] for m in models if m['modelKey'] == key]
        if paths != [f'Sumibi/Gemma-4-26B-{n}E-4bit-MLX']:
            raise ValueError(f'Unexpected checkpoint for {key}')
        out = root / 'issue225' / f'ajimee-{n}e'
        if out.exists():
            summary = json.loads((out / 'summary.json').read_text())
            if summary['model'] != identifier or [v['n'] for v in summary['results'].values()] != [200]*3:
                raise ValueError(f'Check existing results in {out}')
            continue
        if json.loads(subprocess.check_output(['lms', 'ps', '--json'])):
            raise RuntimeError('Another model is already loaded')
        subprocess.run(['lms', 'load', key, '--identifier', identifier, '-c', '2048',
                        '--parallel', '1', '--ttl', '600', '-y'], check=True)
        try:
            subprocess.run([sys.executable, '-u', root / 'run_gemma4_local.py', out,
                            '--lmstudio', str(n), '--allow-swap'], check=True)
            print((out / 'summary.json').read_text(), flush=True)
        finally:
            subprocess.run(['lms', 'unload', identifier], check=True)


if __name__ == '__main__':
    main()
