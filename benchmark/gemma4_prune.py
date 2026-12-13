"""Stream the fixed #225 joint_1248 plan to a separate MLX checkpoint."""
import argparse
import hashlib
import json
from pathlib import Path
import re
import shutil
import struct

from gemma4_validation import FINAL_MASK_SHA, JOINT, validation_masks
from gemma4_joint_profile import MODES, load_counts, ranking


def uniform88():
    """Keep the 88 highest-ranked original IDs per layer, in source order."""
    profiles = [load_counts(JOINT.parent / f'{m}200-experts.csv', m) for m in MODES]
    return [sorted(ranking(layers)[-88:]) for layers in zip(*profiles, strict=True)]


def retained():
    if hashlib.sha256(JOINT.read_bytes()).hexdigest() != FINAL_MASK_SHA:
        raise ValueError('Unexpected mask file')
    masks = validation_masks()['joint_1248']
    return [[j for j in range(128) if j not in masks[i]] for i in range(30)]


def slices(key, spec, keep):
    start, end = spec['data_offsets']
    match = re.fullmatch(r'language_model\.model\.layers\.(\d+)\.'
                         r'(experts\.switch_glu\.(up|down|gate)_proj\.(weight|scales|biases)'
                         r'|router\.(per_expert_scale|proj\.(weight|scales|biases)))', key)
    if not match:
        return spec['shape'], [(start, end)]
    if spec['shape'][0] != 128 or (end-start) % 128:
        raise ValueError(key)
    rows = keep[int(match[1])]
    size = (end-start) // 128
    return [len(rows), *spec['shape'][1:]], [
        (start+j*size, start+(j+1)*size) for j in rows]


def shard(src, dest, keep, mapping):
    with src.open('rb') as f:
        length, = struct.unpack('<Q', f.read(8))
        if not 0 < length < 16 * 2**20:
            raise ValueError(src)
        header = json.loads(f.read(length))
        new = {'__metadata__': header.pop('__metadata__', {})}
        chunks = []
        offset = changed = 0
        for key, spec in sorted(header.items(), key=lambda item: item[1]['data_offsets'][0]):
            if key in mapping:
                raise ValueError(key)
            mapping[key] = src.name
            shape, spans = slices(key, spec, keep)
            changed += shape != spec['shape']
            end = offset + sum(b-a for a, b in spans)
            new[key] = dict(spec, shape=shape, data_offsets=[offset, end])
            chunks.extend(spans)
            offset = end
        data = json.dumps(new, separators=(',', ':')).encode()
        data += b' ' * (-len(data) % 8)
        with dest.open('xb') as out:
            out.write(struct.pack('<Q', len(data)) + data)
            for start, end in chunks:
                f.seek(8 + length + start)
                left = end - start
                while left:
                    block = f.read(min(left, 4 * 2**20))
                    if not block:
                        raise EOFError(src)
                    out.write(block)
                    left -= len(block)
    return offset, changed


def export(src, dest, uniform=False):
    keep = uniform88() if uniform else retained()
    index = json.loads((src / 'model.safetensors.index.json').read_text())
    config = json.loads((src / 'config.json').read_text())
    if config['text_config']['num_experts'] != 128 or 'sumibi_expert_ids' in config:
        raise ValueError('Expected original checkpoint')
    dest.mkdir(parents=True)
    mapping = {}
    size = changed = 0
    for path in sorted(src.glob('model-*.safetensors')):
        n, count = shard(path, dest / path.name, keep, mapping)
        size += n
        changed += count
        print(path.name, n, count, flush=True)
    if changed != 30 * 13 or mapping != index['weight_map']:
        raise ValueError('Unexpected tensor layout')
    for name in ('tokenizer.json', 'tokenizer_config.json', 'chat_template.jinja',
                 'generation_config.json', 'processor_config.json'):
        shutil.copyfile(src / name, dest / name)
    print('Tensor bytes:', index['metadata']['total_size'], '->', size)
    index['metadata']['total_size'] = size
    if uniform:
        config['text_config']['num_experts'] = 88
        with (dest / 'retained_ids.json').open('x') as f:
            json.dump(keep, f)
    else:
        config['sumibi_expert_ids'] = keep
        config['sumibi_mask_sha256'] = FINAL_MASK_SHA
    for name, obj in [('model.safetensors.index.json', index), ('config.json', config)]:
        with (dest / name).open('x') as f:
            json.dump(obj, f, indent=2)


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('src', type=Path)
    parser.add_argument('dest', type=Path)
    parser.add_argument('--uniform88', action='store_true')
    args = parser.parse_args()
    export(args.src, args.dest, args.uniform88)
