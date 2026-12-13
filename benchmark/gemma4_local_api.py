"""Loopback-only non-streaming Chat Completions for the #225 checkpoint."""
import argparse
from http.server import BaseHTTPRequestHandler, HTTPServer
import json
from pathlib import Path
import time
import uuid

from gemma4_generate import MAX_TOKENS, guard
from gemma4_validation import PROFILE, FINAL_MASK_SHA

MODEL = 'sumibi-gemma4-joint-1248'


class Handler(BaseHTTPRequestHandler):
    def reply(self, status, obj):
        body = json.dumps(obj, ensure_ascii=False).encode()
        self.send_response(status)
        self.send_header('Content-Type', 'application/json')
        self.send_header('Content-Length', str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def do_GET(self):
        if self.path == '/v1/models':
            self.reply(200, dict(object='list', data=[dict(id=MODEL, object='model',
                                                          created=0, owned_by='local')]))
        else:
            self.send_error(404)

    def do_POST(self):
        if self.path != '/v1/chat/completions':
            return self.send_error(404)
        try:
            length = int(self.headers.get('Content-Length', '0'))
            if not 0 < length <= 65536:
                raise ValueError
            req = json.loads(self.rfile.read(length))
            messages = req['messages']
            if (req['model'] != MODEL or req.get('stream') or req.get('n', 1) != 1
                    or req.get('temperature', 0) != 0 or not isinstance(messages, list)
                    or not messages or not all(isinstance(m['content'], str) and
                    m['role'] in ('system', 'user', 'assistant') for m in messages)):
                raise ValueError
            prompt = self.server.encode(messages)
            if len(prompt) > 2048:
                raise ValueError
        except (KeyError, TypeError, ValueError):
            return self.reply(400, dict(error=dict(message='Invalid benchmark request')))
        text, count, reason = self.server.infer(prompt)
        self.reply(200, dict(id='chatcmpl-' + uuid.uuid4().hex, created=int(time.time()),
                             model=MODEL, object='chat.completion',
                             choices=[dict(index=0, finish_reason=reason,
                                           message=dict(role='assistant', content=text))],
                             usage=dict(prompt_tokens=len(prompt), completion_tokens=count,
                                        total_tokens=len(prompt)+count)))


def main():
    import mlx.core as mx
    from mlx_lm import stream_generate
    from gemma4_paged import load_paged
    from gemma4_layer_profile import memory

    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('root', type=Path)
    parser.add_argument('--port', type=int, default=12225)
    parser.add_argument('--full', action='store_true')
    args = parser.parse_args()
    cfg = json.loads((args.root / 'config.json').read_text())
    if cfg.get('sumibi_mask_sha256') != FINAL_MASK_SHA or not cfg.get('sumibi_expert_ids'):
        parser.error('Expected the joint_1248 checkpoint')

    def emit(event, **fields):
        if event != 'sample':
            print(event, fields, flush=True)

    mx.set_cache_limit(128 * 2**20)
    with HTTPServer(('127.0.0.1', args.port), Handler) as server, guard(emit):
        model, tokenizer = load_paged(args.root, PROFILE, None if args.full else 36, emit)

        def encode(messages):
            template = tokenizer.apply_chat_template(messages, tokenize=False,
                                                       add_generation_prompt=True, enable_thinking=False)
            return tokenizer.encode(template, add_special_tokens=False)

        def infer(prompt):
            tokens = list(stream_generate(model, tokenizer, prompt, max_tokens=MAX_TOKENS))
            return (''.join(t.text for t in tokens).strip(), tokens[-1].generation_tokens,
                    tokens[-1].finish_reason)

        server.encode = encode
        server.infer = infer
        emit('ready', model=MODEL, port=args.port, **memory())
        server.serve_forever()


if __name__ == '__main__':
    main()
