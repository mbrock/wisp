"""Compare the pre-parsed 1,000-change Git workload, with a separate counter pass."""
import hashlib
import json
import random
import subprocess

from run import WORK

data = subprocess.check_output(['git', 'log', '--no-renames', '--no-merges', '--format=', '--numstat',
                                '35552fbe789c3297298f4f69e81ff647fe07e89e'])
changes = [line.split()[:2] for line in data.splitlines() if line and line.split()[0].isdigit()][:1000]
assert hashlib.sha256(b''.join(a + b' ' + d + b'\n' for a, d in changes)).hexdigest() == '977e9f5add14a499287959f6c403d4428f55ba0d1cf3515c3305e5632684028c'
rows = ' '.join(f'({int(a)} {int(d)})' for a, d in changes)
code = (WORK / 'summary.wisp')
src = open('benchmarks/cross-language/embedded/changes.wisp').read()
code.write_text("(set-symbol-function! 'print (fn (x &optional stream) x))\n" +
                f"(defvar *changes* '({rows}))\n" + src + '\n(refresh 1)')
rng = random.Random(742)
variants = ['base', 'pressure', 'filter', 't256', 't1024']
for block in range(22):
    rng.shuffle(variants)
    for variant in variants:
        binary = 'git-true' if block == 0 else 'git-false'
        row = json.loads(subprocess.check_output([WORK / f'{variant}-true' / binary, code, '16']))
        assert row['answer'] == [138639, 396895, 192, 211458]
        print(json.dumps(dict(row, block=block, variant=variant)))
