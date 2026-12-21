import itertools
import json
import random
import subprocess

from run import CORE, HERE

out = CORE / 'zig-out'
out.mkdir(exist_ok=True)
variants = ['32', '64', 'direct']
for width in variants:
    flags = ['-DWIDTH=64', '-DDIRECT'] if width == 'direct' else [f'-DWIDTH={width}']
    subprocess.run(['gcc', '-std=gnu11', '-O3', '-march=native', '-Wall', '-Wextra',
                    *flags, HERE / 'placement.c', '-o', out / f'p{width}'], check=True)

rng = random.Random(883)
cases = list(itertools.product(variants, [0, 1], [0, 1], [0, 1]))
for block in range(12):
    rng.shuffle(cases)
    for width, mixed, both, shuffle in cases:
        args = [out / f'p{width}', str(883 + block), str(mixed), str(both), str(shuffle)]
        ns = int(subprocess.check_output(args))
        print(json.dumps(dict(block=block, width=width, mixed=mixed, both=both,
                              shuffle=shuffle, elapsed_ns=ns)), flush=True)
