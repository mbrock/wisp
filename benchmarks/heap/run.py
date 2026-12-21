"""Randomized complete blocks, one fresh process per layout and workload."""
import argparse
import json
from pathlib import Path
import random
import subprocess
import sys

HERE = Path(__file__).resolve().parent
CORE = HERE.parents[1] / 'core'
CASES = {
    'call-1': 75000, 'call-16': 35000, 'lookup-outer-8': 15000,
    'make-closure': 20000, 'effect-shallow': 7000, 'effect-deep': 300,
    'tak': 1, 'deriv': 1200, 'diviter': 70, 'divrec': 80,
    'stdlib-list': 60, 'backquote': 250, 'router-hit': 400, 'router-miss': 500,
}


def invoke(cmd):
    # Direct wait4 can charge Python's pre-exec footprint to a small child.
    mac = sys.platform == 'darwin'
    flags = ['-l'] if mac else ['-f', '%M']
    proc = subprocess.run(['/usr/bin/time', *flags, *cmd], capture_output=True)
    if proc.returncode:
        raise RuntimeError((cmd, proc.returncode, proc.stderr))
    if mac:
        line = next(s for s in proc.stderr.splitlines() if b'maximum resident set size' in s)
        rss = int(line.split()[0]) // 1024
    else:
        rss = int(proc.stderr.splitlines()[-1])
    return proc.stdout, rss


def run(args):
    rng = random.Random(args.seed)
    wasm = args.target == 'wasm32-wasi'
    layouts = args.layouts.split(',')
    prefix = args.bin or CORE / 'zig-out' / args.target
    cases = ['micro'] if args.micro else list(CASES)
    if 'original' in layouts:
        cases.remove('make-closure')  # Added for this study.
    expected = {}
    for block in range(args.blocks):
        rng.shuffle(cases)
        for case in cases:
            rng.shuffle(layouts)
            for position, layout in enumerate(layouts):
                name = 'heap-bench' if args.micro else 'wisp-bench'
                folder = prefix / layout
                if layout.startswith('reserve-'):
                    folder = prefix.parent / 'reserve' / layout.removeprefix('reserve-')
                exe = folder / 'bin' / (name + ('.wasm' if wasm else ''))
                cmd = ['node', '--no-warnings', '--no-liftoff', '--no-wasm-lazy-compilation', HERE / 'wasi.mjs'] if wasm else []
                cmd.append(exe)
                if args.micro:
                    cmd.append(str(block + args.seed))
                else:
                    count = CASES[case]
                    cmd.extend([case, str(count), str(max(1, count // 10))])
                data, rss = invoke(cmd)
                rows = [json.loads(line) for line in data.splitlines()]
                if not rows or (not args.micro and len(rows) != 1):
                    raise ValueError(cmd)
                for row in rows:
                    if not args.micro and row['benchmark'] != case:
                        raise ValueError(cmd)
                    if args.plain or args.profile:
                        for key in ('ns_per_iteration', 'gc_ns'):
                            row.pop(key)
                    identity = {k: v for k, v in row.items() if k not in ('pauses', 'elapsed_ns')}
                    if any(l.startswith('reserve-') for l in layouts):
                        identity.pop('reserved')
                    identity['collections'] = len(row.get('pauses', []))
                    key = (block if args.micro else 0, row['benchmark'])
                    if expected.setdefault(key, identity) != identity:
                        raise ValueError((cmd, expected[key], identity))
                    print(json.dumps(dict(block=block, position=position, layout=layout,
                                          rss_kib=rss, **row), separators=(',', ':')), flush=True)


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--target', default='native')
    parser.add_argument('--bin', type=Path)
    parser.add_argument('--blocks', type=int, default=12)
    parser.add_argument('--layouts', default='soa,aos,frames,flat')
    parser.add_argument('--seed', type=int, default=314159)
    parser.add_argument('--micro', action='store_true')
    parser.add_argument('--profile', action='store_true')
    parser.add_argument('--plain', action='store_true')
    run(parser.parse_args())
