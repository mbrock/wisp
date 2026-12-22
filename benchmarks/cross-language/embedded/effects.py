"""Separate aborts from actual resumes. wisp-bench checks the final answer."""
import json
from pathlib import Path
import random
from statistics import median
import subprocess
import sys

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
WORK = ROOT / '.amp/in/orb-backup/effects'
BUILDS = {'vm': 'old', 'fast': 'old-handler', 'fx': 'release'}
COUNTS = {'router-hit': 3200, 'router-miss': 5000, 'effect-shallow': 5000, 'effect-deep': 1200}
BLOCKS = range(12)
CLOSURES = '--closures' in sys.argv
if CLOSURES:
    WORK = WORK.parent / 'closures'
    BUILDS = {mode: mode + '-plain' for mode in ('before', 'old-image', 'new')}
    COUNTS.update({'let-closure': 5000, 'make-closure': 12000, 'stdlib-list': 200, 'tak': 5})
PREFIX = 'closures' if CLOSURES else 'effects'
SOURCE = 'source' if CLOSURES else 'fx-source'


def measure():
    rng = random.Random(727)
    for block in BLOCKS:
        for case in rng.sample(list(COUNTS), len(COUNTS)):
            for mode in rng.sample(list(BUILDS), len(BUILDS)):
                n = COUNTS[case]
                row = json.loads(subprocess.check_output([WORK / BUILDS[mode], case, str(n)]))
                assert row['benchmark'] == case and row['iterations'] == n and row['function_calls'] == 0
                print(json.dumps(dict(block=block, mode=mode, case=case, count=n, ns=row['elapsed_ns'])))


def profiles():
    fields = ['benchmark', 'iterations', 'function_calls', 'continuation_searches', 'continuation_captures',
              'continuation_calls', 'continuation_boundaries', 'bytecode_entries', 'bytecode_exits',
              'alloc_ktx', 'alloc_fun', 'alloc_duo', 'alloc_v32', 'gc_count', 'heap_bytes_end']
    if CLOSURES:
        fields.append('heap_bytes_start')
    for mode in [*BUILDS, SOURCE]:
        exe = WORK / f'{mode}-profile' if CLOSURES else ROOT / 'core/zig-out' / f'bc-{mode}' / 'bin/wisp-bench'
        for case, n in [('all', 1), *COUNTS.items()]:
            for row in map(json.loads, subprocess.check_output([exe, case, str(n)]).splitlines()):
                if mode == SOURCE:
                    row.update(bytecode_entries=0, bytecode_exits=0)
                print(json.dumps(dict(mode=mode, **{k: row[k] for k in fields})))


def analyze():
    rows = list(map(json.loads, (HERE / f'{PREFIX}-profile.jsonl').read_text().splitlines()))
    p = {(r['mode'], r['benchmark'], r['iterations']): r for r in rows}
    cases = 22 if CLOSURES else 21
    assert len(p) == len(rows) == (cases + len(COUNTS)) * (len(BUILDS) + 1)
    # Library changes affect call counts. Compare within each boot image.
    old, same_image, final = BUILDS
    for (mode, case, n), row in p.items():
        reference = p[old if mode in (old, same_image) else SOURCE, case, n]
        for key in ('function_calls', 'continuation_searches', 'continuation_captures',
                    'continuation_calls', 'continuation_boundaries'):
            assert row[key] == reference[key], (mode, case, n, key, row[key], reference[key])
        if case.startswith(('router-', 'effect-')):
            router = case.startswith('router-')
            assert row['continuation_captures'] == (8 if router else 1) * n
            assert row['continuation_calls'] == (0 if router else n)
    if CLOSURES:
        for case in ('router-hit', 'router-miss'):
            for mode in BUILDS:
                row = p[mode, case, 1]
                assert row['gc_count'] == 0
                print(case, mode, 'bytes', row['heap_bytes_end'] - row['heap_bytes_start'])
            assert p[final, case, COUNTS[case]]['alloc_fun'] == COUNTS[case]
    timings(p, old, 'bench')
    if CLOSURES:
        timings(p, old, 'repeat')


def timings(p, old, suffix):
    rows = list(map(json.loads, (HERE / f'{PREFIX}-{suffix}.jsonl').read_text().splitlines()))
    t = {(r['block'], r['case'], r['mode']): r['ns'] / r['count'] / 1000 for r in rows}
    assert len(t) == len(rows) == len(BLOCKS) * len(COUNTS) * len(BUILDS)
    assert all(r['count'] == COUNTS[r['case']] and r['ns'] > 0 for r in rows)
    print(suffix, 'case mode us/job [min, max]   batch: captures resumes ktx GCs heap_end fun v32 exits wins_vs_first')
    for case, n in COUNTS.items():
        for mode in BUILDS:
            times = [t[b, case, mode] for b in BLOCKS]
            r = p[mode, case, n]
            print(case, mode, round(median(times), 3), [round(f(times), 3) for f in (min, max)],
                  r['continuation_captures'], r['continuation_calls'], r['alloc_ktx'],
                  r['gc_count'], r['heap_bytes_end'], r['alloc_fun'], r['alloc_v32'], r['bytecode_exits'],
                  sum(t[b, case, mode] < t[b, case, old] for b in BLOCKS))


if __name__ == '__main__':
    if '--measure' in sys.argv:
        measure()
    elif '--profiles' in sys.argv:
        profiles()
    else:
        analyze()
