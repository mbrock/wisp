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
    for mode in [*BUILDS, 'fx-source']:
        exe = ROOT / 'core/zig-out' / f'bc-{mode}' / 'bin/wisp-bench'
        for case, n in [('all', 1), *COUNTS.items()]:
            for row in map(json.loads, subprocess.check_output([exe, case, str(n)]).splitlines()):
                if mode == 'fx-source':
                    row.update(bytecode_entries=0, bytecode_exits=0)
                print(json.dumps(dict(mode=mode, **{k: row[k] for k in fields})))


def analyze():
    rows = list(map(json.loads, (HERE / 'effects-bench.jsonl').read_text().splitlines()))
    t = {(r['block'], r['case'], r['mode']): r['ns'] / r['count'] / 1000 for r in rows}
    assert len(t) == len(rows) == len(BLOCKS) * len(COUNTS) * len(BUILDS)
    assert all(r['count'] == COUNTS[r['case']] and r['ns'] > 0 for r in rows)
    rows = list(map(json.loads, (HERE / 'effects-profile.jsonl').read_text().splitlines()))
    p = {(r['mode'], r['benchmark'], r['iterations']): r for r in rows}
    assert len(p) == len(rows) == (21 + len(COUNTS)) * (len(BUILDS) + 1)
    # The library helper adds a function call. Compare counts within each image.
    for (mode, case, n), row in p.items():
        reference = p['vm' if mode in ('vm', 'fast') else 'fx-source', case, n]
        for key in ('function_calls', 'continuation_searches', 'continuation_captures',
                    'continuation_calls', 'continuation_boundaries'):
            assert row[key] == reference[key], (mode, case, n, key, row[key], reference[key])
        if case in COUNTS:
            router = case.startswith('router-')
            assert row['continuation_captures'] == (8 if router else 1) * n
            assert row['continuation_calls'] == (0 if router else n)
    print('case mode us/job [min, max]   batch: captures resumes ktx GCs heap_end')
    for case, n in COUNTS.items():
        for mode in BUILDS:
            times = [t[b, case, mode] for b in BLOCKS]
            r = p[mode, case, n]
            print(case, mode, round(median(times), 3), [round(f(times), 3) for f in (min, max)],
                  r['continuation_captures'], r['continuation_calls'], r['alloc_ktx'],
                  r['gc_count'], r['heap_bytes_end'])


if __name__ == '__main__':
    if '--measure' in sys.argv:
        measure()
    elif '--profiles' in sys.argv:
        profiles()
    else:
        analyze()
