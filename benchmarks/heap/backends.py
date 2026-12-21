"""Compare Zig's LLVM and self-hosted x86-64 backends at the same optimization setting."""
import json
import random
import subprocess
import sys
from statistics import geometric_mean, median

from analyze import estimate, load
from run import CASES, CORE

COUNTS = {case: max(1, n // 5) for case, n in CASES.items()}
ENGINES = [f'{layout}-{flag}' for flag in ('fllvm', 'fno-llvm')
           for layout in ('soa', 'aos', 'flat', 'frames')]
BLOCKS = range(6)


def measure():
    rng = random.Random(615)
    for block in BLOCKS:
        for case in rng.sample(list(COUNTS), len(COUNTS)):
            n = COUNTS[case]
            for position, engine in enumerate(rng.sample(ENGINES, len(ENGINES))):
                exe = CORE / 'zig-out' / 'backends' / engine / 'bin' / 'wisp-bench'
                r = json.loads(subprocess.check_output([exe, case, str(n), str(max(1, n // 10))]))
                assert r['benchmark'] == case and r['iterations'] == n
                print(json.dumps(dict(block=block, case=case, position=position, engine=engine,
                                      iterations=n, elapsed_ns=r['elapsed_ns'],
                                      heap_bytes_start=r['heap_bytes_start'],
                                      heap_bytes_end=r['heap_bytes_end'])), flush=True)


def analyze():
    rows = load('backends')
    times = {}
    heaps = {}
    for r in rows:
        case = r['case']
        assert r['iterations'] == COUNTS[case] and r['elapsed_ns'] > 0
        bounds = r['heap_bytes_start'], r['heap_bytes_end']
        assert heaps.setdefault(case, bounds) == bounds
        times[r['block'], case, r['engine']] = r['elapsed_ns']
    assert len(rows) == len(times) == len(BLOCKS) * len(COUNTS) * len(ENGINES)
    for engine in ENGINES:
        tak = median(times[b, 'tak', engine] for b in BLOCKS) / 1e6
        print(engine, 'TAK ms', round(tak, 2))
        for ref in ('soa-fllvm', 'soa-fno-llvm'):
            ratios = [geometric_mean(times[b, c, engine] / times[b, c, ref] for c in COUNTS)
                      for b in BLOCKS]
            print('  relative to', ref, *(round(x, 4) for x in estimate(ratios)))


if __name__ == '__main__':
    if sys.argv[1:] == ['--measure']:
        measure()
    else:
        analyze()
