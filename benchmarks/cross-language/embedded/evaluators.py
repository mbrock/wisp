"""Check the process-time estimates against the two Wisp benchmark clocks."""
import json
import random
from statistics import median
import subprocess
import sys

from measure import BLOCKS, CORE, COUNTS, HERE, WORK

CASES = ('router-hit', 'router-miss', 'tak')


def measure(nxt):
    engines = {'zig': [CORE / 'zig-out/plain/soa/bin/wisp-bench'],
               'zig-libc': [WORK / 'bench-libc'],
               'cpp': [nxt], 'lowered': [nxt, '--lowered-library']}
    rng = random.Random(705)
    for block in BLOCKS:
        for case in rng.sample(CASES, len(CASES)):
            n = COUNTS[case]['wisp']
            for engine in rng.sample(list(engines), len(engines)):
                cmd = [*engines[engine], case, str(n), str(max(1, n // 10))]
                r = json.loads(subprocess.check_output(cmd))
                assert r['benchmark'] == case and r['iterations'] == n
                if engine in ('cpp', 'lowered'):
                    assert r['checked'] and not r['profile_enabled']
                    assert r['mode'] == ('source' if engine == 'cpp' else 'lowered-library')
                print(json.dumps(dict(block=block, case=case, engine=engine,
                                      count=n, ns=r['elapsed_ns'])), flush=True)


def analyze():
    rows = [json.loads(line) for line in (HERE / 'evaluators.jsonl').read_text().splitlines()]
    times = {(r['block'], r['case'], r['engine']): r['ns'] / r['count'] / 1000 for r in rows}
    assert len(rows) == len(times) == len(BLOCKS) * len(CASES) * 4
    for case in CASES:
        for engine in ('zig', 'zig-libc', 'cpp', 'lowered'):
            print(case, engine, round(median(times[b, case, engine] for b in BLOCKS), 3), 'us')


if __name__ == '__main__':
    if len(sys.argv) == 2:
        measure(sys.argv[1])
    else:
        analyze()
