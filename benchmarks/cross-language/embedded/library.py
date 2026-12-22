"""Checked native batches, with a separate single-job allocation profile."""
import json
from pathlib import Path
from random import Random
from statistics import median
from subprocess import check_output
import sys

HERE = Path(__file__).resolve().parent
SAMPLES = HERE / 'library-native.jsonl'
CASES = {'stdlib-list': 300, 'append-many': 30, 'string-roundtrip': 100,
         'backquote': 1000, 'router-hit': 3000, 'effect-deep': 1200, 'tak': 5}
SOURCE = {'stdlib-list', 'append-many', 'string-roundtrip'}
BLOCKS = range(12)
COUNTERS = ('function_calls', 'bytecode_exits', 'alloc_ktx', 'alloc_duo', 'v08_bytes')


def measure(before, after):
    rng = Random(773)
    for block in [-1, *BLOCKS]:
        for case in rng.sample(list(CASES), len(CASES)):
            for mode in (['profile'] if block == -1 else ['vm', 'source']):
                if mode == 'source' and case not in SOURCE:
                    continue
                n = 1 if block == -1 else CASES[case]
                for label, directory in rng.sample([('before', before), ('after', after)], 2):
                    exe = Path(directory) / mode / 'bin/wisp-bench'
                    row = json.loads(check_output([exe, case, str(n)]))
                    assert row['benchmark'] == case and row['iterations'] == n
                    assert (row['function_calls'] > 0) == (block == -1)
                    if block == -1:
                        assert row['gc_count'] == 0
                        values = {k: row[k] for k in COUNTERS}
                        values['bytes'] = row['heap_bytes_end'] - row['heap_bytes_start']
                    else:
                        values = {'elapsed_ns': row['elapsed_ns']}
                    print(json.dumps(dict(block=block, case=case, mode=mode, build=label, n=n, **values)))


def analyze():
    steady = list(map(json.loads, (HERE / 'library-steady.jsonl').read_text().splitlines()))
    assert [r['requests'] for r in steady] == [1, 1000, 5000, 10000, 20000, 30000]
    assert all(r['pins'] == 1 and r['externals'] == 8 and r['stdoutChunks'] == 0
               and r['bytes'] == steady[0]['bytes'] for r in steady)
    print('live Wisp bytes', steady[0]['bytes'])
    rows = list(map(json.loads, SAMPLES.read_text().splitlines()))
    data = {(r['block'], r['case'], r['mode'], r['build']): r for r in rows}
    assert len(data) == len(rows) == 2 * (len(CASES) + len(BLOCKS) * (len(CASES) + len(SOURCE)))
    assert all(r['n'] == (1 if r['block'] == -1 else CASES[r['case']]) for r in rows)
    for case, n in CASES.items():
        a, b = (data[-1, case, 'profile', build] for build in ('before', 'after'))
        print(case, 'bytes', a['bytes'], b['bytes'], 'exits', a['bytecode_exits'], b['bytecode_exits'])
        for mode in ('vm', 'source'):
            if mode == 'source' and case not in SOURCE:
                continue
            x, y = ([data[i, case, mode, build]['elapsed_ns'] / n / 1000 for i in BLOCKS]
                    for build in ('before', 'after'))
            print(mode, 'µs', round(median(x), 3), round(median(y), 3),
                  'speedup', round(median(x) / median(y), 2), 'wins', sum(u > v for u, v in zip(x, y)))


if __name__ == '__main__':
    measure(*sys.argv[2:]) if '--measure' in sys.argv else analyze()
