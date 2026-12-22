"""Compare separate host evaluations to a single Wisp loop on each VM."""
import json
from pathlib import Path
from random import Random
from statistics import median
from subprocess import check_output
import sys

HERE = Path(__file__).resolve().parent
WORK = HERE.parents[2] / '.amp/in/orb-backup/plans'
CASES = {'router-hit': 3200, 'router-miss': 5000, 'let-closure': 5000, 'effect-deep': 1200}
MODES = ['before', 'after', 'old-batch', 'batch']
BLOCKS = range(12)
COUNTERS = ['function_calls', 'continuation_captures', 'continuation_calls', 'gc_count',
            'bytecode_entries', 'bytecode_exits', 'bytecode_plans', 'bytecode_peak_capacity']


def measure():
    rng = Random(739)
    for block in [-1, *BLOCKS]:
        for case in rng.sample(list(CASES), len(CASES)):
            for mode in rng.sample(MODES, len(MODES)):
                suffix = 'profile' if block == -1 else 'plain'
                exe = WORK / f'{mode}-{suffix}'
                row = json.loads(check_output([exe, case, str(CASES[case])]))
                assert row['benchmark'] == case and row['iterations'] == CASES[case]
                assert (row['function_calls'] > 0) == (block == -1)
                fields = COUNTERS if block == -1 else ['elapsed_ns']
                print(json.dumps(dict(block=block, case=case, mode=mode, **{k: row[k] for k in fields})))


def analyze():
    for mode in ('before', 'after'):
        rows = list(map(json.loads, (HERE / f'plans-{mode}.jsonl').read_text().splitlines()))
        assert [r['requests'] for r in rows] == list(range(150, 3001, 150))
        assert all(r['pins'] == 1 and r['plans'] >= r['unique'] for r in rows)
        print(mode, {k: sum(r[k] for r in rows) for k in ('plans', 'unique', 'minor', 'full')})
        leaves = json.loads((HERE / f'plans-cpu-{mode}.json').read_text())['leaves']
        print('compiler', sum(v for k, v in leaves.items() if ':bytecode.Compiler.' in k),
              'of', sum(leaves.values()) - leaves[':(idle)'], 'non-idle leaf hits')
    steady = list(map(json.loads, (HERE / 'plans-steady.jsonl').read_text().splitlines()))
    assert [r['requests'] for r in steady] == [1, 1000, 5000, 10000, 20000, 30000]
    assert all(r['pins'] == 1 and r['externals'] == 8 and r['bytes'] == steady[0]['bytes'] for r in steady)
    print('live Wisp bytes after full GC', steady[-1]['bytes'])
    rows = list(map(json.loads, (HERE / 'plans-native.jsonl').read_text().splitlines()))
    data = {(r['block'], r['case'], r['mode']): r for r in rows}
    assert len(data) == len(rows) == (1 + len(BLOCKS)) * len(CASES) * len(MODES)
    for case, n in CASES.items():
        for before, after in (MODES[:2], MODES[2:]):
            a, b = (data[-1, case, m] for m in (before, after))
            for key in COUNTERS[:3]:
                assert a[key] == b[key], (case, after, key)
            if case.startswith('router-'):
                assert b['continuation_captures'] == 8 * n
            if case == 'effect-deep':
                assert b['continuation_calls'] == n
            x, y = ([data[i, case, m]['elapsed_ns'] / n / 1000 for i in BLOCKS] for m in (before, after))
            print(case, after, 'us', round(median(x), 3), round(median(y), 3),
                  'wins', sum(u > v for u, v in zip(x, y)), 'plans', a['bytecode_plans'], b['bytecode_plans'],
                  'GCs', a['gc_count'], b['gc_count'], 'peak', b['bytecode_peak_capacity'])


if __name__ == '__main__':
    measure() if '--measure' in sys.argv else analyze()
