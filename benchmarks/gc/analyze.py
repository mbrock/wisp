"""Read the archived runs, or pass a directory of fresh JSONL files."""
from collections import defaultdict
import gzip
import json
from pathlib import Path
from statistics import geometric_mean, median
import sys

from run import CASES, SUSTAINED


def read(name):
    if len(sys.argv) == 2:
        f = (Path(sys.argv[1]) / f'{name}.jsonl').open()
    else:
        f = gzip.open(Path(__file__).parent / 'raw' / f'{name}.jsonl.gz')
    with f:
        return list(map(json.loads, f))


def report(name, blocks, variants):
    rows = read(name)
    cases = SUSTAINED if name == 'sustained' else CASES
    groups = defaultdict(dict)
    for r in rows:
        key = r['vm'], r['case'], r['variant']
        assert r['iterations'] == cases[r['case']][r['vm']]
        assert r['block'] not in groups[key]
        groups[key][r['block']] = r
    names = sorted({r['case'] for r in rows})
    assert len(names) == (7 if name in ('pilot', 'tune') else len(cases))
    assert len(rows) == len(names) * 2 * blocks * len(variants)
    print(f'\n{name}: {len(rows)} runs. Medians per batch; times in ms, bytes in MiB.')
    print('mode case variant elapsed gc max_pause minor full promoted reserved rss_kib minor_faults')
    for vm in False, True:
        for case in names:
            for variant in variants:
                group = groups[vm, case, variant]
                assert group.keys() == set(range(blocks))
                assert len({r['tape'] for r in group.values()}) == 1
                if variant in ('pressure', 'capacity'):
                    for b, r in group.items():
                        assert r['tape'] == groups[vm, case, 'filter'][b]['tape']
                first = group[0]
                times = [median(r[k] for r in group.values()) / 1e6 for k in ('elapsed_ns', 'gc_ns', 'max_ns')]
                mem = [median(r[k] for r in group.values()) for k in ('rss_kib', 'minor_faults') if k in first]
                print('vm' if vm else 'source', case, variant, *(f'{x:.3f}' for x in times),
                      first['minor'], first['collections'] - first['minor'],
                      *(f'{first[k] / 2**20:.3f}' for k in ('promoted', 'reserved')), *mem)
        if name in ('suite', 'capacity'):
            ordinary = [case for case in names if not case.endswith('-old')]
            for variant in variants:
                ratios = [geometric_mean(groups[vm, c, variant][b]['elapsed_ns'] /
                                         groups[vm, c, 'filter'][b]['elapsed_ns'] for c in ordinary)
                          for b in range(blocks)]
                print('vm' if vm else 'source', variant, 'time / filter, ten cases, median [min,max]:',
                      f'{median(ratios):.3f} [{min(ratios):.3f},{max(ratios):.3f}]')


main = ['base', 'pressure', 'filter', 't256', 't1024']
report('pilot', 4, ['filter', 'n64', 'n256', 'n1024'])
report('tune', 5, ['filter', 'n256', 't64', 't256', 't1024'])
report('suite', 9, main)
report('sustained', 7, ['filter', 't256', 't1024'])
report('capacity', 7, ['filter', 'capacity', 't1024'])
report('memory', 5, ['filter', 'capacity', 't256', 't1024'])
git = read('git')
assert len(git) == len(main) * 22
for variant in main:
    runs = {r['block']: r for r in git if r['variant'] == variant}
    assert runs.keys() == set(range(22))
    assert all(r['answer'] == [138639, 396895, 192, 211458] for r in runs.values())
    profile = runs.pop(0)['source_profile']
    times = [r['source_ns'] / r['jobs'] / 1000 for r in runs.values()]
    print('Git', variant, f'{median(times):.2f} us/job,', profile['collections'], 'collections/batch')
