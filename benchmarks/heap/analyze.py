"""Validate the experiment, compute paired effects and regenerate report figures."""
from collections import defaultdict
import csv
import json
import math
import random
from statistics import fmean, geometric_mean, median

from run import CASES, HERE

LAYOUTS = ('soa', 'frames', 'flat', 'aos')
MIXED = ('flat', 'duo', 'ktx', 'v32', 'duo-ktx', 'duo-v32', 'ktx-v32', 'duo-ktx-v32', 'aos')
TARGETS = {'native': 'Xeon', 'plain': 'Xeon, no hooks', 'mac': 'Apple ARM', 'wasm': 'Wasm / V8'}


def load(name):
    return [json.loads(line) for line in (HERE / 'raw' / (name + '.jsonl')).read_text().splitlines()]


def quantile(data, p):
    return sorted(data)[math.ceil(p * len(data)) - 1]


def estimate(ratios):
    # A resampling unit is a complete randomized block, not a single invocation.
    logs = [math.log(t) for t in ratios]
    rng = random.Random(127)
    draws = sorted(math.exp(fmean(rng.choices(logs, k=len(logs)))) for _ in range(10000))
    return geometric_mean(ratios), draws[249], draws[9749]


def analyze():
    hashes = {}
    effects = {}
    profiles = load('profile')
    profile = {r['benchmark']: r for r in profiles if r['layout'] == 'soa'}
    for r in profiles:
        for key in r.keys() - {'position', 'layout', 'rss_kib', 'elapsed_ns'}:
            assert r[key] == profile[r['benchmark']][key], (r['benchmark'], key)
    with (HERE / 'cases.csv').open('w', newline='') as output:
        writer = csv.writer(output, lineterminator='\n')
        writer.writerow('target case layout reference wall_ms paired_wall_ratio mutator_ms gc_ms pauses p50_us p95_us max_us alloc_MB_s reserved_B peak_RSS_KiB'.split())
        for name in [*TARGETS, 'specialized', 'reserve', 'mixed', 'confirm']:
            layouts = {'reserve': ('soa', 'reserve-soa', 'aos', 'reserve-aos'),
                       'mixed': MIXED, 'confirm': ('flat', 'duo-ktx-v32', 'aos')}.get(name, LAYOUTS)
            plain = name in ('plain', 'confirm')
            baseline = layouts[0]
            rows = load(name)
            data = {(r['block'], r['benchmark'], r['layout']): r for r in rows}
            blocks = range(1 + max(r['block'] for r in rows))
            assert len(rows) == len(data) == len(blocks) * len(CASES) * len(layouts)
            for r in rows:
                c = r['benchmark']
                assert CASES[c] == r['iterations'] and r['elapsed_ns'] > 0
                if plain:
                    assert (r['heap_bytes_start'], r['heap_bytes_end']) == hashes[c][2:4]
                    continue
                identity = tuple(r[k] for k in ('tape', 'result', 'heap_start', 'heap_end', 'before', 'after'))
                assert hashes.setdefault(c, identity) == identity, (name, c)
                p = profile[c]
                assert len(r['pauses']) == p['gc_count'] and min(r['pauses']) > 0
                assert (r['before'], r['after']) == (p['gc_bytes_before'], p['gc_bytes_after'])
                r['gc'] = sum(r['pauses'])
                r['mut'] = r['elapsed_ns'] - r['gc']
                r['allocated'] = r['heap_end'] - r['heap_start'] + r['before'] - r['after']
                # These cases only allocate pairs, frames, closures and vectors.
                assert r['allocated'] == (8 * (p['alloc_duo'] + p['alloc_v32']) +
                                          20 * (p['alloc_ktx'] + p['alloc_fun']) +
                                          4 * p['v32_words'] + p['v08_bytes'])
                assert r['mut'] > 0 and r['allocated'] > 0
            print(name, len(blocks), 'blocks; ratio [paired 95% bootstrap interval]')
            for layout in layouts:
                ref = layout.removeprefix('reserve-') if name == 'reserve' else baseline
                for c in CASES:
                    samples = [data[b, c, layout] for b in blocks]
                    elapsed = median(r['elapsed_ns'] for r in samples)
                    ratio = median(data[b, c, layout]['elapsed_ns'] / data[b, c, ref]['elapsed_ns'] for b in blocks)
                    fields = [name, c, layout, ref, round(elapsed / 1e6, 3), round(ratio, 4)]
                    if plain:
                        fields += [''] * 8
                    else:
                        pauses = [v for r in samples for v in r['pauses']]
                        fields += [round(median(r[k] for r in samples) / 1e6, 3) for k in ('mut', 'gc')]
                        fields += [len(samples[0]['pauses']), *[round(v / 1000, 2) for v in
                                   (median(pauses), quantile(pauses, .95), max(pauses))],
                                   round(median(1000 * r['allocated'] / r['mut'] for r in samples), 1),
                                   samples[0]['reserved']]
                    writer.writerow([*fields, median(r['rss_kib'] for r in samples)])
                if layout == ref:
                    continue
                for key in (['elapsed_ns'] if plain else ['elapsed_ns', 'mut', 'gc']):
                    ratios = [geometric_mean(data[b, c, layout][key] / data[b, c, ref][key]
                                             for c in CASES) for b in blocks]
                    effects[name, layout, key] = estimate(ratios)
                    print(layout, key, *(round(x, 4) for x in effects[name, layout, key]))
            if name == 'reserve':
                continue
            layout, ref = ('duo-ktx-v32', 'aos') if baseline == 'flat' else ('aos', 'flat')
            paired = [geometric_mean(data[b, c, layout]['elapsed_ns'] / data[b, c, ref]['elapsed_ns']
                                     for c in CASES) for b in blocks]
            print(layout, '/', ref, *(round(x, 4) for x in estimate(paired)))
    original = load('original')
    wall = {(r['block'], r['benchmark'], r['layout']): r['elapsed_ns'] for r in original}
    blocks = range(1 + max(r['block'] for r in original))
    shared = [c for c in CASES if c != 'make-closure']
    assert len(original) == len(wall) == len(blocks) * len(shared) * 4
    for layout in ('soa', 'flat', 'aos'):
        paired = [geometric_mean(wall[b, c, layout] / wall[b, c, 'original'] for c in shared) for b in blocks]
        print(layout, '/ original', *(round(x, 4) for x in estimate(paired)))
    return effects


def kernels():
    grouped = defaultdict(list)
    checks = {}
    for r in load('micro'):
        name = r['benchmark']
        assert checks.setdefault((r['block'], name), (r['check'], r['units'])) == (r['check'], r['units'])
        if name.startswith(('gc-', 'oracle-')):
            name = name.rsplit('-', 1)[0]
        grouped[name, r['layout']].append(r['elapsed_ns'] / r['units'])
    med = {key: median(v) for key, v in grouped.items()}
    print('ns/unit: soa flat aos')
    for name in dict.fromkeys(k[0] for k in med):
        print(name, *(round(med[name, l], 3) for l in ['soa', 'flat', 'aos']))
    print('paired rows / direct columns (per block)')
    for name in ('frame-vector', 'frame-tape', 'frame-all', 'cdr-shuffled', 'sum-shuffled'):
        ratios = [a / b for a, b in zip(grouped[name, 'aos'], grouped[name, 'flat'], strict=True)]
        print(name, *(round(x, 3) for x in estimate(ratios)))
    placement = defaultdict(list)
    for r in load('placement'):
        placement[r['shuffle'], r['both'], r['mixed'], r['width']].append(
            r['elapsed_ns'] / (3 * 2**20 * (1 + r['both'])))
    print('shuffle both mixed: ns/node 32 64 direct')
    for k in sorted({k[:3] for k in placement}):
        print(*k, *(round(median(placement[*k, w]), 3) for w in ('32', '64', 'direct')))
    cg = defaultdict(list)
    for r in load('cache'):
        cg[r['benchmark'], r['layout']].append(r)
    print('Cachegrind deltas: Ir, data refs, D1 misses, mispredicts')
    for (name, layout), (a, b) in cg.items():
        assert a['iterations'] * 2 == b['iterations']
        print(name, layout, *(sum(b[k] - a[k] for k in group) for group in
                              [('Ir',), ('Dr', 'Dw'), ('D1mr', 'D1mw'), ('Bcm', 'Bim')]))
    return med


def charts(effects, med):
    import matplotlib.pyplot as plt
    plt.rcParams.update({'font.size': 10, 'text.color': '#172934', 'axes.labelcolor': '#42545b',
                         'xtick.color': '#42545b', 'ytick.color': '#172934', 'axes.spines.top': False,
                         'axes.spines.right': False, 'axes.spines.left': False, 'axes.spines.bottom': False})
    colors = {'aos': '#00766d', 'flat': '#bb5219', 'frames': '#758499'}
    fig, ax = plt.subplots(figsize=(8.4, 4.5), layout='constrained')
    for i, (layout, label) in enumerate([('aos', 'Rows'), ('flat', 'Direct columns'), ('frames', 'Frame rows only')]):
        for j, target in enumerate(TARGETS):
            avg, lo, hi = effects[target, layout, 'elapsed_ns']
            y = -j + (1 - i) * .22
            ax.plot([lo, hi], [y, y], lw=2, color=colors[layout])
            ax.scatter(avg, y, s=38, color=colors[layout], label=label if j == 0 else None)
    ax.set_yticks(range(0, -len(TARGETS), -1), TARGETS.values())
    ax.axvline(1, color='#444', ls=':')
    ax.set_xlabel('Wall time / stock columns     ·     lower is better')
    ax.tick_params(length=0, pad=8)
    ax.grid(axis='x', alpha=.16)
    ax.legend(loc='lower center', bbox_to_anchor=(.5, 1), ncol=3, frameon=False)
    fig.savefig(HERE / 'evaluator.png', dpi=180)
    fig, ax = plt.subplots(figsize=(8.4, 4.5), layout='constrained')
    cases = {'cdr-shuffled': 'Shuffled list · cdr', 'sum-shuffled': 'Shuffled list · both',
             'sum-copied': 'Copied list · both', 'dfs-copied': 'Copied tree · DFS',
             'frame-hop': 'Frame · hop', 'frame-all': 'Frame · all fields',
             'frame-query': 'Query · scalar', 'frame-vector': 'Query · SIMD', 'frame-tape': 'Tape · write'}
    for i, key in enumerate(cases):
        ratio = med[key, 'aos'] / med[key, 'flat']
        color = colors['flat' if ratio > 1 else 'aos']
        ax.barh(-i, ratio - 1, left=1, color=color, height=.48)
        ax.text(ratio * (1.05 if ratio > 1 else .95), -i, f'{ratio:.2f}×', va='center',
                ha='left' if ratio > 1 else 'right', color=color)
    ax.axvline(1, color='#444', lw=1)
    ax.set_xscale('log', base=2)
    ax.set_xlim(.46, 10)
    ax.set_xticks([.5, 1, 2, 4, 8], ['½', '1', '2', '4', '8'])
    ax.set_yticks(range(0, -len(cases), -1), cases.values())
    ax.tick_params(length=0, pad=6)
    ax.grid(axis='x', alpha=.15)
    ax.set_xlabel('Rows faster     ←     row time / direct column time     →     columns faster')
    fig.savefig(HERE / 'kernels.png', dpi=180)

    samples = defaultdict(list)
    for r in load('native'):
        if r['layout'] == 'soa':
            samples[r['benchmark']].append(sum(r['pauses']) / r['elapsed_ns'])
    order = sorted(samples, key=lambda c: median(samples[c]), reverse=True)
    fig, ax = plt.subplots(figsize=(8.4, 5), layout='constrained')
    for i, c in enumerate(order):
        pct = 100 * median(samples[c])
        ax.barh(-i, pct, color='#385877', height=.58)
        ax.text(pct + 1, -i, f'{pct:.1f}%', va='center')
    ax.set_yticks(range(0, -len(order), -1), order)
    ax.set_xlim(0, 68)
    ax.tick_params(length=0, pad=5)
    ax.grid(axis='x', alpha=.15)
    ax.set_xlabel('Median share of evaluation spent collecting (%)    ·    Xeon, stock columns')
    fig.savefig(HERE / 'gc.png', dpi=180)


if __name__ == '__main__':
    charts(analyze(), kernels())
