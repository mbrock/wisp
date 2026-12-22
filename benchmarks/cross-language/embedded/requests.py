"""One sequential keep-alive client. Check the full response outside the timer."""
import csv
import gzip
from http.client import HTTPConnection
from math import ceil
from pathlib import Path
import random
from statistics import median
import sys
from time import perf_counter_ns

HERE = Path(__file__).resolve().parent
WEB = HERE.parents[2] / 'web'
TYPES = {'/': 'text/html', '/index.js': 'text/javascript', '/demo.wisp': 'application/wisp'}
PORTS = {'wisp': 8765, 'js': 8766}
if '--nursery' in sys.argv:
    PORTS = {'bc-vm': 8765, 'js': 8766, 'bc-source': 8767, 'bc-full': 8768}
elif '--effects' in sys.argv:
    PORTS = {'bc-vm': 8765, 'bc-fx': 8767, 'bc-fx-route': 8768}
elif '--callbacks' in sys.argv:
    PORTS = {'before': 8765, 'js': 8766, 'after': 8767, 'pins': 8768, 'bridge': 8769}
elif '--plans' in sys.argv:
    PORTS = {'before': 8765, 'local': 8766, 'after': 8767}
elif '--library' in sys.argv:
    PORTS = {'before': 8765, 'core': 8766, 'router': 8767, 'after': 8768}
elif '--engines' in sys.argv:
    PORTS = {'vm': 8765, 'js': 8766, 'source': 8767}
elif '--native' in sys.argv:
    PORTS = {'wasm': 8765, 'js': 8766, 'native': 8767}
elif '--trace' in sys.argv:
    PORTS = {'before': 8765, 'after': 8767}
TRACE = ['dispatch', 'resume', 'handler', 'minor', 'full', 'pins'] if '--trace' in sys.argv else []
PAIRED = any(flag in sys.argv for flag in ('--plans', '--library', '--engines', '--native'))
BLOCKS = 80 if TRACE or PAIRED else 20
REPEATS = 50


def measure():
    bodies = {path: (WEB / (path[1:] or 'index.html')).read_bytes() for path in TYPES}
    clients = {name: HTTPConnection('127.0.0.1', port, timeout=5) for name, port in PORTS.items()}
    rng = random.Random(4651)
    writer = csv.writer(sys.stdout, lineterminator='\n')
    writer.writerow(['block', 'engine', 'path', 'ns', *TRACE])
    for block in range(-1, BLOCKS):
        paths = list(TYPES) * REPEATS
        rng.shuffle(paths)
        for engine in rng.sample(list(PORTS), len(PORTS)):
            client = clients[engine]
            for path in paths:
                start = perf_counter_ns()
                client.request('GET', path)
                response = client.getresponse()
                body = response.read()
                elapsed = perf_counter_ns() - start
                assert response.status == 200 and body == bodies[path], (block, engine, path, response.status)
                assert response.getheader('content-type') == TYPES[path]
                assert response.getheader('cache-control') == 'no-store'
                if block >= 0:
                    trace = response.getheader('x-trace').split(',') if TRACE else []
                    assert len(trace) == len(TRACE)
                    writer.writerow([block, engine, path, elapsed, *trace])
    for name, client in clients.items():
        if TRACE or (not {'--engines', '--native'}.intersection(sys.argv) and name not in ('after', 'bc-fx-route')):
            continue
        client.request('GET', '/nonexistent')
        response = client.getresponse()
        assert response.status == 404 and response.read() == b'no route'


def analyze(filename):
    opener = gzip.open if filename.endswith('.gz') else open
    with opener(HERE / filename, 'rt') as f:
        rows = list(csv.DictReader(f))
    assert len(rows) == BLOCKS * len(PORTS) * len(TYPES) * REPEATS
    if PAIRED:
        blocks = {(e, i): [] for e in PORTS for i in range(BLOCKS)}
        for r in rows:
            blocks[r['engine'], int(r['block'])].append(int(r['ns']))
        assert all(len(b) == len(TYPES) * REPEATS for b in blocks.values())
        target = 'native' if '--native' in sys.argv else 'vm' if '--engines' in sys.argv else 'after'
        for control in PORTS.keys() - {target}:
            wins = sum(median(blocks[target, i]) < median(blocks[control, i]) for i in range(BLOCKS))
            print(target, 'faster blocks vs', control, wins, 'of', BLOCKS)
    print(filename, 'server path p50_ms p95_ms p99_ms p99.9_ms max_ms')
    for engine in PORTS:
        for path in [*TYPES, 'all']:
            times = sorted(int(r['ns']) / 1e6 for r in rows if r['engine'] == engine and path in (r['path'], 'all'))
            assert len(times) == BLOCKS * REPEATS * (len(TYPES) if path == 'all' else 1)
            print(engine, path, *(round(times[ceil(len(times) * p) - 1], 3) for p in (.5, .95, .99, .999, 1)))
        if TRACE:
            trace = [{k: int(r[k]) for k in ['ns', *TRACE]} for r in rows if r['engine'] == engine]
            for r in trace:
                r['gc'] = r['minor'] + r['full']
                r['calls'] = r['dispatch'] + r['resume'] - r['gc']
                r['gap'] = r['handler'] - r['dispatch'] - r['resume']
                r['outside'] = r['ns'] - r['handler']
                assert min(r.values()) >= 0
            print('pins', trace[0]['pins'], trace[-1]['pins'], 'GC ms', sum(r['gc'] for r in trace) / 1e6)
            for key in ('minor', 'full'):
                pauses = sorted(r[key] / 1e6 for r in trace if r[key])
                if pauses:
                    print(key, len(pauses), 'p50/max ms', pauses[(len(pauses)-1)//2], pauses[-1])
            tail = sorted(trace, key=lambda r: r['ns'])[-len(trace)//100:]
            for label, group in [('all', trace), ('slowest 1%', tail)]:
                print(label, 'with GC', sum(r['gc'] > 0 for r in group), 'of', len(group), 'mean ms',
                      {k: round(sum(r[k] for r in group)/len(group)/1e6, 4)
                       for k in ('ns', 'gc', 'calls', 'gap', 'outside')})


if __name__ == '__main__':
    if '--measure' in sys.argv:
        measure()
    elif '--nursery' in sys.argv:
        analyze('nursery-requests.csv')
        analyze('nursery-repeat.csv')
    elif '--effects' in sys.argv:
        analyze('effects-requests.csv')
        analyze('effects-repeat.csv')
    elif '--callbacks' in sys.argv:
        analyze('callbacks.csv')
        analyze('callbacks-repeat.csv')
    elif '--plans' in sys.argv:
        analyze('plans-http.csv.gz')
        analyze('plans-repeat.csv.gz')
    elif '--library' in sys.argv:
        analyze('library-http.csv.gz')
        analyze('library-repeat.csv.gz')
    elif '--engines' in sys.argv:
        analyze('engines-http.csv.gz')
        analyze('engines-repeat.csv.gz')
    elif '--native' in sys.argv:
        analyze('native-http.csv.gz')
        analyze('native-repeat.csv.gz')
    elif '--trace' in sys.argv:
        analyze('callbacks-trace.csv')
    else:
        analyze('requests.csv')
