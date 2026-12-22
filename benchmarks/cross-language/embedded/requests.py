"""One sequential keep-alive client. Check the full response outside the timer."""
import csv
from http.client import HTTPConnection
from math import ceil
from pathlib import Path
import random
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
BLOCKS = 20
REPEATS = 50


def measure():
    bodies = {path: (WEB / (path[1:] or 'index.html')).read_bytes() for path in TYPES}
    clients = {name: HTTPConnection('127.0.0.1', port, timeout=5) for name, port in PORTS.items()}
    rng = random.Random(4651)
    writer = csv.writer(sys.stdout, lineterminator='\n')
    writer.writerow(['block', 'engine', 'path', 'ns'])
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
                    writer.writerow([block, engine, path, elapsed])
    if 'bc-fx-route' in clients:
        client = clients['bc-fx-route']
        client.request('GET', '/nonexistent')
        response = client.getresponse()
        assert response.status == 404 and response.read() == b'no route'


def analyze(filename):
    with (HERE / filename).open() as f:
        rows = list(csv.DictReader(f))
    assert len(rows) == BLOCKS * len(PORTS) * len(TYPES) * REPEATS
    print(filename, 'server path p50_ms p95_ms p99_ms max_ms')
    for engine in PORTS:
        for path in [*TYPES, 'all']:
            times = sorted(int(r['ns']) / 1e6 for r in rows if r['engine'] == engine and path in (r['path'], 'all'))
            assert len(times) == BLOCKS * REPEATS * (len(TYPES) if path == 'all' else 1)
            print(engine, path, *(round(times[ceil(len(times) * p) - 1], 3) for p in (.5, .95, .99, 1)))


if __name__ == '__main__':
    if '--measure' in sys.argv:
        measure()
    elif '--nursery' in sys.argv:
        analyze('nursery-requests.csv')
        analyze('nursery-repeat.csv')
    elif '--effects' in sys.argv:
        analyze('effects-requests.csv')
        analyze('effects-repeat.csv')
    else:
        analyze('requests.csv')
