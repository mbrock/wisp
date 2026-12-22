"""Time the same parsed Wisp invocation on native Zig and the Deno server's Wasm module."""
import json
import random
import re
from statistics import median
import subprocess
import sys

from measure import ENGINES, EXPECTED, HERE, ROOT, WORK, program

BUILDS = WORK.parent / 'engines'
BLOCKS = range(10)
CASES = {case: (sizes['vm'] // 2, max(1, sizes['source'] // 2)) for case, sizes in ENGINES.items()}
CASES.update(literal=(6000, 400), parameter=(3000, 200))


def routes():
    # Use the actual matcher without loading Deno's URL, Request or Response objects.
    http = (ROOT / 'core/lisp/routes.wisp').read_text()
    dev = (ROOT / 'web/static.wisp').read_text()
    patterns = re.findall(r'^\(defroute (\("GET" .*?\))\s+\(serve-file ', dev, re.M)
    assert len(patterns) == dev.count('(defroute ') and patterns[0] == '("GET" "")'
    return '\n'.join([
        "(set-symbol-function! 'print (fn (x &optional stream) x))",
        http[http.index('(defun string-drop'):http.index('(defun parse-request')],
        http[http.index('(defvar *routes*'):http.index('(defun route-request')],
        '(defvar *response* (vector nil))',
        '(defroute ("GET" "things" id) (vector-set! *response* 0 id))',
        *(f'(defroute {p} (vector-set! *response* 0 {i}))' for i, p in enumerate(patterns)),
        '''(defun dispatch (n path)
             (let ((answer (handle (%dispatch *routes* "GET" path nil) (:respond (v k) v))))
               (if (eq? n 1) (vector-get answer 0) (dispatch (- n 1) path))))''',
    ])


def invocation(case, n, changes):
    if case in ('literal', 'parameter'):
        path, expected = ('/', '0') if case == 'literal' else ('/things/alice', '"alice"')
        return routes(), f'(if (equal? (dispatch {n} "{path}") {expected}) 1 0)'
    src = program(case, 'vm', n, changes[:20] if case == 'changes-20' else changes)
    setup, call = src.rsplit('\n', 1)
    expected = EXPECTED[case]
    if case.startswith('changes'):
        expected = f"'({expected})"
    elif case == 'router-hit':
        expected = "'(\"alice\")"
    elif case == 'router-miss':
        expected = "'not-found"
    elif case == 'fields':
        expected = json.dumps(expected)
    return setup, f'(if (equal? {call} {expected}) 1 0)'


def measure():
    changes = [list(map(int, line.split())) for line in (WORK / 'changes.txt').read_text().splitlines()]
    assert len(changes) == 1000
    rng = random.Random(1024)
    for index, mode in enumerate(('vm', 'source')):
        build = BUILDS / mode
        cmd = ['deno', 'run', '--allow-read', HERE / 'host.mjs', build / 'core/zig-out/bin/wisp.wasm']
        with subprocess.Popen(cmd, text=True, stdin=subprocess.PIPE, stdout=subprocess.PIPE) as wasm:
            # Discard a complete pass to let V8 tier up across the different workloads.
            for block in [-1, *BLOCKS]:
                for case in rng.sample(list(CASES), len(CASES)):
                    n = CASES[case][index]
                    setup, batch = invocation(case, n, changes)
                    _, warm = invocation(case, max(1, n // 5), changes)
                    args = [f'(do {setup}\n1)', warm, batch]
                    for host in rng.sample(['native', 'wasm'], 2):
                        if host == 'wasm':
                            print(json.dumps(args), file=wasm.stdin, flush=True)
                            ns = int(wasm.stdout.readline())
                        else:
                            ns = int(subprocess.check_output([build / 'host', *args]))
                        if block >= 0:
                            print(json.dumps(dict(block=block, case=case, mode=mode, host=host,
                                                  n=n, ns=ns)), flush=True)
            wasm.stdin.close()
            assert wasm.wait() == 0


def analyze():
    rows = list(map(json.loads, (HERE / 'hosts.jsonl').read_text().splitlines()))
    t = {(r['mode'], r['case'], r['host'], r['block']): r['ns'] / r['n'] / 1000 for r in rows}
    assert len(t) == len(rows) == 4 * len(BLOCKS) * len(CASES)
    assert all(r['ns'] > 0 and r['n'] == CASES[r['case']][int(r['mode'] == 'source')] for r in rows)
    for mode in ('vm', 'source'):
        for case in CASES:
            x, y = ([t[mode, case, host, i] for i in BLOCKS] for host in ('native', 'wasm'))
            print(mode, case, 'native/wasm µs', round(median(x), 3), round(median(y), 3),
                  'ratio', round(median(y) / median(x), 2), 'native wins', sum(a < b for a, b in zip(x, y)))


if __name__ == '__main__':
    measure() if '--measure' in sys.argv else analyze()
