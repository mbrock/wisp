"""Time complete scripts, then estimate the cost of one more job in the same VM."""
import json
from pathlib import Path
import random
from statistics import median
import subprocess
import sys
from time import perf_counter_ns

HERE = Path(__file__).resolve().parent
ROOT = HERE.parents[2]
CORE = ROOT / 'core'
WORK = ROOT / '.amp/in/orb-backup/embedded'
BLOCKS = range(12)
# Count of additional jobs. Size each batch for its runtime, not for equal iteration counts.
COUNTS = {
    'router-hit':   dict(wisp=600, returns=1500, lua=150000, qjs=50000),
    'router-miss':  dict(wisp=800, returns=2000, lua=150000, qjs=50000),
    'changes-20':   dict(wisp=800, lua=100000, qjs=20000),
    'changes-1000': dict(wisp=16, lua=2000, qjs=400),
    'tak':          dict(wisp=2, lua=60, qjs=20),
}
ENGINES = {
    'router-hit': dict(source=600, vm=8000, plain=12000, lua=150000, qjs=50000, deno=2000000),
    'router-miss': dict(source=800, vm=12000, plain=16000, lua=150000, qjs=50000, deno=3000000),
    'changes-20': dict(source=800, vm=24000, lua=100000, qjs=30000, deno=2000000),
    'changes-1000': dict(source=20, vm=640, lua=2000, qjs=800, deno=50000),
    'pipeline': dict(source=160, vm=2000, lua=10000, qjs=4000, deno=100000),
    'fields': dict(source=140, vm=1500, lua=5000, qjs=5000, deno=30000),
    'tak': dict(source=2, vm=20, lua=60, qjs=30, deno=400),
}
EXPECTED = {'router-hit': 'alice', 'router-miss': 'not-found', 'tak': '7',
            'changes-20': '1044 307 4 360', 'changes-1000': '138639 396895 192 211458',
            'pipeline': '66', 'fields': ' '.join(['a'] * 63 + ['bc'] * 65)}


def program(case, engine, count, changes):
    if engine not in ('lua', 'qjs', 'deno'):
        if case.startswith('changes'):
            rows = ' '.join(f'({a} {d})' for a, d in changes)
            code = f"(defvar *changes* '({rows}))\n" + (HERE / 'changes.wisp').read_text()
            call = f'(refresh {count})'
        elif case == 'tak':
            code = (CORE / 'lisp/benchmarks.wisp').read_text().split(';;; DERIV')[0]
            call = f'(%benchmark-tak {count})'
        elif case in ('pipeline', 'fields'):
            code = (CORE / 'lisp/repo-benchmarks.wisp').read_text().split(';;; Boot-core')[0]
            call = f'(%benchmark-stdlib {count})'
            if case == 'fields':
                code += (HERE / 'fields.wisp').read_text()
                call = f'(join-strings " " (roundtrip {count}))'
        else:
            source = (CORE / 'lisp/repo-benchmarks.wisp').read_text()
            code = source[source.index('(defun %benchmark-match-route'):]
            call = f'(%benchmark-{case} {count})'
            if engine in ('returns', 'plain'):
                code += (HERE / 'return.wisp').read_text()
                call = f'(repeat-search {count} *benchmark-route-{case.split("-")[1]}-input*)'
        return "(set-symbol-function! 'print (fn (x &optional stream) x))\n" + code + '\n' + call

    lua = engine == 'lua'
    if case == 'tak':
        if lua:
            code = '''local function tak(x, y, z)
    if not (y < x) then return z end
    return tak(tak(x-1,y,z), tak(y-1,z,x), tak(z-1,x,y))
end'''
        else:
            js = (HERE.parent / 'javascript.js').read_text()
            code = js[js.index('function tak('):js.index('function deriv(')]
        call = 'tak(18,12,6)'
    elif case in ('pipeline', 'fields'):
        code = (HERE / f'{case}.{"lua" if lua else "js"}').read_text()
        call = f'{case}()'
    else:
        job = case.split('-')[0]
        code = (HERE / f'{job}.{"lua" if lua else "js"}').read_text()
        inputs = {'router-hit': ['GET', 'git', 'alice', 'info', 'refs'],
                  'router-miss': ['DELETE', 'missing', 'resource']}
        data = json.dumps(inputs.get(case, changes))
        if lua:
            code += '\nlocal input = ' + data.replace('[', '{').replace(']', '}')
        else:
            code += '\nconst input = ' + data + ';'
        call = 'route(input)' if job == 'router' else 'summarize(input)'
    if lua:
        return f'''{code}
local result
for i = 1, {count} do result = {call} end
print(type(result) == 'table' and table.concat(result, ' ') or result)
'''
    if engine == 'deno':
        # Make each result escape. Time the second half as a separate JIT-warm check.
        return f'''{code}
const results = new Array(16);
function batch(n) {{
  for (let i = 0; i < n; i++) results[i & 15] = {call};
}}
batch({count // 2});
const start = performance.now();
batch({count - count // 2});
const elapsed = performance.now() - start;
const result = results[{(count - count // 2 - 1) & 15}];
console.log(Math.round(elapsed * 1e6));
console.log(Array.isArray(result) ? result.join(' ') : result);
'''
    return f'''{code}
let result;
for (let i = 0; i < {count}; i++) result = {call};
print(Array.isArray(result) ? result.join(' ') : result);
'''


def measure(counts=COUNTS):
    changes = [list(map(int, line.split())) for line in (WORK / 'changes.txt').read_text().splitlines()]
    assert len(changes) == 1000
    commands = {}
    for case, engines in counts.items():
        for engine, n in engines.items():
            runtime = 'deno' if engine == 'jitless' else engine
            for count in (1, n + 1):
                ext = {'lua': 'lua', 'qjs': 'js', 'deno': 'js'}.get(runtime, 'wisp')
                script = WORK / f'{case}-{runtime}-{count}.{ext}'
                script.write_text(program(case, runtime, count, changes[:20] if case == 'changes-20' else changes))
                if runtime == 'deno':
                    cmd = ['deno', 'run']
                    if engine == 'jitless':
                        cmd.append('--v8-flags=--jitless')
                elif engine in ('vm', 'plain', 'source'):
                    mode = 'source' if engine == 'source' else 'vm'
                    cmd = [WORK.parent / 'engines' / mode / 'core/zig-out/bin/wisp', 'run']
                elif ext == 'wisp':
                    build = engine if engine.startswith('bc-') else 'control'
                    cmd = [CORE / 'zig-out' / build / 'bin/wisp', 'run']
                else:
                    cmd = [engine]
                commands[case, engine, count] = [*cmd, script]

    rng = random.Random(906)
    for block in BLOCKS:
        for case in rng.sample(list(counts), len(counts)):
            keys = [key for key in commands if key[0] == case]
            rng.shuffle(keys)
            for position, key in enumerate(keys):
                _, engine, count = key
                cmd = commands[key]
                start = perf_counter_ns()
                output = subprocess.check_output(cmd)
                elapsed = perf_counter_ns() - start
                result = output.decode().strip().lower()
                extra = {}
                if engine in ('deno', 'jitless'):
                    warm, result = result.split('\n')
                    if count > 1:
                        extra['warm_ns'] = int(warm)
                elif engine not in ('lua', 'qjs'):
                    result = result.removeprefix('(').removesuffix(')').strip('"')
                if result != EXPECTED[case]:
                    raise ValueError((key, result))
                print(json.dumps(dict(block=block, position=position, case=case, engine=engine,
                                      count=count, ns=elapsed, result=result, **extra)), flush=True)


def analyze(counts=COUNTS, filename='scripts.jsonl'):
    rows = [json.loads(line) for line in (HERE / filename).read_text().splitlines()]
    t = {(r['block'], r['case'], r['engine'], r['count']): r['ns'] for r in rows}
    assert len(rows) == len(t) == 2 * len(BLOCKS) * sum(map(len, counts.values()))
    assert all(r['result'] == EXPECTED[r['case']] and r['ns'] > 0 for r in rows)
    print('case engine single_ms incremental_us [min, max]')
    for case, engines in counts.items():
        for engine, n in engines.items():
            single = [t[b, case, engine, 1] for b in BLOCKS]
            per_job = [(t[b, case, engine, n+1] - single[b]) / n / 1000 for b in BLOCKS]
            print(case, engine, round(median(single)/1e6, 3), round(median(per_job), 3),
                  [round(f(per_job), 3) for f in (min, max)])
            if engine in ('deno', 'jitless'):
                warm = [r['warm_ns'] / (n // 2 + 1) / 1000 for r in rows
                        if r['case'] == case and r['engine'] == engine and r['count'] == n + 1]
                assert len(warm) == len(BLOCKS) and min(warm) > 0
                print(case, engine, 'warm µs', round(median(warm), 4))


if __name__ == '__main__':
    counts = COUNTS
    filename = 'scripts.jsonl'
    if '--engines' in sys.argv:
        counts = ENGINES
        filename = 'engines.jsonl'
    elif '--jit' in sys.argv:
        counts = {case: dict.fromkeys(('deno', 'jitless'), ENGINES[case]['deno'])
                  for case in ('changes-1000', 'router-hit', 'fields')}
        filename = 'engines-jit.jsonl'
    elif '--effects' in sys.argv:
        batch = {'changes-20': 12000, 'changes-1000': 320, 'router-hit': 3200,
                 'router-miss': 5000, 'tak': 12}
        counts = {case: {'bc-fx-source': sizes['wisp'], 'bc-vm': batch[case],
                         'bc-fast': batch[case], 'bc-fx': batch[case],
                         'lua': sizes['lua'], 'qjs': sizes['qjs']}
                  for case, sizes in COUNTS.items()}
        filename = 'effects.jsonl'
    elif '--nursery' in sys.argv:
        # Give the faster VM enough work to amortize process startup noise.
        batch = {'changes-20': 12000, 'changes-1000': 320, 'router-hit': 1600,
                 'router-miss': 2000, 'tak': 12}
        counts = {case: {'bc-source': sizes['wisp'], 'bc-full': batch[case], 'bc-vm': batch[case],
                         'lua': sizes['lua'], 'qjs': sizes['qjs']}
                  for case, sizes in COUNTS.items()}
        filename = 'nursery.jsonl'
    elif '--bytecode' in sys.argv:
        counts = {case: {'bc-source': sizes['wisp'], 'bc-vm': sizes['wisp'],
                         'lua': sizes['lua'], 'qjs': sizes['qjs']}
                  for case, sizes in COUNTS.items()}
        filename = 'bytecode.jsonl'
    if '--measure' in sys.argv:
        measure(counts)
    else:
        analyze(counts, filename)
