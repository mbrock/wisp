"""One fresh process per case and collector, interleaved within blocks."""
import argparse
import json
from pathlib import Path
import random
import subprocess

WORK = Path('.amp/in/orb-backup/gc')
# Timed repetitions for source and bytecode, then unrelated pinned pairs.
CASES = {
    'tak': (1, 5, 0),
    'diviter': (80, 800, 0),
    'divrec': (80, 800, 0),
    'deriv': (600, 1000, 0),
    'make-closure': (12000, 12000, 0),
    'effect-deep': (300, 300, 0),
    'effect-shallow': (5000, 5000, 0),
    'stdlib-list': (40, 80, 0),
    'router-hit': (320, 1000, 0),
    'router-miss': (420, 1250, 0),
    'diviter-old': (80, 800, 131072),
    'router-hit-old': (320, 1000, 131072),
}
SUSTAINED = {
    'diviter-old': (600, 20000, 131072),
    'router-hit-old': (2200, 8400, 131072),
    'effect-deep': (1200, 1200, 131072),
}


def run(args):
    rng = random.Random(args.seed)
    cases = SUSTAINED if args.sustained else CASES
    jobs = [(vm, name) for vm in ('false', 'true') for name in args.cases or cases]
    for block in range(args.blocks):
        rng.shuffle(jobs)
        for vm, name in jobs:
            case = name.removesuffix('-old')
            counts = cases[name]
            count = counts[int(vm == 'true')]
            for variant in rng.sample(args.variants, len(args.variants)):
                exe = WORK / f'{variant}-{vm}' / 'bench'
                cmd = [exe, case, str(count), '0', str(counts[2])]
                if args.memory:
                    cmd = ['/usr/bin/time', '-f', '%M %R', *cmd]
                proc = subprocess.run(cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE if args.memory else None, check=True)
                r = json.loads(proc.stdout)
                if args.memory:
                    r['rss_kib'], r['minor_faults'] = map(int, proc.stderr.split())
                assert r['benchmark'] == case and r['iterations'] == count
                pauses = r.pop('pauses')
                print(json.dumps(dict(r, block=block, vm=vm == 'true', case=name, variant=variant,
                                      collections=len(pauses), gc_ns=sum(pauses), max_ns=max(pauses, default=0))), flush=True)


if __name__ == '__main__':
    parser = argparse.ArgumentParser()
    parser.add_argument('variants', nargs='+')
    parser.add_argument('--blocks', type=int, default=9)
    parser.add_argument('--seed', type=int, default=481)
    parser.add_argument('--memory', action='store_true')
    group = parser.add_mutually_exclusive_group()
    group.add_argument('--cases', nargs='+', choices=CASES)
    group.add_argument('--sustained', action='store_true')
    run(parser.parse_args())
