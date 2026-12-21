"""Whole-process software counters. Use differences to remove fixed startup costs."""
import json
from pathlib import Path
import subprocess
import sys

from run import CORE

path = Path(sys.argv[1])
for case, count in [('call-1', 20000), ('effect-deep', 100), ('router-hit', 100), ('stdlib-list', 20)]:
    for layout in ['soa', 'aos', 'frames', 'flat']:
        for n in [count, 2 * count]:
            cmd = ['valgrind', '--quiet', '--tool=cachegrind', '--cache-sim=yes',
                   '--branch-sim=yes', '--I1=32768,8,64', '--D1=49152,12,64',
                   '--LL=58720256,14,64', f'--cachegrind-out-file={path}',
                   CORE / 'zig-out/cache' / layout / 'bin/wisp-bench', case, str(n), '0']
            subprocess.run(cmd, check=True, stdout=subprocess.DEVNULL)
            lines = path.read_text().splitlines()
            events = next(l for l in lines if l.startswith('events:')).split()[1:]
            counts = next(l for l in lines if l.startswith('summary:')).split()[1:]
            print(json.dumps(dict(benchmark=case, layout=layout, iterations=n,
                                  **dict(zip(events, map(int, counts), strict=True)))), flush=True)
