"""Compare two Linux `wisp serve` builds on the playground's real index route."""
from concurrent.futures import ThreadPoolExecutor
from contextlib import ExitStack, contextmanager
from http.client import HTTPConnection, RemoteDisconnected
import json
from pathlib import Path
import random
from statistics import median
import subprocess
import sys
import time

WEB = Path(__file__).resolve().parents[3] / 'web'
INDEX = (WEB / 'index.html').read_bytes()


@contextmanager
def server(binary, cpu):
    with subprocess.Popen(['taskset', '-c', cpu, Path(binary).resolve(), 'serve', '0', 'static.wisp', 'index.html'],
                          cwd=WEB, stderr=subprocess.PIPE, text=True) as proc:
        try:
            line = proc.stderr.readline()
            assert 'listening' in line, line
            yield int(line.rsplit(':', 1)[1]), Path(f'/proc/{proc.pid}')
        finally:
            proc.terminate()
            _, errors = proc.communicate(timeout=5)
            assert proc.returncode == 0, errors


def get(conn):
    start = time.perf_counter_ns()
    conn.request('GET', '/')
    response = conn.getresponse()
    body = response.read()
    elapsed = time.perf_counter_ns() - start
    assert response.status == 200 and body == INDEX and not response.will_close
    return elapsed / 1000


def clients(stack, port, count):
    group = [HTTPConnection('127.0.0.1', port, timeout=3) for _ in range(count)]
    for conn in group:
        stack.callback(conn.close)
        get(conn)
    return group


def stats(proc):
    fields = dict(line.split(':', 1) for line in (proc / 'status').read_text().splitlines())
    return dict(threads=int(fields['Threads']), rss_kib=int(fields['VmRSS'].split()[0]),
                fds=len(list((proc / 'fd').iterdir())))


def capacity(name, binary, cpu, limit):
    with server(binary, cpu) as (port, proc):
        before = stats(proc)
        with ExitStack() as stack:
            group = clients(stack, port, limit)
            full = stats(proc)
            extra = HTTPConnection('127.0.0.1', port, timeout=3)
            try:
                get(extra)
            except (ConnectionResetError, BrokenPipeError, RemoteDisconnected):
                pass
            else:
                raise AssertionError('connection limit not enforced')
            finally:
                extra.close()
            for conn in reversed(group):
                original = conn.sock
                get(conn)
                assert original is conn.sock
        for _ in range(100):
            after = stats(proc)
            if after['fds'] == full['fds'] - limit:
                break
            time.sleep(.01)
        assert after['fds'] == full['fds'] - limit
        print(json.dumps(dict(driver=name, reused=limit, before=before, full=full, after=after)))


def compare(builds, cpu, active, idle):
    rng = random.Random(518)
    with ExitStack() as stack:
        pool = stack.enter_context(ThreadPoolExecutor(active))
        groups = {}
        for name, binary in builds.items():
            port, _ = stack.enter_context(server(binary, cpu))
            groups[name] = clients(stack, port, idle + active)
        for block in range(-1, 9):
            for name in rng.sample(list(groups), len(groups)):
                start = time.perf_counter()
                jobs = pool.map(lambda c: [get(c) for _ in range(600 // active)], groups[name][idle:])
                times = sorted(t for batch in jobs for t in batch)
                elapsed = time.perf_counter() - start
                if block >= 0:
                    print(json.dumps(dict(driver=name, active=active, idle=idle, block=block,
                                          median_us=median(times), p99_us=times[593], rps=len(times) / elapsed)))
        for group in groups.values():
            for conn in group[:idle]:
                get(conn)  # Fail if a supposedly idle connection expired during timing.


if __name__ == '__main__':
    _, cpu, old, new = sys.argv
    capacity('threaded', old, cpu, 32)
    capacity('evented', new, cpu, 1024)
    for active in (1, 8):
        compare({'threaded': old, 'evented': new}, cpu, active, 0)
    compare({'evented': new}, cpu, 1, 1000)
