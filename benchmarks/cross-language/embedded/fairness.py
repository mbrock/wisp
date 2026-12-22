"""Time a cheap request after a CPU-bound route has actually entered Lisp."""
from http.client import HTTPConnection
import json
from pathlib import Path
import random
import subprocess
import sys
import tempfile
from time import perf_counter_ns

APP = '''
(defvar *busy* nil)
(defun count-down (n acc)
  (if (< n 1) acc (count-down (- n 1) (+ acc 1))))
(defroute ("GET" "work" id)
  (set! *busy* t)
  (print "entered")
  (let ((answer (count-down COUNT 0)))
    (set! *busy* nil)
    (print "finished")
    (set-response-body! (if (eq? answer COUNT) (request-path) "wrong"))))
(defroute ("GET" "ping") (set-response-body! (if *busy* "busy" "idle")))
'''


def receive(client):
    response = client.getresponse()
    body = response.read()
    assert response.status == 200, (response.status, body)
    return body


def measure(exe, app, cpu, case):
    with subprocess.Popen(['taskset', '-c', cpu, exe, 'serve', '0', app],
                          stderr=subprocess.PIPE, text=True) as server:
        try:
            line = server.stderr.readline()
            assert 'listening' in line, line
            port = int(line.rsplit(':', 1)[1])
            count = 4 if case == 'burst' else 1
            ping, *workers = [HTTPConnection('127.0.0.1', port, timeout=6) for _ in range(count + 1)]
            for client in [ping, *workers]:
                client.request('GET', '/ping')
                assert receive(client) == b'idle'
            start = perf_counter_ns()
            for i, work in enumerate(workers):
                work.request('GET', f'/work/{i}')
            result = dict(case=case)
            if case == 'probe':
                assert 'entered' in server.stderr.readline()
                sent = perf_counter_ns()
                ping.request('GET', '/ping')
                state = receive(ping)
                result['ping_us'] = (perf_counter_ns() - sent) / 1000
                assert state in (b'busy', b'idle')
                result['overlap'] = state == b'busy'
            for i, work in enumerate(workers):
                assert receive(work) == f'/work/{i}'.encode()
            result['work_us'] = (perf_counter_ns() - start) / 1000
            if case == 'burst':
                events = [server.stderr.readline() for _ in range(2 * count)]
                assert sum('entered' in line for line in events) == count
                result['started_before_first_finish'] = next(i for i, line in enumerate(events) if 'finished' in line)
            for work in workers:
                work.close()
            ping.close()
            return result
        finally:
            server.terminate()
            _, errors = server.communicate(timeout=5)
            assert server.returncode == 0, errors


if __name__ == '__main__':
    _, cpu, count, *builds = sys.argv
    rng = random.Random(611)
    with tempfile.TemporaryDirectory() as tmp:
        app = Path(tmp) / 'app.wisp'
        app.write_text(APP.replace('COUNT', str(int(count))))
        for block in range(21):
            cases = [(exe, case) for exe in builds for case in ('solo', 'probe', 'burst')]
            for exe, case in rng.sample(cases, len(cases)):
                print(json.dumps(dict(block=block, iterations=int(count), build=Path(exe).name,
                                      **measure(exe, app, cpu, case))), flush=True)
