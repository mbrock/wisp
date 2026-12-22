"""Exercise `wisp serve` over real loopback sockets, with no Deno dependencies."""
from contextlib import ExitStack
from http.client import HTTPConnection, HTTPResponse, parse_headers
from pathlib import Path
from select import select
import socket
import subprocess
import sys
import tempfile
from threading import Thread
import time


APP = '''
(defvar *sleeping* nil)
(defroute ("GET" "slow" id)
  (set! *sleeping* t)
  (sleep-ms 500)
  (set! *sleeping* nil)
  (set-response-body! (string-append (request-path) ":" id)))
(defroute ("GET" "state") (set-response-body! (if *sleeping* "parked" "idle")))
(defroute ("GET" "late") (sleep-ms 30000) (set-response-body! "late"))
(defroute ("POST" "echo" id)
  (add-header! "x-query" (request-query-string))
  (add-header! "x-id" id)
  (add-header! "x-client" (or (request-header "X-client") "missing"))
  (set-response-body! (request-body)))
(defroute ("HEAD" "file") (serve-file "asset" "application/octet-stream"))
(defroute ("GET" "file") (serve-file "asset" "application/octet-stream"))
(defroute ("GET" "engine")
  (let* ((deck (make-deck 64))
         (task (spawn! deck (fn () (perform! :asset)))))
    (assert (eq? :blocked (pump! deck 0 100)))
    (let ((claim (claim-operation! task)))
      (assert (eq? :asset (operation-request claim)))
      (complete-operation! claim (asset-bytes *assets* "asset"))
      (assert (not (complete-operation! claim "duplicate"))))
    (assert (eq? :done (pump! deck 0 100)))
    (set-response-body! (engine-value task))))
(defroute ("GET" "large") (serve-file "large" "application/octet-stream"))
(defroute ("GET" "denied") (serve-file "other" "text/plain"))
(defroute ("GET" "empty") (set-response-status! 204))
(defroute ("POST" "empty") (set-response-status! 204))
(defroute ("GET" "bad") (add-header! "Content-Length" "100"))
(defun spin () (spin))
(defvar *spinning* nil)
(defroute ("GET" "spin") (set! *spinning* t) (spin))
(defroute ("GET" "progress") (set-response-body! (if *spinning* "running" "idle")))
(defroute ("GET" "print") (print (list "printed" 1)) (set-response-body! "ok"))
(defroute ("GET" "broken") (no-such-function "a\nb"))
'''


def check(addr, data, stack):
    def client():
        conn = HTTPConnection(*addr, timeout=8)
        stack.callback(conn.close)
        return conn

    def receive(conn, status, expected):
        res = conn.getresponse()
        body = res.read()
        assert (res.status, body) == (status, expected), (res.status, body[:80])
        return res

    slow, fast = client(), client()
    slow.request('GET', '/slow/a%2Fb')
    for _ in range(100):
        fast.request('GET', '/state')
        if fast.getresponse().read() == b'parked':
            break
        time.sleep(.001)
    else:
        raise AssertionError('other admissions blocked during sleep')
    fast.request('GET', '/file')
    receive(fast, 200, data)
    fast.request('GET', '/engine')
    receive(fast, 200, data)
    receive(slow, 200, b'/slow/a%2Fb:a%2Fb')
    slow.close()

    original = fast.sock
    max_body = bytes(range(256)) * 4096
    for chunked in (False, True):
        fast.request('POST', '/echo/A?x=1?y', iter([max_body[:3], max_body[3:]]) if chunked else max_body,
                     {'x-CLIENT': 'yes'}, encode_chunked=chunked)
        response = receive(fast, 200, max_body)
        assert [response.getheader(k) for k in ('x-query', 'x-id', 'x-client')] == ['x=1?y', 'A', 'yes']
    fast.request('POST', '/echo/B')
    assert receive(fast, 200, b'').getheader('x-client') == 'missing'
    fast.request('HEAD', '/file')
    assert int(receive(fast, 200, b'').getheader('content-length')) == len(data)
    for path, status, body in [('/missing', 404, b'no route'), ('/denied', 500, b'Internal Server Error'),
                               ('/bad', 500, b'Internal Server Error'), ('/print', 200, b'ok'),
                               ('/broken?secret', 500, b'Internal Server Error'), ('/file', 200, data)]:
        fast.request('GET', path)
        receive(fast, status, body)
        assert fast.sock is original
    fast.request('GET', '/empty')
    assert receive(fast, 204, b'').getheader('content-length') is None
    fast.close()

    with socket.create_connection(addr, timeout=3) as s:
        s.sendall(b'POST /empty HTTP/1.1\r\nHost: test\r\nContent-Length: 1\r\n\r\nx')
        res = HTTPResponse(s)
        res.begin()
        assert res.status == 204 and res.will_close and res.read() == b''
        assert s.recv(1) == b''

    large = client()
    large.request('POST', '/echo/x', iter([max_body, b'x']), encode_chunked=True)
    receive(large, 413, b'')

    for headers, status in [(b'Content-Length: 1048577', 413), (b'Expect: unknown', 417),
                            (b'Host: duplicate', 400), (b'X: 1\r\n' * 64, 431),
                            (b'Transfer-Encoding: chunked\r\n\r\n1\r\nx!\r\n0', 400),
                            (b'Transfer-Encoding: chunked\r\nContent-Length: 1', 400)]:
        with socket.create_connection(addr, timeout=3) as s:
            s.sendall(b'POST /echo/x HTTP/1.1\r\nHost: test\r\n' + headers + b'\r\n\r\n')
            res = HTTPResponse(s)
            res.begin()
            assert res.status == status and res.will_close, (headers, res.status)
            res.close()

    # Split the head, chunk size, data and CRLF. Keep one buffered reader for
    # all three replies: the last request must not overtake the sleeping one.
    with socket.create_connection(addr, timeout=3) as s, s.makefile('rb') as f:
        s.sendall(b'POST /echo/x HTTP/1.1\r\nHost: test\r\nExpect: 100-continue\r\n')
        s.sendall(b'Transfer-Encoding: chunked\r\n\r\n')
        assert f.readline() == b'HTTP/1.1 100 Continue\r\n' and f.readline() == b'\r\n'
        for part in (b'0', b'3;x=y\r', b'\nx\0', b'y\r', b'\n0\r\nX-End: ok\r\n'):
            s.sendall(part)
            time.sleep(.005)
        s.sendall(b'\r\nGET /slow/b HTTP/1.1\r\nHost: test\r\n\r\nGET /state HTTP/1.1\r\nHost: test\r\n\r\n')
        s.shutdown(socket.SHUT_WR)
        for expected in (b'x\0y', b'/slow/b:b', b'idle'):
            assert f.readline() == b'HTTP/1.1 200 OK\r\n'
            assert f.read(int(parse_headers(f)['Content-Length'])) == expected
        assert f.read() == b''

    # Each chunked request reserves 1 MiB before the 100 response. At the
    # byte limit reject the next upload without asking it to send its body.
    with ExitStack() as uploads:
        for i in range(33):
            s = uploads.enter_context(socket.create_connection(addr, timeout=3))
            s.sendall(b'POST /echo/x HTTP/1.1\r\nHost: test\r\nExpect: 100-continue\r\n'
                      b'Transfer-Encoding: chunked\r\n\r\n')
            f = uploads.enter_context(s.makefile('rb'))
            assert f.readline().split()[1] == (b'100' if i < 32 else b'503')
            parse_headers(f)
        fast.request('GET', '/state')
        receive(fast, 200, b'idle')

    # Slow uploads and readers must not occupy evaluator or file workers.
    clients = [client() for _ in range(64)]
    for conn in clients:
        conn.request('GET', '/state')
        receive(conn, 200, b'idle')
        conn.request('POST', '/echo/x', b'x', {'Content-Length': '2'})
    with ExitStack() as readers:
        for _ in range(6):
            s = readers.enter_context(socket.socket())
            s.setsockopt(socket.SOL_SOCKET, socket.SO_RCVBUF, 4096)
            s.settimeout(3)
            s.connect(addr)
            s.sendall(b'GET /large HTTP/1.1\r\nHost: test\r\n\r\n')
            assert s.recv(12, socket.MSG_WAITALL) == b'HTTP/1.1 200'
        fast.request('GET', '/file')
        receive(fast, 200, data)
    for conn in clients:
        conn.send(b'y')
        receive(conn, 200, b'xy')
    for conn in clients:
        conn.request('GET', '/file')
    for conn in clients:
        receive(conn, 200, data)

    # Any one of these can lose the race for the 128th scheduler slot.
    parked = clients + [client() for _ in range(65)]
    for conn in parked:
        conn.request('GET', '/late')
    ready, _, _ = select([c.sock for c in parked], [], [], 3)
    assert len(ready) == 1
    excess = next(c for c in parked if c.sock is ready[0])
    receive(excess, 503, b'')
    for conn in parked:
        if conn is not excess:
            receive(conn, 504, b'')
    fast.request('GET', '/state')
    receive(fast, 200, b'idle')
    # Leave a partial upload, a pending timer, a runaway turn and idle readers
    # live at shutdown.
    clients[0].request('POST', '/echo/x', b'x', {'Content-Length': '99'})
    clients[1].request('GET', '/late')
    clients[2].request('GET', '/state')
    receive(clients[2], 200, b'idle')
    clients[3].request('GET', '/spin')
    # Require both an admission and a file completion before the runaway's
    # five-second deadline. The flag proves it already entered Lisp.
    fast.sock.settimeout(2)
    for _ in range(100):
        fast.request('GET', '/progress')
        if fast.getresponse().read() == b'running':
            break
    else:
        raise AssertionError('CPU-bound route never started')
    fast.request('GET', '/file')
    receive(fast, 200, data)
    assert not select([clients[3].sock], [], [], .05)[0]


with tempfile.TemporaryDirectory() as tmp, ExitStack() as stack:
    app = Path(tmp) / 'test.wisp'
    app.write_text(APP)
    asset = Path(tmp) / 'data'
    data = bytes(range(256)) * 257
    asset.write_bytes(data)
    large = Path(tmp) / 'large'
    large.write_bytes(bytes(4 * 1024 * 1024))
    exe = sys.argv[1] if len(sys.argv) > 1 else Path(__file__).parent / 'zig-out/bin/wisp'
    def serve(port):
        return subprocess.Popen([exe, 'serve', port, app, f'asset={asset}', f'large={large}'],
                                stderr=subprocess.PIPE, text=True)

    server = serve('0')
    log = []
    reader = Thread(target=log.extend, args=(server.stderr,))
    try:
        line = next((line for line in server.stderr if 'listening' in line), None)
        reader.start()
        assert line, 'server failed to listen'
        asset.rename(Path(tmp) / 'original')
        asset.write_bytes(b'replaced')
        port = line.rsplit(':', 1)[1].strip()
        check(('127.0.0.1', int(port)), data, stack)
    finally:
        server.terminate()
        try:
            server.wait(timeout=4)
        except subprocess.TimeoutExpired:
            server.kill()
            server.wait()
            raise
        reader.join()
        assert server.returncode == 0 and 'leaked' not in ''.join(log), ''.join(log[-50:])
    text = ''.join(log)
    for line in ['("printed" 1)', 'GET /broken: ', 'GET /bad: BadHeader', 'GET /spin: Interrupted']:
        assert line in text, (line, text)
    assert 'NO-SUCH-FUNCTION' in text and 'secret' not in text, text

    # Clients still held connections, so the port is in TIME_WAIT. A restart
    # must succeed, but never alongside a live server.
    with serve(port) as again:
        try:
            assert any('listening' in line for line in again.stderr)
            with serve(port) as second:
                assert 'AddressInUse' in second.communicate(timeout=4)[1]
        finally:
            again.terminate()
    print('native HTTP OK')
