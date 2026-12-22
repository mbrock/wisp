"""Exercise `wisp serve` over real loopback sockets, with no Deno dependencies."""
from contextlib import ExitStack
from http.client import HTTPConnection, HTTPResponse
from pathlib import Path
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
(defroute ("GET" "denied") (serve-file "other" "text/plain"))
(defroute ("GET" "empty") (set-response-status! 204))
(defroute ("POST" "empty") (set-response-status! 204))
(defroute ("GET" "bad") (add-header! "Content-Length" "100"))
(defun spin () (spin))
(defroute ("GET" "spin") (spin))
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
                            (b'Transfer-Encoding: chunked\r\nContent-Length: 1', 400)]:
        with socket.create_connection(addr, timeout=3) as s:
            s.sendall(b'POST /echo/x HTTP/1.1\r\nHost: test\r\n' + headers + b'\r\n\r\n')
            res = HTTPResponse(s)
            res.begin()
            assert res.status == status and res.will_close, (headers, res.status)
            res.close()

    late = client()
    late.request('GET', '/late')
    receive(late, 504, b'')
    # Count idle keep-alives too. Each worker can still service its own file I/O.
    clients = [client() for _ in range(32)]
    for conn in clients:
        conn.request('GET', '/state')
        receive(conn, 200, b'idle')
    for conn in clients:
        conn.request('GET', '/file')
    for conn in clients:
        receive(conn, 200, data)
    with socket.create_connection(addr, timeout=3) as excess:
        assert excess.recv(1) == b''
    # Leave a partial upload, a pending timer, a runaway turn and idle readers
    # live at shutdown.
    clients[0].send(b'POST /echo/x HTTP/1.1\r\nHost: test\r\nContent-Length: 99\r\n\r\nx')
    clients[1].request('GET', '/late')
    clients[2].request('GET', '/state')
    receive(clients[2], 200, b'idle')
    clients[3].request('GET', '/spin')
    time.sleep(.1)


with tempfile.TemporaryDirectory() as tmp, ExitStack() as stack:
    app = Path(tmp) / 'test.wisp'
    app.write_text(APP)
    asset = Path(tmp) / 'data'
    data = bytes(range(256)) * 257
    asset.write_bytes(data)
    exe = sys.argv[1] if len(sys.argv) > 1 else Path(__file__).parent / 'zig-out/bin/wisp'
    def serve(port):
        return subprocess.Popen([exe, 'serve', port, app, f'asset={asset}'], stderr=subprocess.PIPE, text=True)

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
            assert 'listening' in again.stderr.readline()
            with serve(port) as second:
                assert 'AddressInUse' in second.communicate(timeout=4)[1]
        finally:
            again.terminate()
    print('native HTTP OK')
