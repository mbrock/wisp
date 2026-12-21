"""Compare canonical tapes and Arrow files, then transpose offline for compression."""
import hashlib
import json
from pathlib import Path
import struct
import subprocess
import sys
import zlib

import duckdb
import pyarrow.ipc as ipc

from run import CORE


def transpose(tape):
    # tape.zig Header, then raw bytes and words, then columns in pointerTags order.
    byte_count, words = struct.unpack_from('<2I', tape, 40)
    counts = struct.unpack_from('<10I', tape, 56)
    pos = 96 + byte_count + 4 * words
    out = bytearray(tape[:pos])
    for n, fields in zip(counts, (2, 5, 5, 5, 2, 2, 3, 6, 5, 2), strict=True):
        size = 4 * n * fields
        cols = memoryview(tape)[pos:pos + size].cast('I')
        rows = bytearray(size)
        for j in range(fields):
            memoryview(rows).cast('I')[j::fields] = cols[n * j:n * (j + 1)]
        out.extend(rows)
        pos += size
    assert tape[pos:pos + 8] == b'wispins1'
    return bytes(out) + tape[pos:]


def changes(a, b):
    assert len(a) == len(b)
    return {f'changed_{k}B': sum(a[i:i + k] != b[i:i + k] for i in range(0, len(a), k))
            for k in [4, 64, 4096]}


root = Path(sys.argv[1]).resolve()
files = {}
for layout in ['soa', 'aos', 'frames', 'flat']:
    path = root / layout
    path.mkdir(exist_ok=True, parents=True)
    subprocess.run([CORE / 'zig-out/image' / layout / 'bin/heap-image'], cwd=path, check=True)
    for name in ['pipeline.arrow', 'pipeline.tape', 'edited.tape', 'live.tape', 'recopied.tape']:
        value = (path / name).read_bytes()
        if files.setdefault(name, value) != value:
            raise ValueError((layout, name))
        print(json.dumps(dict(layout=layout, file=name, bytes=len(value),
                              sha256=hashlib.sha256(value).hexdigest())))

table = ipc.open_file(files['pipeline.arrow']).read_all()
table.validate(full=True)
con = duckdb.connect(config={'memory_limit': '256MB', 'max_temp_directory_size': '0B', 'threads': 1})
con.register('heap', table)
sql = (CORE / 'arrow.sql').read_text()
con.execute(sql[sql.index('CREATE OR REPLACE VIEW bytes'):])
# Project the nested arrays once instead of correlating the wide heap row
# with each element via FROM ... UNNEST WITH ORDINALITY (DuckDB 1.4).
for tag in ('ktx', 'fun', 'sym', 'v08'):
    con.execute(f'''CREATE OR REPLACE VIEW {tag} AS
        SELECT row_idx, object.* FROM (
            SELECT (generate_subscripts({tag}, 1) - 1)::UINTEGER AS row_idx,
                   unnest({tag}) AS object FROM heap)''')
print(json.dumps(dict(symbols=con.execute('SELECT count(*) FROM symbol').fetchone()[0],
                      frames=con.execute('SELECT count(*) FROM ktx').fetchone()[0],
                      top=con.execute('''SELECT s.name, count(*) AS uses FROM ktx k
                        JOIN fun f ON word_tag(k.fun)=23 AND word_idx(k.fun)=f.row_idx
                        JOIN symbol s ON word_tag(f.sym)=22 AND word_idx(f.sym)=s.row_idx
                        GROUP BY 1 ORDER BY 2 DESC, 1 LIMIT 5''').fetchall())))
for order, transform in [('columns', bytes), ('rows', transpose)]:
    for first, second in [('pipeline.tape', 'edited.tape'), ('live.tape', 'recopied.tape')]:
        a, b = transform(files[first]), transform(files[second])
        print(json.dumps(dict(order=order, source=first, target=second, bytes=len(a),
                              zlib6=len(zlib.compress(a, 6)), **changes(a, b))))
