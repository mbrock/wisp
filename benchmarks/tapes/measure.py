"""Same tapes and compressor settings across transforms. Include all per-column tags."""

import csv
import lzma
import sys
import zlib
from pathlib import Path
from time import perf_counter

import brotli
from packing import MODES, layout, transform

out = csv.writer(sys.stdout, lineterminator="\n")
out.writerow(["name", "bytes", "codec", "transform", "packed", "pack_ms", "unpack_ms"])
for file in sorted(Path(sys.argv[1]).glob("*.tape")):
    tape = file.read_bytes()
    layout(tape)
    for codec, compress, decompress in [
        ("deflate", zlib.compress, zlib.decompress),
        ("br6", lambda x: brotli.compress(x, quality=6), brotli.decompress),
        ("xz5", lambda x: lzma.compress(x, preset=5), lzma.decompress),
    ]:
        for i, name in enumerate(MODES):
            start = perf_counter()
            b = compress(transform(tape, i))
            mid = perf_counter()
            recovered = transform(decompress(b), i, True)
            done = perf_counter()
            if tape != recovered:
                raise ValueError((file, name))
            out.writerow(
                [
                    file.stem,
                    len(tape),
                    codec,
                    name,
                    len(b),
                    round(1000 * (mid - start), 2),
                    round(1000 * (done - mid), 2),
                ]
            )
