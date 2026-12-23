"""Reversible preprocessing for v0.9.0 tapes. No evaluator or object reconstruction."""

import lzma
import struct
import zlib
from hashlib import sha256

import brotli
import numpy as np

# core/tape.zig Header, core/word.zig pointerTags, core/heap.zig ColEnum
HEADER = struct.Struct("<32s4I8x10I")
WIDTHS = (2, 5, 5, 5, 2, 2, 3, 6, 5, 2)
VERSION = b"wisp tape v0.9.0\n".ljust(32, b"\0")
MODES = ("plain", "planes", "delta", "both", "columns")
POPULATION = 5  # delta + byte planes, Brotli, then XZ
FRAME = struct.Struct(">4sBII32s")


def layout(tape):
    version, _, _, bytes_len, words, *rows = HEADER.unpack_from(tape)
    start = HEADER.size + bytes_len
    sizes = [words] + [n for n, w in zip(rows, WIDTHS) for _ in range(w)]
    end = start + 4 * sum(sizes)
    if version != VERSION or end > len(tape):
        raise ValueError("expected a Wisp v0.9.0 tape")
    if end != len(tape) and (
        tape[end : end + 8] != b"wispins1"
        or end + 16 > len(tape)
        or end + 16 + 8 * struct.unpack_from("<I", tape, end + 8)[0] != len(tape)
    ):
        raise ValueError("bad pins trailer")
    return start, sizes


def words(data, mode, reverse):
    if reverse and mode & 1:
        data = np.frombuffer(data, "u1").reshape(4, -1).T.tobytes()
    values = np.frombuffer(data, "<u4")
    if mode & 2:
        values = (
            np.cumsum(values, dtype="<u4")
            if reverse
            else np.diff(values, prepend=np.uint32(0))
        )
    if not reverse and mode & 1:
        return values.view("u1").reshape(-1, 4).T.tobytes()
    return values.tobytes()


def transform(tape, mode, reverse=False):
    if mode == 0:
        return tape
    if mode < 4:
        # Preserve the original experiment: treat all words, even the pins trailer, as one stream.
        start = HEADER.size + struct.unpack_from("<I", tape, 40)[0]
        return tape[:start] + words(tape[start:], mode, reverse)
    # The per-column control leaves the byte pool and pins intact. Cheap DEFLATE
    # estimates select a transform; the final XZ dictionary spans all columns.
    count = 1 + sum(WIDTHS)
    if reverse:
        methods, tape = tape[:count], tape[count:]
        if any(m > 3 for m in methods):
            raise ValueError("unknown column encoding")
    start, sizes = layout(tape)
    out = bytearray(tape[:start])
    choices = bytearray()
    for i, n in enumerate(sizes):
        end = start + n * 4
        block = tape[start:end]
        if reverse:
            out.extend(words(block, methods[i], True))
        else:
            candidates = [words(block, m, False) for m in range(4)]
            best = min(range(4), key=lambda j: len(zlib.compress(candidates[j], 1)))
            choices.append(best)
            out.extend(candidates[best])
        start = end
    return bytes(choices + out + tape[start:])


def pack(tape, population=False):
    layout(tape)
    if population:
        # Repeated engines give even Brotli's command stream a regular structure.
        mode = POPULATION
        inner = brotli.compress(transform(tape, 3), quality=6)
        if len(inner) > len(tape):
            raise ValueError("population mode needs compressible input")
        body = lzma.compress(inner, preset=5)
    else:
        mode, body = min(
            (
                (i, lzma.compress(transform(tape, i), preset=5))
                for i in range(len(MODES))
            ),
            key=lambda item: len(item[1]),
        )
    return FRAME.pack(b"WTC1", mode, len(tape), len(body), sha256(tape).digest()) + body


def unpack(packet, limit):
    magic, mode, size, length, digest = FRAME.unpack_from(packet)
    if magic != b"WTC1" or mode > POPULATION or size > limit or size < HEADER.size:
        raise ValueError("unknown cassette or tape exceeds output limit")
    decoder = lzma.LZMADecompressor(format=lzma.FORMAT_XZ, memlimit=64 << 20)
    expected = size + (1 + sum(WIDTHS) if mode == 4 else 0)
    data = decoder.decompress(
        packet[FRAME.size : FRAME.size + length], max_length=expected + 1
    )
    if (
        not decoder.eof
        or decoder.unused_data
        or len(data) > expected
        or FRAME.size + length > len(packet)
    ):
        raise ValueError("incomplete or oversized packet")
    if mode == POPULATION:
        decoder = brotli.Decompressor()
        data = decoder.process(data, output_buffer_limit=size + 1)
        if not decoder.is_finished():
            raise ValueError("incomplete or oversized Brotli stream")
        mode = 3
    if len(data) != expected:
        raise ValueError("wrong tape length")
    tape = transform(data, mode, True)
    if sha256(tape).digest() != digest:
        raise ValueError("tape checksum mismatch")
    layout(tape)
    return tape
