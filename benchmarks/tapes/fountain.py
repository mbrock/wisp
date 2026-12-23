"""One RaptorQ symbol per page. The drawing selects the sign, the data the contrast."""

import math
import struct
import zlib
from hashlib import sha256

import numpy as np
import raptorq
from movie import read_frames, valid_pages, write_frames
from waves import protect

WIDTH, HEIGHT = 160, 120
CAPACITY = WIDTH * HEIGHT // 8
HEADER = struct.Struct(">4sI8s3x")
# Nine 203-byte blocks, less header, RaptorQ packet ID and CRC.
SYMBOL = CAPACITY // 255 * 203 - HEADER.size - 4 - 4
MAX_SYMBOLS = 60


class InsufficientSymbols(ValueError):
    pass


def pages(packet):
    count = math.ceil(len(packet) / SYMBOL)
    if not 1 <= count <= MAX_SYMBOLS:
        raise ValueError(f"silhouette capacity: {MAX_SYMBOLS * SYMBOL} packed bytes")
    header = HEADER.pack(b"WRQ1", len(packet), sha256(packet).digest()[:8])
    encoder = raptorq.Encoder.with_defaults(packet, SYMBOL)
    for symbol in encoder.get_encoded_packets(count):
        data = header + symbol
        yield protect(data + struct.pack(">I", zlib.crc32(data)), CAPACITY)


def collect(frames):
    symbols = {}
    identity = None
    for data in valid_pages(frames):
        magic, size, tag = HEADER.unpack_from(data)
        symbol = data[HEADER.size :]
        number = int.from_bytes(symbol[:4], "big")
        # This profile uses a single source block and at most twice K packets.
        if magic != b"WRQ1" or not 0 < size <= MAX_SYMBOLS * SYMBOL:
            continue
        if number >= 2 * math.ceil(size / SYMBOL):
            continue
        if identity is not None and identity != (size, tag):
            raise ValueError("mixed cassettes")
        identity = size, tag
        symbols[number] = symbol
    if not identity:
        raise InsufficientSymbols("no readable symbols")
    size, tag = identity
    decoder = raptorq.Decoder.with_defaults(size, SYMBOL)
    for symbol in symbols.values():
        packet = decoder.decode(symbol)
        if packet is not None:
            if sha256(packet).digest()[:8] != tag:
                raise ValueError("wrong fountain payload")
            return packet
    raise InsufficientSymbols(
        f"insufficient symbols: {len(symbols)} recovered, need at least {math.ceil(size / SYMBOL)}"
    )


def frames(packet, draw):
    sequence = list(pages(packet))
    for i, raw in enumerate(sequence):
        bits = np.unpackbits(np.frombuffer(raw, "u1")).reshape(HEIGHT, WIDTH)
        dark = 8 + bits * 56
        for j in range(6):
            mask = draw((i + j / 6) / len(sequence))
            y = np.where(mask, 255 - dark, dark)
            yield y.repeat(6, 0).repeat(6, 1).tobytes()


def write_video(path, packet, draw):
    write_frames(path, f"{WIDTH * 6}x{HEIGHT * 6}", "gray", frames(packet, draw))


def samples(path):
    filters = f"fps=12,scale={WIDTH * 6}:{HEIGHT * 6}:flags=lanczos,format=gray"
    for buf in read_frames(path, filters, WIDTH * HEIGHT * 36):
        cells = buf.reshape(HEIGHT, 6, WIDTH, 6)[:, 2:4, :, 2:4].mean(axis=(1, 3))
        yield np.packbits(np.minimum(cells, 255 - cells) > 36).tobytes()


def read_video(path):
    return collect(samples(path))
