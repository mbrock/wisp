"""One page per quarter second. Time, frame numbers and container tags are disposable."""

import math
import random
import struct
import subprocess
import zlib
from hashlib import sha256
from itertools import zip_longest

import numpy as np
from cover import HORIZON, SIDE, scene, water
from PIL import Image
from waves import protect, repair, rs

HEIGHT = SIDE - HORIZON
CELL = 4
CAPACITY = HEIGHT * SIDE // (8 * CELL**2)
# Packet fingerprint, data page count, slot (4 data : 1 XOR).
PAGE = struct.Struct(">8sHH")
CHUNK = CAPACITY // 255 * 203 - PAGE.size - 4
MAX_PAGES = 96


def parity(parts):
    return np.bitwise_xor.reduce([np.frombuffer(p, "u1") for p in parts]).tobytes()


def pages(packet):
    count = math.ceil(len(packet) / CHUNK)
    if not 1 <= count <= MAX_PAGES:
        raise ValueError(f"video capacity: {MAX_PAGES * CHUNK} packed bytes")
    tag = sha256(packet).digest()[:8]
    packet += random.Random(42).randbytes(count * CHUNK - len(packet))
    groups = []
    for first in range(0, count, 4):
        group = [
            packet[i * CHUNK : (i + 1) * CHUNK]
            for i in range(first, min(count, first + 4))
        ]
        encoded = []
        for slot, body in enumerate([*group, parity(group)]):
            data = PAGE.pack(tag, count, first // 4 * 5 + slot) + body
            encoded.append(
                protect(data + struct.pack(">I", zlib.crc32(data)), CAPACITY)
            )
        groups.append(encoded)
    # A trim should cost one page from each group, not several from the first.
    for stripe in zip_longest(*groups):
        yield from (page for page in stripe if page is not None)


def valid_pages(frames):
    last = None
    for raw in frames:
        if raw == last:
            continue
        last = raw
        # Avoid running the polynomial decoder on pristine frames.
        data = (
            np.frombuffer(raw, dtype="u1", count=len(raw) // 255 * 255)
            .reshape(255, -1)[:203]
            .T.tobytes()
        )
        if zlib.crc32(data[:-4]) != int.from_bytes(data[-4:], "big"):
            try:
                data = repair(raw)
            except rs.ReedSolomonError:
                continue
            if zlib.crc32(data[:-4]) != int.from_bytes(data[-4:], "big"):
                continue
        yield data[:-4]


def collect(frames):
    found = {}
    tag = None
    count = 0
    for data in valid_pages(frames):
        key, n, slot = PAGE.unpack_from(data)
        if not 1 <= n <= MAX_PAGES or slot >= n + math.ceil(n / 4):
            continue
        if tag is not None and (key, n) != (tag, count):
            raise ValueError("mixed cassettes")
        tag, count = key, n
        found[slot] = data[PAGE.size :]
    if not found:
        raise ValueError("no readable pages")
    chunks = []
    for first in range(0, count, 4):
        start = first // 4 * 5
        check = start + min(4, count - first)
        missing = [i for i in range(start, check) if i not in found]
        if missing:
            if len(missing) > 1 or check not in found:
                raise ValueError(f"incomplete page group {start // 5}")
            found[missing[0]] = parity(
                [found[i] for i in range(start, check + 1) if i in found]
            )
        chunks.extend(found[i] for i in range(start, check))
    return b"".join(chunks)


def write_frames(path, size, pixel_format, frames):
    cmd = [
        "ffmpeg",
        "-v",
        "error",
        "-nostdin",
        "-n",
        "-f",
        "rawvideo",
        "-pix_fmt",
        pixel_format,
        "-s",
        size,
        "-r",
        "24",
        "-i",
        "pipe:0",
        "-an",
        "-c:v",
        "libx264",
        "-crf",
        "18",
        "-pix_fmt",
        "yuv420p",
        "-movflags",
        "+faststart",
        path.absolute(),
    ]
    with subprocess.Popen(cmd, stdin=subprocess.PIPE) as proc:
        for frame in frames:
            proc.stdin.write(frame)
    if proc.returncode:
        raise ValueError("video encoding failed")


def write_video(path, sky, packet):
    sequence = list(pages(packet))

    def frames():
        for i, raw in enumerate(sequence):
            bits = np.unpackbits(np.frombuffer(raw, "u1")).reshape(
                HEIGHT // CELL, SIDE // CELL
            )
            sea = water(bits).resize((SIDE, HEIGHT), Image.Resampling.NEAREST).tobytes()
            for j in range(6):
                phase = math.tau * (i + j / 6) / len(sequence)
                yield scene(sky, phase).tobytes() + sea

    write_frames(path, f"{SIDE}x{SIDE}", "rgb24", frames())


def read_frames(path, filters, size):
    cmd = [
        "ffmpeg",
        "-v",
        "error",
        "-nostdin",
        "-protocol_whitelist",
        "file,pipe",
        "-f",
        "mov",
        "-i",
        path.absolute(),
        "-t",
        "32",
        "-an",
        "-vf",
        filters,
        "-f",
        "rawvideo",
        "pipe:1",
    ]

    with subprocess.Popen(cmd, stdout=subprocess.PIPE) as proc:
        while buf := proc.stdout.read(size):
            yield np.frombuffer(buf, "u1")
    if proc.returncode:
        raise ValueError("video decoding failed")


def read_video(path):
    filters = f"fps=12,scale={SIDE}:{SIDE}:flags=lanczos,crop={SIDE}:{HEIGHT}:0:{HORIZON},format=gray"

    def frames():
        for buf in read_frames(path, filters, HEIGHT * SIDE):
            y = buf.reshape(HEIGHT // CELL, CELL, SIDE // CELL, CELL)
            # Sample the center and undo some of the blur from rescaling.
            # Compressed payloads and randomized padding keep the bits balanced.
            cells = y[:, 1:3, :, 1:3].mean(axis=(1, 3))
            neighbors = (
                sum(np.roll(cells, step, axis) for step in (-1, 1) for axis in (0, 1))
                / 4
            )
            sharp = cells + 0.2 * (cells - neighbors)
            yield np.packbits(sharp > cells.mean()).tobytes()

    return collect(frames())
