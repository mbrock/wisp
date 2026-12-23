"""Two visual channels: quantized cosine coefficients, or discrete brightnesses."""

import io
import random

import numpy as np
from PIL import Image

try:
    import creedsolo as rs
except ImportError:
    import reedsolo as rs

CODE = rs.RSCodec(52)

# Design quality, bits per 8×8 block, spacing, saturation. Zero selects pixels.
MODES = {
    "haze": (12, 24, 1.84, 75),
    "city": (26, 48, 1.4, 74),
    "duo": (0, 64, 158, 95),
    "quad": (0, 128, 69, 95),
    "oct": (0, 192, 32, 36),
    "hex": (0, 256, 16, 16),
    "fog": (0, 320, 8, 5),
}


def protect(data, size):
    groups = size // 255
    if len(data) > groups * 203:
        raise ValueError(f"payload exceeds {groups * 203} bytes")
    padding = random.Random(98451)
    coded = CODE.encode(data + padding.randbytes(groups * 203 - len(data)))
    # Spatial neighbors go to different repair groups.
    return np.frombuffer(coded, "u1").reshape(
        groups, 255
    ).T.tobytes() + padding.randbytes(size % 255)


def repair(raw):
    groups = len(raw) // 255
    blocks = (
        np.frombuffer(raw, "u1", count=groups * 255).reshape(255, groups).T.tobytes()
    )
    return bytes(CODE.decode(blocks)[0])


def jpeg(im, q):
    buf = io.BytesIO()
    im.save(buf, "JPEG", quality=q, subsampling=2)
    return buf.getvalue()


def load(b):
    return Image.open(io.BytesIO(b))


def qtable(q):
    return np.array(load(jpeg(Image.new("RGB", (8, 8)), q)).quantization[0], dtype="f")


def cos(k):
    return np.cos((np.arange(8) + 0.5) * np.pi * k / 8) * (0.5 if k else 1 / np.sqrt(8))


basis = np.stack(
    [np.outer(cos(i // 8), cos(i % 8)).flatten() for i in range(64)]
).astype("f")


def scheme(q, bits, gap, low=7):
    # Buy the cheapest extra bits in terms of mean square contrast.
    quant = np.maximum(qtable(q), low)
    weight = quant**2
    weight[0] = 1e12
    count = np.zeros(64, "i")
    for _ in range(bits):
        i = np.argmin(weight)
        count[i] += 1
        weight[i] *= 4
    cols = np.where(count > 0)[0]
    scale = quant[cols] * gap
    ends = count.cumsum()[cols]
    starts = ends - count[cols]
    top = (1 << count[cols]) - 1
    shifts = np.concatenate([np.arange(c - 1, -1, -1) for c in count[cols]])
    return cols, scale, top, starts, shifts, count[cols]


def paint(w, h):
    # The reflection can change hue freely while keeping luma constant.
    j, i = np.mgrid[0:h, 0:w]
    x = (i + 0.5) / w - 0.63
    y = (j + 0.5) / h
    ripple = np.sin(127 * y + 12 * x) * np.cos(55 * y - 21 * x)
    glow = np.exp(-((x * 5 + 0.25 * ripple) ** 2)) * (1 - y) ** 0.7
    phase = 0.76 - 0.84 * glow + 0.07 * ripple
    r = np.cos(phase * 3.1)
    b = np.sin(phase * 3.1)
    return (
        np.stack([r, -(0.299 * r + 0.114 * b) / 0.587, b], -1)
        .reshape(-1, 1, 3)
        .astype("f")
    )


def image(y, w, h, chroma, palette=paint):
    rgb = y[:, :, None] + np.minimum(np.minimum(y, 255 - y).clip(0), chroma)[
        :, :, None
    ] * palette(w, h)
    return Image.fromarray(
        np.clip(
            rgb.reshape(h, w, 8, 8, 3)
            .transpose(0, 2, 1, 3, 4)
            .reshape(h * 8, w * 8, 3)
            .round(),
            0,
            255,
        ).astype("u1")
    )


def luma(im):
    w, h = im.size
    return (
        np.array(im.convert("L"), dtype="f")
        .reshape(h // 8, 8, w // 8, 8)
        .transpose(0, 2, 1, 3)
        .reshape(-1, 64)
    )


def modulate(p, w, h, mode):
    q, bits, gap, chroma = mode
    b = np.unpackbits(np.frombuffer(p, "u1")).reshape(w * h, bits)
    if q:
        cols, scale, top, starts, shifts, _counts = scheme(q, bits, gap)
        level = np.add.reduceat(b << shifts, starts, axis=1)
        y = ((level - top * 0.5) * scale).astype("f") @ basis[cols] + 128
    else:
        n = bits // 64
        level = b.reshape(w * h, 64, n) @ (2 ** np.arange(n - 1, -1, -1))
        y = 128 + gap * (level.astype("f") - ((1 << n) - 1) / 2)
    return image(y, w, h, chroma)


def demod(im, mode):
    q, bits, gap, _chroma = mode
    y = luma(im) - 128
    if q:
        cols, scale, top, _starts, shifts, counts = scheme(q, bits, gap)
        level = (
            ((y @ basis[cols].T) / scale + top * 0.5).round().clip(0, top).astype("u1")
        )
        b = (np.repeat(level, counts, axis=1) >> shifts) & 1
    else:
        n = bits // 64
        top = (1 << n) - 1
        levels = (y / gap + top * 0.5).round().clip(0, top).astype("u1")
        b = (levels[:, :, None] >> np.arange(n - 1, -1, -1)) & 1
    return np.packbits(b).tobytes()
