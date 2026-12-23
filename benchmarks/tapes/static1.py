"""Quality-one JPEG: four signed frequency triples per 8×8 block."""

from itertools import combinations

import numpy as np
from cover import FONT
from PIL import Image, ImageDraw, ImageFont
from waves import basis, image, luma, protect, repair

# JPEG quality 1 rounds every coefficient to a multiple of 255. Use the
# positions of the surviving waves instead of trying to preserve amplitudes.
# 16 choose 3 = 560 triples. The first 512 carry 9 bits, their signs 3 more.
TRIPLES = np.array(list(combinations(range(16), 3)))
RANK = np.zeros((16, 16, 16), dtype="u2")
RANK[tuple(TRIPLES.T)] = np.arange(len(TRIPLES))
SIGNS = np.array([4, 2, 1], dtype="u2")
SIDES = [n for n in range(640, 4097, 128) if n != 1920]  # reserved for city


def height(side):
    return min(side // 8, 256)


def field_bytes(side):
    return side * (side - height(side)) // 64 * 6


def sunset(w, h):
    # JPEG 4:2:0 gives us one 8×8 color block per 16×16 pixels. A single
    # step in each chroma channel survives Q1 without needing fine shading.
    y, x = np.mgrid[: h // 2, : w // 2]
    x, y = (x + 0.5) * 2 / w, (y + 0.5) * 2 / h
    sun = (x - 0.56) ** 2 + ((y - 0.43) * h / w) ** 2 < 0.23**2
    sky = sun & ((y <= 0.46) | (y % 0.071 > 0.021))
    far = 0.60 - 0.27 * abs(x - 0.45) + 0.044 * np.sin(x * 25) + 0.018 * np.cos(74 * x)
    near = 0.68 - 0.25 * abs(x - 0.60) + 0.036 * np.sin(x * 31) + 0.022 * np.cos(56 * x)
    land = np.where(y > near, 3, np.where(y > far, 2, sky))
    glow = abs(x - 0.56 + 0.033 * np.sin(y * 125)) < 0.55 - y * 0.49
    colors = np.array([[1, 0], [-1, 1], [1, 1], [0, 0], [0, -1], [0, 1]], "f")
    tiles = colors[np.where(y > 0.70, 4 + glow, land)]
    cb, cr = tiles.repeat(2, 0).repeat(2, 1).reshape(-1, 2).T
    rgb = np.column_stack((1.402 * cr, -0.344 * cb - 0.714 * cr, 1.772 * cb))
    return rgb[:, None, :] / 1.772


def synthesize(target, level, ceiling, iterations):
    # Clipping to real pixels can knock an intended wave below 127.5. Keep
    # the clipping residual in unused frequencies, away from that threshold.
    freq = target * level
    for _ in range(iterations):
        freq = (freq @ basis).clip(-128, 127) @ basis.T
        freq = np.where(
            target == 0,
            freq.clip(-ceiling, ceiling),
            target * np.maximum(level, target * freq),
        )
    return 128 + freq @ basis


def modulate(raw, width, rows):
    a, b, c = np.frombuffer(raw, "u1").reshape(-1, 3).astype("u2").T
    words = np.column_stack(((a << 4) | (b >> 4), ((b & 15) << 8) | c)).ravel()
    target = np.zeros((len(words), 16), "f")
    signs = np.where(words[:, None] & SIGNS, 1, -1)
    np.put_along_axis(target, TRIPLES[words >> 3], signs, axis=1)
    y = synthesize(target.reshape(-1, 64), 174, 92, 6)
    return image(y, width, rows, 44, sunset)


def demodulate(field):
    freq = ((luma(field) - 128) @ basis.T).reshape(-1, 16)
    slots = np.sort(np.argpartition(-np.abs(freq), 3)[:, :3])
    signs = (np.take_along_axis(freq, slots, axis=1) > 0) @ SIGNS
    words = ((RANK[tuple(slots.T)] << 3) | signs) & 4095
    a, b = words.reshape(-1, 2).T
    return np.column_stack((a >> 4, (a << 4) | (b >> 8), b)).astype("u1").tobytes()


def save(path, title, packet):
    for side in SIDES:
        if field_bytes(side) // 255 * 203 >= len(packet):
            break
    else:
        raise ValueError("packet exceeds quality-one JPEG capacity")
    top = height(side)
    out = Image.new("RGB", (side, side), "#1c133a")
    draw = ImageDraw.Draw(out)
    for size in range(top * 2 // 3, top // 5, -2):
        font = ImageFont.truetype(FONT, size)
        if draw.textlength(title, font=font) < side - 3 * top:
            break
    else:
        raise ValueError("use a shorter title")
    draw.text((top // 3, top // 2), title, font=font, fill="white", anchor="lm")
    draw.rectangle((side - 2 * top, 0, side, top), fill="#ff8059")
    badge = ImageFont.truetype(FONT, top * 2 // 3)
    draw.text((side - top, top // 2), "Q1", font=badge, fill="black", anchor="mm")
    raw = protect(packet, field_bytes(side))
    out.paste(modulate(raw, side // 8, (side - top) // 8), (0, top))
    out.save(path, "JPEG", quality=1, subsampling=2, optimize=True)


def read(im):
    return repair(demodulate(im.crop((0, height(im.width), im.width, im.height))))
