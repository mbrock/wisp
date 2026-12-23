"""The label stays in shot. Only pixels below the horizon carry data."""

import random
from math import cos, pi, sin, tau
from pathlib import Path

import numpy as np
from PIL import Image, ImageDraw, ImageFont

FONT = (
    Path(__file__).resolve().parents[2] / "web/vendor/dm-mono/exports/DMMono-Medium.ttf"
)
SIDE = 960
HORIZON = 544


def gradient(width, height, colors):
    steps = np.linspace(0, 1, len(colors))
    rgb = np.column_stack(
        [np.interp(np.linspace(0, 1, height), steps, c) for c in zip(*colors)]
    )
    return Image.fromarray(np.tile(rgb.astype("u1")[:, None, :], (1, width, 1)))


def label(title, packet):
    sky = gradient(
        SIDE,
        HORIZON,
        [(16, 13, 49), (49, 30, 100), (143, 58, 148), (247, 101, 138), (255, 188, 117)],
    )
    draw = ImageDraw.Draw(sky)
    cream = "#fff0cf"
    mono = ImageFont.truetype(FONT, 22)
    draw.text((51, 39), "WISP  /  CASSETTE  01", font=mono, fill=cream)
    draw.text(
        (909, 39),
        f"{len(packet):,} B   +   {packet[13:17].hex().upper()}",
        anchor="ra",
        font=mono,
        fill=cream,
    )
    draw.line((52, 83, 908, 83), fill="#b78bbb", width=2)
    for size in range(102, 29, -2):
        font = ImageFont.truetype(FONT, size)
        if draw.textlength(title, font=font) < 850:
            break
    else:
        raise ValueError("use a shorter title")
    draw.text((48, 155), title, font=font, anchor="lm", fill=cream, stroke_width=1)
    return sky


def scene(sky, phase):
    frame = sky.copy()
    draw = ImageDraw.Draw(frame)
    rng = random.Random(612)
    for i in range(66):
        x, y = rng.randrange(25, 940), rng.randrange(232, 422)
        r = round((4 if i % 7 == 0 else 1.2) * (1 + 0.7 * sin(phase + i)))
        draw.line((x - r, y, x + r, y), fill="#ffd4c0")
        draw.line((x, y - r, x, y + r), fill="#ffd4c0")
    cx, cy = 604, 402 + round(30 * cos(phase))
    for dy in range(-132, 133):
        if dy > 0 and dy % 17 < dy // 14 + 1:
            continue
        dx = round((132**2 - dy**2) ** 0.5)
        draw.line(
            (cx - dx, cy + dy, cx + dx, cy + dy),
            fill=(255, 243 - int((dy + 132) * 0.53), 159),
        )
    # Cyclic parallax: every ridge returns to the same place at the loop boundary.
    for j, color in enumerate(["#9b477f", "#643975", "#402963", "#241b4d", "#120f35"]):
        points = []
        for x in range(0, SIDE + 1, 3):
            u = x + sin(phase) * 10 * (j + 1)
            y = (
                423
                + 29 * j
                - 0.21 * abs(x - 540)
                + 31 * sin(u / 95 + j * 3)
                + 13 * sin(u / 32 + j)
                + 5 * cos(u / 8)
                + rng.randrange(6)
            )
            points.append((x, round(y)))
        draw.polygon([(0, HORIZON), *points, (SIDE, HORIZON)], fill=color)
    draw = ImageDraw.Draw(frame, "RGBA")
    for x, y in [(151, 245), (710, 225)]:
        t = (phase / tau + x / 900) % 1
        if t < 0.32:
            x += int(675 * t)
            y += int(250 * t)
            for k in range(32):
                a = round(255 * sin(t / 0.32 * pi) * (1 - k / 32))
                draw.point((x - k, y - round(k * 0.37)), fill=(255, 246, 206, a))
    return frame


def water(bits):
    # Both palettes straddle the luma threshold. The pink reflection varies
    # chroma across the picture without adding a second bit to each cell.
    rows, cols = bits.shape
    y, x = np.mgrid[0:rows, 0:cols]
    glow = np.exp(-(((x / cols - 0.63) * 5) ** 2)) * (1 - y / rows) ** 0.65
    dark = np.array([21, 18, 65]) + glow[:, :, None] * [88, 1, 20]
    light = np.array([90, 222, 248]) + glow[:, :, None] * [165, -49, -83]
    rgb = np.where(bits[:, :, None], light, dark)
    return Image.fromarray(rgb.astype("u1"))
