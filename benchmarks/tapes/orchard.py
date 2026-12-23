"""Night Orchard. A white apple holds a black seed. Its tree holds the apple."""

import random
from math import cos, pi, sin, tau

from cover import FONT
from fountain import HEIGHT, WIDTH
from PIL import Image, ImageDraw, ImageFont


def rise(t, start, end):
    x = min(1, max(0, (t - start) / (end - start)))
    return x * x * (3 - 2 * x)


def apple(draw, x, y, r):
    def point(a, b):
        return round(x + a * r), round(y + b * r)

    # Two lobes, a cleft at the base and an upturned leaf.
    draw.polygon(
        [
            point(a, b)
            for a, b in [
                (0, -0.62),
                (-0.45, -0.78),
                (-0.73, -0.72),
                (-0.94, -0.5),
                (-1, -0.16),
                (-0.94, 0.24),
                (-0.76, 0.62),
                (-0.52, 0.88),
                (-0.29, 0.92),
                (0, 0.82),
                (0.29, 0.92),
                (0.52, 0.88),
                (0.76, 0.62),
                (0.94, 0.24),
                (1, -0.16),
                (0.94, -0.5),
                (0.73, -0.72),
                (0.45, -0.78),
            ]
        ],
        fill=255,
    )
    draw.line(
        [point(0, -0.6), point(-0.04, -0.96), point(-0.22, -1.18)],
        fill=255,
        width=max(1, round(0.1 * r)),
    )
    draw.polygon(
        [
            point(a, b)
            for a, b in [
                (0.05, -0.84),
                (0.19, -1.15),
                (0.48, -1.32),
                (0.77, -1.33),
                (0.62, -1.04),
                (0.37, -0.87),
            ]
        ],
        fill=255,
    )


def orchard(title):
    for size in range(15, 7, -1):
        font = ImageFont.truetype(FONT, size)
        if font.getlength(title) < WIDTH - 10:
            break
    else:
        raise ValueError("use a shorter title")

    def draw(t):
        im = Image.new("L", (WIDTH, HEIGHT))
        pen = ImageDraw.Draw(im)
        pen.fontmode = "1"
        rng = random.Random(3379)
        if t < 0.29 or t >= 0.92:
            for i in range(62):
                x, y = rng.randrange(WIDTH), rng.randrange(92)
                r = round((1 + sin(tau * t * 3 + i)) * (1.4 if i % 7 == 0 else 0.36))
                pen.line((x - r, y, x + r, y), fill=255)
                pen.line((x, y - r, x, y + r), fill=255)
            zoom = rise(t, 0.14, 0.29) if t < 0.29 else 0
            pen.text(
                (80, 100 + round(35 * zoom)), title, anchor="mm", font=font, fill=255
            )
            apple(pen, 80, 51, 31 + 103 * zoom)
            seed = 1 + 3 * zoom
            pen.ellipse(
                (80 - 3 * seed, 51 - 5 * seed, 80 + 3 * seed, 51 + 5 * seed), fill=0
            )
            return im

        pen.rectangle((0, 0, 159, 119), fill=255)
        # The camera follows the falling seed, then dives through the crown.
        zoom = rise(t, 0.77, 0.92)
        scale = 1 + 6.75 * zoom

        def point(x, y):
            return round(80 + (x - 80) * scale), round(51 + (y - 51) * scale)

        floor = 130 - 34 * rise(t, 0.29, 0.42)
        pen.ellipse((*point(-95, floor), *point(255, floor + 95)), fill=0)
        fall = rise(t, 0.29, 0.43)
        y = 51 + 49 * fall**2
        r = 12 - 10 * fall
        pen.ellipse((80 - r, y - 1.67 * r, 80 + r, y + 1.67 * r), fill=0)
        if 0.42 < t < 0.55:
            a = (t - 0.42) / 0.13
            for i in range(13):
                x = 80 + (i - 6) * a * 7
                y = 98 - (8 + (i * 23) % 13) * sin(pi * a)
                pen.ellipse((x - 1, y - 1, x + 1, y + 1), fill=0)

        def branch(x, y, angle, length, depth):
            step = 5 - depth
            grow = rise(t, 0.43 + step * 0.038, 0.52 + step * 0.038)
            end_x = x + length * cos(angle) * grow
            end_y = y + length * sin(angle) * grow
            if grow:
                pen.line(
                    [point(x, y), point(end_x, end_y)],
                    fill=0,
                    width=max(1, round(scale * depth)),
                )
            if depth:
                for sign in [-1, 1]:
                    branch(
                        end_x,
                        end_y,
                        angle + sign * rng.uniform(0.38, 0.91),
                        length * rng.uniform(0.65, 0.87),
                        depth - 1,
                    )
            else:
                radius = rng.uniform(8, 17) * rise(t, 0.61, 0.74)
                if radius:
                    pen.ellipse(
                        (
                            *point(end_x - radius, end_y - radius),
                            *point(end_x + radius, end_y + radius),
                        ),
                        fill=0,
                    )

        branch(80, 98, -pi / 2, 25, 5)
        if t > 0.65:
            # Close the gaps between branches as the fruit becomes the next sky.
            r = 23 * rise(t, 0.65, 0.75)
            pen.ellipse((*point(80 - r, 51 - r), *point(80 + r, 51 + r)), fill=0)
            for x, y in [(39, 48), (101, 32), (114, 52), (79, 22), (80, 51)]:
                a = 4 * scale * rise(t, 0.7, 0.77)
                if a:
                    apple(pen, *point(x, y), a)
            if zoom:
                pen.ellipse(
                    (80 - 3 * zoom, 51 - 5 * zoom, 80 + 3 * zoom, 51 + 5 * zoom), fill=0
                )
        return im

    return draw
