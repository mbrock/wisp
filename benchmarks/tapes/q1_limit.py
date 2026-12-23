"""Fill two 4096² quality-one JPEGs with random bytes. No heap compression."""

import math
import random
from io import BytesIO

import numpy as np
import static1
from PIL import Image
from waves import basis, jpeg, load, luma, rs

# Unlabeled lab control only. Rank all 16-of-64 combinations as the sum of
# C(position[i], i+1) in increasing position order. Use 48 bits of rank and
# 16 signs, at the cost of far less margin against clipping on a re-save.
CHOOSE = np.array([[math.comb(i, k) for i in range(64)] for k in range(1, 17)], "i8")


def dense_image(raw):
    words = np.frombuffer(raw, "<u8")
    rank = (words >> 16).astype("i8")
    target = np.zeros((len(words), 64), "f")
    for k in reversed(range(16)):
        pos = np.searchsorted(CHOOSE[k], rank, side="right") - 1
        rank -= CHOOSE[k, pos]
        target[np.arange(len(pos)), pos] = np.where(words & (1 << k), 1, -1)
    pixels = static1.synthesize(target, 158, 90, 9).round().clip(0, 255).astype("u1")
    return Image.fromarray(
        pixels.reshape(512, 512, 8, 8).transpose(0, 2, 1, 3).reshape(4096, 4096)
    )


def dense_read(im):
    pixels = luma(im) - 128
    freq = pixels @ basis.T
    for attempt in range(2):
        pos = np.sort(np.argpartition(-np.abs(freq), 16)[:, :16])
        signs = np.take_along_axis(freq, pos, axis=1) > 0
        if attempt == 0:
            # Estimate the signal lost to clipping from the first guess.
            guess = np.zeros_like(freq)
            np.put_along_axis(guess, pos, np.where(signs, 255, -255), axis=1)
            pred = guess @ basis
            freq = (pixels + pred - pred.clip(-128, 127)) @ basis.T
    rank = CHOOSE[np.arange(16), pos].sum(1).astype("<u8")
    return ((rank << 16) | (signs @ (1 << np.arange(16, dtype="<u8")))).tobytes()


def dense():
    groups = 512 * 512 * 8 // 255
    code = rs.RSCodec(10)
    data = random.Random(33).randbytes(groups * 245)
    coded = np.frombuffer(code.encode(data), "u1").reshape(groups, 255)
    raw = coded.T.tobytes().ljust(512 * 512 * 8, b"\0")
    buf = BytesIO()
    dense_image(raw).save(buf, "JPEG", quality=1, optimize=True)
    print("dense: payload, JPEG bytes", len(data), buf.tell())
    im = Image.open(buf)
    for generation in range(2):
        if generation:
            im = load(jpeg(im, 1))
        recv = (
            np.frombuffer(dense_read(im), "u1", count=coded.size).reshape(255, groups).T
        )
        errors = (recv != coded).sum(1)
        print(
            "resaves, worst errors, blocks over budget",
            generation,
            errors.max(),
            sum(errors > 5),
        )
        if errors.max() <= 5 and code.decode(recv.tobytes())[0] == data:
            print("exact")
        elif generation == 0:
            raise ValueError("dense original failed")


def labeled():
    data = random.Random(2112).randbytes(static1.field_bytes(4096) // 255 * 203)
    buf = BytesIO()
    static1.save(buf, "Full capacity", data)
    print("labeled: payload, JPEG bytes", len(data), buf.tell())
    im = Image.open(buf)
    for generation in range(11):
        if generation:
            im = load(jpeg(im, 1))
        if generation in (0, 1, 10):
            if static1.read(im) != data:
                raise ValueError("labeled copy failed")
            print("resaves, exact", generation)


if __name__ == "__main__":
    labeled()
    dense()
