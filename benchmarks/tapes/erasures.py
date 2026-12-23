"""Compare equal page budgets. Optionally analyze edge mixing in 480×360 masks."""

import itertools
import random
import subprocess
import sys
from pathlib import Path
from tempfile import TemporaryDirectory

import numpy as np
from fountain import (
    HEIGHT,
    SYMBOL,
    WIDTH,
    InsufficientSymbols,
    collect,
    pages,
    read_video,
    write_video,
)
from orchard import orchard
from packing import pack
from PIL import Image


def survives(sequence, indices, packet):
    try:
        recovered = collect(sequence[i] for i in indices)
    except InsufficientSymbols:
        return False
    if recovered != packet:
        raise ValueError("wrong packet")
    return True


def compare(sequence, packet):
    # A 14-page message has four XOR groups, of sizes 5, 5, 5, 3 including
    # parity. Reordering groups doesn't affect the exhaustive loss counts.
    if len(sequence) != 28:
        raise ValueError("use the Silver Valley edition (14 source symbols)")
    print("missing,subsets,xor_exact,raptorq_exact")
    group = [0] * 5 + [1] * 5 + [2] * 5 + [3] * 3
    for loss in range(1, 5):
        xor = rq = total = 0
        for missing in itertools.combinations(range(18), loss):
            total += 1
            xor += len({group[i] for i in missing}) == loss
            rq += survives(sequence, (i for i in range(18) if i not in missing), packet)
        print(loss, total, xor, rq, sep=",")

    rng = random.Random(3379)
    print("symbols,random_exact_of_1000,contiguous_exact,windows")
    for n in (14, 15, 16):
        random_ok = sum(
            survives(sequence, rng.sample(range(28), n), packet) for _ in range(1000)
        )
        windows = [range(i, i + n) for i in range(29 - n)]
        print(
            n,
            random_ok,
            sum(survives(sequence, w, packet) for w in windows),
            len(windows),
            sep=",",
        )


def clips(directory, packet):
    source = directory / "orchard.mp4"
    target = directory / "half.mp4"
    write_video(source, packet, orchard("Night Orchard"))
    print("start_s,file_bytes,result")
    for i in range(15):
        subprocess.run(
            [
                "ffmpeg",
                "-v",
                "error",
                "-nostdin",
                "-y",
                "-ss",
                str(i / 4),
                "-i",
                source,
                "-t",
                "3.5",
                "-map_metadata",
                "-1",
                "-an",
                "-vf",
                "scale=320:240,fps=15",
                "-c:v",
                "libx264",
                "-crf",
                "28",
                "-pix_fmt",
                "yuv420p",
                target,
            ],
            check=True,
        )
        try:
            recovered = read_video(target)
        except InsufficientSymbols as err:
            result = str(err)
        else:
            if recovered != packet:
                raise ValueError("wrong packet")
            result = "exact"
        print(i / 4, target.stat().st_size, result, sep=",")


def edges(folder, sequence, packet):
    # Analyze the masks directly. For a 3x3 box filter, a zero (8 or 247)
    # flips at two or more minority pixels; a one (64 or 191) never flips.
    # No resizing codec, motion prediction or other noise in this model.
    files = sorted(folder.glob("*.jpg"), key=lambda p: int(p.stem))
    zero = [np.unpackbits(np.frombuffer(page, "u1")) == 0 for page in sequence]
    readable, changed = [], []
    for i, path in enumerate(files):
        with Image.open(path) as im:
            if im.size != (3 * WIDTH, 3 * HEIGHT):
                raise ValueError("expected 480x360 masks")
            white = np.asarray(im.convert("L")) >= 128
        count = white.reshape(HEIGHT, 3, WIDTH, 3).sum((1, 3)).ravel()
        minority = np.minimum(count, 9 - count)
        changed.append(minority.sum())
        errors = np.packbits((minority >= 2) & zero[i // 6 % len(sequence)])
        blocks = errors[: 255 * 9].reshape(255, 9)
        readable.append(np.count_nonzero(blocks, axis=0).max() <= 26)
    span = 6 * len(sequence)
    runs = len(files) // span
    valid = np.array(readable[: runs * span]).reshape(runs, -1, 6).any(axis=2)
    recovered = sum(survives(sequence, np.flatnonzero(row), packet) for row in valid)
    print(
        f"{sum(readable)}/{len(files)} frames inside repair budget; {recovered}/{runs} complete runs"
    )
    print(
        f"Snapping to majority changes {np.mean(changed) / (WIDTH * HEIGHT * 9):.3%} of pixels"
    )


if __name__ == "__main__":
    packet = pack(Path(sys.argv[1]).read_bytes())
    sequence = list(pages(packet))
    print(f"{len(packet)} bytes, {SYMBOL} per symbol")
    compare(sequence, packet)
    with TemporaryDirectory() as tmp:
        clips(Path(tmp), packet)
    if len(sys.argv) > 2:
        edges(Path(sys.argv[2]), sequence, packet)
