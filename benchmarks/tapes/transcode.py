"""Re-save real cassettes and compare recovered bytes. No social service involved."""

import csv
import subprocess
import sys
from pathlib import Path
from tempfile import TemporaryDirectory

import numpy as np
from cassette import read_image, save_image
from cover import label
from movie import read_video, write_video
from packing import pack, unpack
from PIL import Image
from waves import MODES, demod, jpeg, load, modulate, protect, repair, rs


def movies(directory, sky, packet, tape, report):
    original = directory / "original.mp4"
    copy = directory / "copy.mp4"
    write_video(original, sky, packet)
    if unpack(read_video(original), len(tape)) != tape:
        raise ValueError("original MP4 failed")
    for side, fps, crf, trim in [
        (720, 30, 28, 0),
        (480, 15, 30, 0),
        (480, 15, 38, 0),
        (360, 15, 34, 0),
        (360, 15, 39, 0),
        (240, 15, 22, 0),
        (480, 15, 30, 0.25),
        (480, 15, 30, 0.50),
        (480, 15, 30, 0.75),
        (480, 15, 30, 1.00),
    ]:
        subprocess.run(
            [
                "ffmpeg",
                "-v",
                "error",
                "-nostdin",
                "-y",
                "-ss",
                str(trim),
                "-i",
                original,
                "-map_metadata",
                "-1",
                "-an",
                "-vf",
                f"scale={side}:{side},fps={fps}",
                "-c:v",
                "libx264",
                "-crf",
                str(crf),
                "-pix_fmt",
                "yuv420p",
                copy,
            ],
            check=True,
        )
        try:
            recovered = read_video(copy)
        except ValueError as error:
            result = str(error)
        else:
            if unpack(recovered, len(tape)) != tape:
                raise ValueError("wrong tape")
            result = "exact"
        report(["h264", side, fps, crf, trim, copy.stat().st_size, "", "", result])


def pictures(directory, sky, packet, tape, report):
    original = directory / "original.jpg"
    copy = directory / "copy.jpg"
    save_image(original, sky, packet)
    with Image.open(original) as im:
        for q in (90, 50, 30, 25, 20):
            copy.write_bytes(jpeg(im, q))
            try:
                recovered = read_image(copy)
            except rs.ReedSolomonError:
                result = "uncorrectable"
            else:
                if unpack(recovered, len(tape)) != tape:
                    raise ValueError("wrong tape")
                result = "exact"
            report(["jpeg", im.width, "", q, "", copy.stat().st_size, "", "", result])

    # Compare seven channels using the whole 1920×1600 field, without a label.
    # Compare every payload byte including random padding, not just the tape.
    w, h = 240, 200
    for name, qualities in {
        "haze": (10, 8),
        "city": (25, 20),
        "duo": (40, 30),
        "quad": (75, 65, 60),
        "oct": (85, 80),
        "hex": (95, 90),
        "fog": (98, 95),
    }.items():
        mode = MODES[name]
        raw = protect(packet, w * h * mode[1] // 8)
        reference = repair(raw)
        image = load(jpeg(modulate(raw, w, h, mode), 98))
        for q in qualities:
            copy_bytes = jpeg(image, q)
            received = demod(load(copy_bytes), mode)
            groups = len(raw) // 255
            errors = np.frombuffer(raw, "u1") != np.frombuffer(received, "u1")
            worst = errors[: groups * 255].reshape(255, groups).sum(0).max()
            try:
                result = "exact" if repair(received) == reference else "mismatch"
            except rs.ReedSolomonError:
                result = "uncorrectable"
            report(
                [name, w * 8, "", q, "", len(copy_bytes), len(reference), worst, result]
            )


if __name__ == "__main__":
    tape = Path(sys.argv[1]).read_bytes()
    packet = pack(tape)
    sky = label("Silver Valley", packet)
    report = csv.writer(sys.stdout, lineterminator="\n").writerow
    report(
        [
            "mode",
            "width",
            "fps",
            "crf_or_quality",
            "trim_s",
            "file_bytes",
            "field_capacity",
            "worst_block_errors",
            "result",
        ]
    )
    with TemporaryDirectory() as tmp:
        movies(Path(tmp), sky, packet, tape, report)
        pictures(Path(tmp), sky, packet, tape, report)
