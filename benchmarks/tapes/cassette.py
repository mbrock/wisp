"""Pack or recover a Wisp tape. Never evaluates the contents."""

import argparse
import lzma
import math
import random
import struct
from hashlib import sha256
from pathlib import Path

import brotli
import fountain
import numpy as np
import static1
from cover import HORIZON, SIDE, label, scene, water
from movie import read_video, write_video
from orchard import orchard
from packing import pack, unpack
from PIL import Image
from waves import MODES, demod, modulate, protect, repair, rs


def save_image(path, sky, packet):
    if sky is None:
        side = math.ceil(math.sqrt(len(packet) / 3))
        if side > 4096:
            raise ValueError("packet exceeds compact PNG capacity")
        return Image.frombytes(
            "RGB", (side, side), packet.ljust(side * side * 3, b"\0")
        ).save(path)
    if path.suffix.lower() == ".png":
        capacity = SIDE * (SIDE - HORIZON)
        if len(packet) > capacity:
            raise ValueError("use --compact for a larger PNG")
        raw = packet + random.Random(17).randbytes(capacity - len(packet))
        values = np.frombuffer(raw, "u1").reshape(-1, SIDE)
        colors = np.array(water(values >= 128))
        colors[:, :, 0] = (colors[:, :, 0] & 240) | (values >> 4)
        colors[:, :, 2] = (colors[:, :, 2] & 240) | (values & 15)
        sea = Image.fromarray(colors)
    else:
        mode = MODES["city"]
        w, h = SIDE // 4, (SIDE - HORIZON) // 4
        sea = modulate(protect(packet, w * h * mode[1] // 8), w, h, mode)
    cover = scene(sky, 0).resize((sea.width, sea.width - sea.height))
    out = Image.new("RGB", (sea.width, sea.width))
    out.paste(cover)
    out.paste(sea, (0, cover.height))
    out.save(path, quality=98, subsampling=2)


def read_image(path):
    with Image.open(path) as im:
        if im.width != im.height or im.width > 4096:
            raise ValueError("expected square up to 4096 pixels")
        if im.format == "PNG":
            rgb = im.convert("RGB")
            if rgb.getpixel((0, 0)) == tuple(b"WTC"):
                return rgb.tobytes()
            if im.width != SIDE:
                raise ValueError("wrong PNG dimensions")
            sea = np.asarray(rgb)[HORIZON:]
            return ((sea[:, :, 0] << 4) | (sea[:, :, 2] & 15)).tobytes()
        if im.width in static1.SIDES:
            return static1.read(im)
        if im.size != (SIDE * 2, SIDE * 2):
            raise ValueError("expected a full-size JPEG")
        sea = im.crop((0, 2 * HORIZON, im.width, im.height))
        return repair(demod(sea, MODES["city"]))


def main():
    cli = argparse.ArgumentParser(description=__doc__)
    commands = cli.add_subparsers(dest="command", required=True)
    encode = commands.add_parser("pack")
    decode = commands.add_parser("unpack")
    for p in (encode, decode):
        p.add_argument("source", type=Path)
        p.add_argument("target", type=Path)
        p.add_argument(
            "--silhouette", action="store_true", help="use the RaptorQ movie profile"
        )
        p.add_argument(
            "--max-mib",
            type=int,
            default=32,
            help="maximum raw tape size (default 32 MiB)",
        )
    encode.add_argument("--title")
    encode.add_argument(
        "--population",
        action="store_true",
        help="specialized compressor for repeated engines",
    )
    encode.add_argument(
        "--compact", action="store_true", help="unlabeled, dense RGB PNG"
    )
    encode.add_argument(
        "--q1", action="store_true", help="sparse frequency JPEG at quality 1"
    )
    args = cli.parse_args()
    limit = args.max_mib << 20
    media = args.target if args.command == "pack" else args.source
    ext = media.suffix.lower()
    if ext not in (".jpg", ".jpeg", ".png", ".mp4"):
        cli.error("choose PNG, JPEG or MP4")
    if args.silhouette and ext != ".mp4":
        cli.error("--silhouette requires MP4")
    if args.target.exists():
        cli.error("output already exists")
    try:
        if args.command == "pack":
            if args.compact and (ext != ".png" or args.title):
                cli.error("--compact requires PNG without a title")
            if args.q1 and ext not in (".jpg", ".jpeg"):
                cli.error("--q1 requires JPEG")
            if args.source.stat().st_size > limit:
                cli.error("input exceeds tape limit")
            tape = args.source.read_bytes()
            packet = pack(tape, args.population)
            title = args.title or args.source.stem
            if args.q1:
                static1.save(media, title, packet)
            elif args.silhouette:
                fountain.write_video(media, packet, orchard(title))
            elif ext == ".mp4":
                write_video(media, label(title, packet), packet)
            else:
                save_image(
                    media, None if args.compact else label(title, packet), packet
                )
            print(
                f"{len(packet):,} packed bytes in {media.stat().st_size:,} bytes of media"
            )
        else:
            if args.silhouette:
                packet = fountain.read_video(media)
            else:
                packet = read_video(media) if ext == ".mp4" else read_image(media)
            tape = unpack(packet, limit)
            with args.target.open("xb") as dest:
                dest.write(tape)
        print(
            f"{len(tape):,} bytes of executable tape, SHA-256 {sha256(tape).hexdigest()}"
        )
    except (
        OSError,
        ValueError,
        struct.error,
        lzma.LZMAError,
        brotli.error,
        rs.ReedSolomonError,
    ) as e:
        cli.error(str(e))


if __name__ == "__main__":
    main()
