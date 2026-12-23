"""Run with python -m unittest discover -s benchmarks/tapes."""

import random
import struct
import unittest
from pathlib import Path
from tempfile import TemporaryDirectory

import fountain
import static1
from cassette import read_image, save_image
from cover import label
from movie import CHUNK, MAX_PAGES, collect, pages, read_video, write_video
from orchard import orchard
from packing import HEADER, MODES, VERSION, pack, transform, unpack
from PIL import Image
from waves import jpeg


class CassetteTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        # Odd byte-pool length, wrapping deltas, two duo rows, one pin.
        cls.tape = (
            HEADER.pack(VERSION, 0, 0, 3, 4096, 2, *([0] * 9))
            + b"abc"
            + random.Random(17).randbytes(16384)
            + struct.pack("<4I", 0xFFFFFFFF, 1, 0, 0x80000000)
            + b"wispins1"
            + struct.pack("<4I", 1, 2, 1, 0)
        )
        cls.packet = pack(cls.tape)
        cls.sky = label("Test", cls.packet)

    def test_transforms(self):
        for i in range(len(MODES)):
            with self.subTest(mode=MODES[i]):
                self.assertEqual(transform(transform(self.tape, i), i, True), self.tape)
        repeated = self.tape[:99] + bytes(16384) + self.tape[-40:]
        self.assertEqual(
            unpack(pack(repeated, population=True), len(repeated)), repeated
        )

    def test_invalid_tapes(self):
        for bad in (self.tape[:-1], b"?" + self.tape[1:], self.tape + b"extra"):
            with self.assertRaises(ValueError):
                pack(bad)
        with self.assertRaisesRegex(ValueError, "limit"):
            unpack(self.packet, len(self.tape) - 1)
        with self.assertRaisesRegex(ValueError, "incomplete"):
            unpack(self.packet[:-1], len(self.tape))
        wrong_hash = bytearray(self.packet)
        wrong_hash[13] ^= 1
        with self.assertRaisesRegex(ValueError, "checksum"):
            unpack(wrong_hash, len(self.tape))

    def test_lost_repeated_and_reordered_pages(self):
        for n in (1, 4, 5, 11, MAX_PAGES):
            with self.subTest(n=n):
                data = random.Random(1).randbytes(n * CHUNK - 1)
                encoded = list(pages(data))
                self.assertEqual(len(encoded), n + (n + 3) // 4)
                remaining = encoded[(n + 3) // 4 :]
                self.assertEqual(
                    collect(remaining[::-1] + remaining)[: len(data)], data
                )
                with self.assertRaises(ValueError):
                    collect(remaining[1:])
        with self.assertRaises(ValueError):
            list(pages(bytes(MAX_PAGES * CHUNK + 1)))
        with self.assertRaisesRegex(ValueError, "mixed"):
            collect([next(pages(b"one")), next(pages(b"two"))])

    def test_fountain(self):
        packet = random.Random(1).randbytes(14 * fountain.SYMBOL - 1)
        encoded = list(fountain.pages(packet))
        self.assertEqual(len(encoded), 28)
        self.assertEqual(fountain.collect(encoded[14:][::-1]), packet)
        with self.assertRaises(fountain.InsufficientSymbols):
            fountain.collect(encoded[:13] * 2)
        with self.assertRaisesRegex(ValueError, "mixed"):
            fountain.collect([encoded[0], next(fountain.pages(b"other"))])
        with self.assertRaisesRegex(ValueError, "capacity"):
            list(fountain.pages(bytes(fountain.SYMBOL * fountain.MAX_SYMBOLS + 1)))

    def test_quality_one(self):
        with TemporaryDirectory() as tmp:
            path = Path(tmp) / "q1.jpg"
            static1.save(path, "Test", self.packet)
            self.assertEqual(unpack(read_image(path), len(self.tape)), self.tape)
            with Image.open(path) as im:
                self.assertEqual(im.size, (640, 640))
                self.assertEqual(im.quantization[0], [255] * 64)
                copy = jpeg(im, 1)
            path.write_bytes(copy)
            self.assertEqual(unpack(read_image(path), len(self.tape)), self.tape)
            with self.assertRaisesRegex(ValueError, "capacity"):
                static1.save(path, "Too big", bytes(1_173_747))

    def test_media(self):
        with TemporaryDirectory() as tmp:
            for name in (
                "compact.png",
                "cover.png",
                "cover.jpg",
                "clip.mp4",
                "orchard.mp4",
            ):
                with self.subTest(name=name):
                    path = Path(tmp) / name
                    if name == "orchard.mp4":
                        fountain.write_video(path, self.packet, orchard("Test"))
                        recovered = fountain.read_video(path)
                    elif name == "clip.mp4":
                        write_video(path, self.sky, self.packet)
                        recovered = read_video(path)
                    else:
                        save_image(
                            path,
                            None if name == "compact.png" else self.sky,
                            self.packet,
                        )
                        if name == "cover.jpg":
                            with Image.open(path) as im:
                                copy = jpeg(im, 30)
                            path.write_bytes(copy)
                        recovered = read_image(path)
                    self.assertEqual(unpack(recovered, len(self.tape)), self.tape)
