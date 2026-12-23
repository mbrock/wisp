# Wisp cassettes

A cassette is a saved Wisp process you can recognize in a photo library.
The title stays visible throughout the clip. The water below the horizon
holds a complete v0.9.0 tape, including its suspended computations. No
link, metadata, audio track, starting image or generator is needed to decode it.
This is an experiment outside the VM. The normal tape format hasn't changed.

Use MP4 if the recipient might get a smaller version. Use JPEG if the
dimensions will stay fixed. Send the original file or a ZIP when the data
matters. These are **local transcodes**. We haven't tested iOS Photos, X
or Messenger. Cropping, borders, overlays and aggressive compression can
destroy the data. A screenshot of a movie only contains one page.

**Treat a cassette like executable code.** Anyone with the picture can read
the heap, including private data. The checksum detects damage, not authorship.
The Python reader never evaluates a tape. Only run checkpoints you trust.
The default 32 MiB limit applies to raw tape bytes, not peak memory.

## Make a movie, then resume the room

From the repository root, with Zig 0.17.1, Python 3.12 and FFmpeg with libx264:

```sh
(cd core && zig build -Doptimize=fast -Dbytecode)
B=benchmarks/tapes
D=$B/out
python3 -m venv $B/.venv
. $B/.venv/bin/activate
python -m pip install -r $B/requirements.txt
python $B/samples.py $D/tapes
python $B/cassette.py pack $D/tapes/edition.tape $D/valley.mp4 --title 'Silver Valley'
python $B/cassette.py unpack $D/valley.mp4 $D/recovered.tape
cmp $D/tapes/edition.tape $D/recovered.tape
W=core/zig-out/bin/wisp
echo '(room-turn 0 2 3)' | $W drive $D/recovered.tape $D/order.tape
echo '(room-turn 0 3 42)' | $W drive $D/order.tape $D/done.tape
```

The sample room has already chosen landscape 3379. Choose ink 3, then
acknowledge the print with receipt 42. The last reply should be
`#<2 0 0 4 3379 3 42 1>`. This simulates the receipt; it issues no physical
print. The tape captures the Lisp side, not the host database or I/O.

Substitute `.jpg` or `.png` on both commands. `--compact` instead of
`--title` puts three bytes into each RGB pixel of a square PNG. The CLI
refuses existing outputs. Keep the original extension when saving copies.

| Carrier | Packed capacity, bytes | Silver Valley file, bytes | What survived here |
|---|---:|---:|---|
| PNG, 960² | 399,360 | 971,213 | Original pixels only |
| JPEG, 1920² | 119,161 | 1,577,320 | Re-save at quality 25; failed at 20 |
| H.264, 960², 24 fps | 232,320 in 30 s | 658,238 in 3.5 s | 360², 15 fps at CRF 34; failed at 39 |
| Compact PNG, up to 4096² | 50,331,648 | Varies with packet | Original pixels only |

The label shows packed bytes and the first eight hex digits of the raw
tape's SHA-256. The 45-byte `WTC1` header contains a mode, both lengths
and the full digest. Validate the recovered bytes before loading them.

## Why a million waits fit and 2,048 landscapes don't

Wisp already writes each table one field at a time, even on a row-backed
heap. Like Parquet's delta and byte-stream split encodings, we can store
successive differences or put the low bytes together, then the next bytes,
and so on. The result is one XZ stream, with no Parquet dependency or
random column access. These numbers exclude the 45-byte header.

| Checkpoint | Raw | Plain XZ | Delta + planes | Per column | Smallest XZ input transform |
|---|---:|---:|---:|---:|---|
| Silver Valley | 104,527 | 24,976 | 31,564 | 25,132 | Plain |
| 1,024 waits | 741,910 | 60,024 | 40,860 | 35,168 | Per column |
| 32,768 waits | 20,423,190 | 795,944 | 55,880 | 53,572 | Per column |
| 2,048 landscapes | 7,701,014 | 1,169,464 | 1,001,840 | 1,106,024 | Delta alone: 864,300 |
| 256 KiB of random bytes as Base64 in the room | 454,105 | 293,104 | 299,904 | 293,408 | Plain |

For the waits, most of the win comes from the two simple transforms
together. Choosing separately for each column saves another 2,308 bytes at
32,768. The selector estimates cost with fast DEFLATE, so it can miss the
best choice for XZ. The default writer tries all five options (including
planes alone) and keeps the smallest. It optimizes for size, not save time.

Each synthetic engine has a separate ticket and capture. The sleepers all
run the same code and retain two predictable integers. The artists retain
774 terrain heights apiece. The latter would need a compact PNG or a denser
experimental channel. A count of processes alone predicts very little.

## The million-engine stress test

Allow several GiB of working memory and disk. Continue from the generated
samples above. The two growth steps determine the heap ordering.

```sh
echo '(grow 32769 250000 nil)' | $W drive $D/tapes/wait32768.tape $D/quarter.tape
echo '(grow 250001 1000000 nil)' | $W drive $D/quarter.tape $D/million.tape
python $B/cassette.py pack $D/million.tape $D/million.mp4 \
  --title '1,000,000 sleepers' --population --max-mib 600
ffmpeg -ss 2.5 -i $D/million.mp4 -an -map_metadata -1 -vf 'scale=360:360,fps=15' \
  -c:v libx264 -crf 34 -pix_fmt yuv420p $D/cut.mp4
python $B/cassette.py unpack $D/cut.mp4 $D/back.tape --max-mib 600
cmp $D/million.tape $D/back.tape
echo '(wake 1000000 0)' | $W drive $D/back.tape $D/spent.tape
```

Here, XZ on delta + planes took 239,040 bytes. Brotli 6 on the same bytes
took 175,167. The Brotli output itself repeated enough that XZ reduced it
to 90,436. `--population` selects that last recipe directly. It also fit a
174² compact PNG. This is a deliberately regular workload.

The original 12-second MP4 occupied 1,963,986 bytes. After removing the
first ten pages and re-encoding, 495,798 bytes remained. We recovered all
620,107,030 tape bytes and resumed every engine. `#<0 17465000>` means no
engines left and the sum of IDs 1 through 1,000,000 plus 17 per reply,
modulo 100,000,007. The two Town tasks are separate from this count.

## How much damage can the pixels take?

Each video page lasts six frames. Its 240 × 104 light or dark cells carry
2,420 payload bytes plus a packet ID, page counts/position, CRC and repair
bytes. Readers sample the center of each cell, sharpen against its neighbors
and threshold at the frame mean. They ignore duplicates and reorder by ID.
Each group of up to four data pages has one XOR page. The writer alternates
groups so a trim takes one page from each. Silver Valley survived losing
the first 0.75 s at 480², 15 fps, CRF 30. Losing 1 s cost two pages in the
same group and the reader rejected it.

The JPEG uses 48 bits per 8 × 8 block in low-frequency brightness
coefficients. The colors carry the reflection. Both JPEG and MP4 spread
neighboring bytes across Reed–Solomon blocks, each with 203 data and 52
repair bytes. A block can correct 26 bad bytes. The unlabeled 1920 × 1600
field sweep also tests 24 bits per block and two to 32 brightness levels
per pixel. Capacity ranged from 114,492 bytes at quality 10 to 1,528,387
at quality 98. Those settings describe individual successful copies, not
guaranteed thresholds. The CLI reads only its labeled JPEG format.

```sh
python -m unittest discover -s $B
python $B/measure.py $D/tapes > $D/sizes.csv
python $B/transcode.py $D/tapes/edition.tape > $D/transcodes.csv
```

[sizes.csv](sizes.csv) checks 11 tapes × 3 compressors × 5 transforms byte
for byte. Timings are single observations including the transform and its
inverse. [transcodes.csv](transcodes.csv) records successes and failures
for independent copies of the original, not a chain of successive saves.
For unlabeled fields it checks even the deterministic padding. The run used
Linux x86-64, Python 3.12, NumPy 2.5.5, Pillow 13, Brotli 1.2.1, the optional
compiled `creedsolo` accelerator and FFmpeg 7.1.6. Pure Python `reedsolo`
also works. Different builds and encoders can change the results.
