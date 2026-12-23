# Wisp cassettes

A cassette is a saved Wisp process you can recognize in a photo library.
The default movie carries a complete v0.9.0 tape in the water under its
title. The [silhouette experiment](#night-orchard) uses the entire frame
and recovered a suspended room from just the second half of a movie. No
link, metadata, audio track, starting image or generator is needed to decode it.
This is an experiment outside the VM. The normal tape format hasn't changed.

Use MP4 if the recipient might get a smaller version. Use JPEG if the
dimensions will stay fixed. Send the original file or a ZIP when the data
matters. These are **local transcodes**. We haven't tested iOS Photos, X
or Messenger. Cropping, borders, overlays and aggressive compression can
destroy the data. A screenshot of a movie only contains one page.

**Treat a cassette like executable code.** Anyone with the picture can read
the heap, including private data. The checksum detects damage, not authorship.
The Python reader never evaluates a tape. Outside the cassette sandbox,
only run checkpoints you trust, including with `wisp drive` and the IDE.
The default 32 MiB limit applies to raw tape bytes, not peak memory.

## Play a cassette in the browser

Open the [player](https://mbrock.github.io/wisp/cassette/) and choose how
to load your cassette. Decoding happens on your device.

* **Photo library** reads either movie profile, both PNG formats and
  full-size cassette JPEGs.
* **Open .tape** reads a raw v0.9.0 snapshot.
  For raw files the player computes a fingerprint, with no checksum to compare.
  The browser rejects tapes over 32 MiB, including the million-engine demo.
* **Send to camera** loops the original packed checkpoint as high-contrast
  WRQ1 pages, up to 108,000 packed bytes. On a second device use **Scan
  with camera** over HTTPS. Face the screen straight on, with one pink
  square in each quadrant. The camera reads this marked transfer screen,
  not a bare movie or still. Anyone who can see it can copy the tape.
  Scanning stops on success, cancel, hiding the page or after 90 seconds.

For an example, choose **Night Orchard**. The browser recovers the native
tape from the MP4, checks its SHA-256 and restores it in Wisp Wasm. Each
ink wakes a separate copy of the two waiting tasks. Receipt 42 is local
and simulated. **Save movie** opens the system share sheet where file
sharing is available (look for Save Video on iOS), or downloads the MP4.

To test locally, run `npm ci` in `web`, then `make pages` and
`node --test web/cassette/{test,sandbox-test}.mjs` from the root with Node 24 and FFmpeg.
Serve `web/pages` and open `/cassette/`. The regression reads only the
second half of the shipped movie, in reverse page order, then relays the
recovered packet through a simulated skewed screen with a damaged patch.
Live camera tests so far used a virtual Chromium camera. WebKit touch
emulation exercises library files, not physical iOS hardware or Photos.

## Play your own tape

Open [Last Signal](https://mbrock.github.io/wisp/cassette/#signal) and
choose **Play in sandbox**. Pick a station, answer the call and evaluate
`*calls*` in the console. Play again and it becomes 2. **Rewind**, then
**Console only**, and it's 0. Save original and camera relay always use
the input, never the modified copy. Last Signal uses the same path as an
unknown file. Only the exact Silver Valley image selects a custom interface,
which also runs its Lisp in the sandbox.

A tape is a heap, not a startup script. Play calls `cassette-main` in
the saved package if present. Otherwise, or if you choose Console only,
enter one Wisp form at a time, e.g. `(room-turn 0 0 0)` for a Town room.
Definitions and mutations persist in the session. The restored code controls
the meaning of your input and can print misleading text. Don't enter secrets.

```lisp
(defun cassette-main ()
  (let ((station (send! :choose (vector "Tune in?" "Harbor" "Moon"))))
    (if (eq? station 1) "The lighthouse calls." "Someone is counting down.")))
```

Play installs the `:choose` effect handler. A question (up to 512 UTF-8
bytes) and one to four button labels (64 bytes each) leave the VM. The
continuation stays in Wisp. A click resumes it once with a **one-based**
index. Return a string for plain text or any printable Wisp value. To make
the [full example](../../web/cassette/signal.wisp) from the repository root:

```sh
core/zig-out/bin/wisp drive - signal.tape < web/cassette/signal.wisp
python benchmarks/tapes/cassette.py pack signal.tape signal.png --title 'Last Signal'
```

### Draw a turn

Open [Starwake](https://mbrock.github.io/wisp/cassette/#starwake), choose
**Play in sandbox** and steer with the buttons or arrow keys. Each move
brings the nearest row under the boat. Collect six stars in twelve moves
and reach port with at least one life. **Save PNG** gives you the whole
game to load from Photos. Keep the original pixels intact.

The [Wisp program](../../web/cassette/starwake.wisp) builds the sunset and
compiles the sprites before the snapshot. On each turn it draws a new
picture and waits inside `send!` for the next move. To change the course,
edit `*chart*` (`*` for stars, `x` for mines, first row nearest) and repack:

```sh
core/zig-out/bin/wisp drive - starwake.tape < web/cassette/starwake.wisp
python benchmarks/tapes/cassette.py pack starwake.tape starwake.png --title Starwake
```

Any tape can put a drawing before the question in `:choose`. This one
paints a red square on black and waits for a button press:

```lisp
(defun cassette-main ()
  (let ((drawing (vector (vector 72 56 16 16 16711680))))
    (send! :choose (vector drawing "See the square?" "Yes" "No"))))
```

Each frame starts black. Supply up to 2,048 rectangles in paint order,
each a vector of `x y width height rgb` integers. Coordinates start at
the top left. Rectangles must have positive area and fit inside 160×128.
Pack color as red × 65536 + green × 256 + blue, with 8 bits per channel.
While the display or its buttons have focus, an arrow key selects the
first label beginning with the matching arrow (`←`, `↑`, `→`, `↓`). The
tape receives the same choice index as a tap. A plain question or return
restores the original cover.

### The sandbox boundary

* The media reader checks dimensions, lengths and any embedded checksum.
  It never runs Wisp. Treat the restored heap as hostile even after verification.
* Each playback uses a fresh worker and the player's fixed, import-free
  [freestanding Wasm module](../../core/sandbox.zig). The guest supplies no
  code to JavaScript, no import table and no URLs. Web jets and file I/O
  are unavailable. `write` goes to the turn's text buffer. Fresh symbols use
  deterministic local keys, unsuitable as secrets or globally unique IDs.
* The worker checks lengths and response kinds outside Wasm. Console results
  cannot request buttons or pictures. The page renders guest strings as text
  and gets only a copy of the pixels the VM painted. There is no
  grant for the camera, browser objects, network, storage, clock or randomness.
* Limits: 128 MiB linear memory per VM, 4 KiB source, 8 KiB combined text
  and at most one 80 KiB RGBA frame per turn. The page terminates a worker
  after three seconds per operation, including restore and printing.
  Waiting for a person costs no running turn.
  Browser timers may be delayed in background tabs. Stop or eject discards the
  worker. These limits do not cap browser media decoding or total tab memory.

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
| Q1 JPEG, 640² to 4096² | Up to 1,173,746 | 45,321 at 640² | Ten successive quality-1 re-saves |
| H.264, 960², 24 fps | 232,320 in 30 s | 658,238 in 3.5 s | 360², 15 fps at CRF 34; failed at 39 |
| Compact PNG, up to 4096² | 50,331,648 | Varies with packet | Original pixels only |

The default movie and city labels show packed bytes and the first eight hex digits of the raw
tape's SHA-256. The 45-byte `WTC1` header contains a mode, both lengths
and the full digest. Validate the recovered bytes before loading them.

## A game in a quality-1 JPEG

Save [Starwake](starwake-q1.jpg) at its original size, open **Photo library**
in the [player](https://mbrock.github.io/wisp/cassette/) and choose **Play in
sandbox**. The player reads the same tape from the JPEG pixels as from the
original PNG. Use `--q1` to write this format. Both readers detect it by size.

```sh
python $B/cassette.py pack $D/tapes/edition.tape $D/valley-q1.jpg --q1 --title 'Silver Valley'
python $B/cassette.py unpack $D/valley-q1.jpg $D/valley-q1.tape
cmp $D/tapes/edition.tape $D/valley-q1.tape
OPENBLAS_NUM_THREADS=1 python $B/q1_limit.py
```

At Pillow quality 1 both quantization tables were all 255. Even high
frequencies have the same price as low ones. In each 8 × 8 brightness
block we split the 64 frequencies into four groups of 16. Each group
has three strong waves. Their positions encode 9 bits (512 of 560 triples)
and their signs another 3. That's 48 bits per block before Reed–Solomon.
The sunset uses color, leaving brightness for the tape. The label occupies
the top eighth, capped at 256 pixels. Sides advance by 128, skipping 1920
so the original city JPEGs still work.

| Contents | Tape bytes | Packed bytes | Side | JPEG bytes |
|---|---:|---:|---:|---:|
| Silver Valley | 104,527 | 25,021 | 640 | 45,321 |
| Starwake | 118,911 | 27,593 | 768 | 64,765 |
| 32,768 sleeping engines | 20,423,190 | 53,617 | 1024 | 114,795 |
| 1,000,000 sleeping engines (`--population`) | 620,107,030 | 90,481 | 1280 | 179,081 |
| 2,048 landscapes | 7,701,014 | 864,345 | 3584 | 1,464,614 |
| Town with 1 MiB of pseudorandom data in Base64 | 1,502,681 | 1,096,261 | 3968 | 1,805,827 |

Every packet above survived ten successive quality-1 saves with Pillow.
Native Wisp woke all million engines from the tenth copy. That heap is
highly repetitive and exceeds the browser's 32 MiB limit. To isolate the
channel, `q1_limit.py` skips compression and fills the entire field with
pseudorandom bytes. It recovered 1,173,746 bytes from a 1,927,366-byte
4096² JPEG and its tenth copy. The worst repair block in that copy had
15 wrong bytes out of 255; the code can correct 26.

The same script tries an unlabeled grayscale variant with 64 bits per
block and less redundancy. It recovered 2,014,880 bytes once, then **all
8,224 repair blocks** exceeded their budget after one re-save. This variant
stays in the benchmark. Even the labeled format depends on the encoder
and pixel grid: direct copies of Starwake at quality 75 and 90 worked,
but quality 10 failed, as did resizing from 768 to 767 and back.

## Night Orchard

The picture can move through every cell. A cell's brightness tells you
whether it belongs to the black or white part of the drawing. Its distance
from mid-gray tells you the bit. Zero uses 8 or 247; one uses 64 or 191.
You can even invert the movie without changing the message. The original
animation zooms into an apple, follows its seed and returns through the
new tree. The data changes at four pages per second, the picture at 24 fps.

```sh
python $B/cassette.py pack $D/tapes/edition.tape $D/night.mp4 --silhouette --title 'Night Orchard'
ffmpeg -ss 3.5 -i $D/night.mp4 -map_metadata -1 -an -vf 'scale=320:240,fps=15' \
  -c:v libx264 -crf 28 -pix_fmt yuv420p $D/half.mp4
python $B/cassette.py unpack $D/half.mp4 $D/half.tape --silhouette
cmp $D/tapes/edition.tape $D/half.tape
python $B/erasures.py $D/tapes/edition.tape
```

Each page carries one 1,800-byte [RaptorQ](https://www.rfc-editor.org/rfc/rfc6330)
symbol. Reed–Solomon repairs local damage, a CRC rejects broken pages, and
RaptorQ replaces missing pages across the whole clip. `--silhouette` writes
one repair symbol per source symbol, up to 108,000 packed bytes in 30 s.
The regular square cassette still fits more data per second.

* The 25,021-byte packet made 14 source and 14 repair pages in seven
  seconds. All 15 page-aligned 3.5-second excerpts restored the original
  tape after separate 320×240 transcodes. The last 148,005-byte excerpt
  contained only repairs. Its room accepted ink 3 and receipt 42. Starting
  0.25 s later left only 13 symbols, which the reader rejected.
* The million-engine run used 51 source and 51 repair pages. The same
  transcode starting at 12.75 s left 510,490 bytes. That half also restored
  the exact heap and all one million replies. Use `--population --max-mib 600`
  when packing and `--max-mib 600` when unpacking, both with `--silhouette`.

**Equal redundancy comparison.** Keep only 14 source and four repair pages
for both schemes and enumerate every possible loss pattern. XOR can lose
at most one page from each of four groups. RaptorQ can use the other groups'
spare capacity. The table counts exact recoveries before video compression.

| Pages lost | Patterns | Grouped XOR | RaptorQ |
|---:|---:|---:|---:|
| 1 | 18 | 18 | 18 |
| 2 | 153 | 120 | 153 |
| 3 | 816 | 350 | 816 |
| 4 | 3,060 | 375 | 3,047 |

Fourteen distinct symbols aren't a guarantee. From the full 28, 996 of
1,000 seeded random 14-symbol subsets decoded, versus 1,000 of 1,000 with
15. Duplicate frames don't count.

**Bad Apple!! edge study.** We analyzed [6,572 existing 480×360 frames](https://github.com/bleov/bad-apple-frames/tree/53c67e36658ad03c4e5edf015ed53fc9b00d53e6/frames)
as binary masks. This is a box-filter model, separate from the H.264 tests
on the original Orchard animation. In a 3×3 cell, two pixels on the other
side of an edge can turn a zero into a one when averaged. With six masks
per page, 5,789 frames were within the correction budget and 37 of 39 full
168-frame groups supplied enough symbols. Giving each cell its majority
color eliminates that source of mixing while changing only 0.557% of the
mask pixels. That is why Orchard draws directly on the 160×120 grid.
To repeat, pass the directory of numbered JPEGs as a second argument to
`erasures.py`. The experiment reports counts and doesn't export footage.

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

The default city JPEG uses 48 bits per 8 × 8 block in low-frequency brightness
coefficients. The colors carry the reflection. Both JPEG and MP4 spread
neighboring bytes across Reed–Solomon blocks, each with 203 data and 52
repair bytes. A block can correct 26 bad bytes. The unlabeled 1920 × 1600
field sweep also tests 24 bits per block and two to 32 brightness levels
per pixel. Capacity ranged from 114,492 bytes at quality 10 to 1,528,387
at quality 98. Those settings describe individual successful copies, not
guaranteed thresholds. The CLI reads only its two labeled JPEG formats.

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
