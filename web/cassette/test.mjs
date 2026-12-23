// Run after make pages. Use the actual bundled worker and shipping movie,
// with FFmpeg in place of the browser's video element.
import assert from "node:assert/strict";
import { execFileSync } from "node:child_process";
import { test } from "node:test";
import { display } from "./optics.mjs";
import { printShop, silverValley } from "./room.mjs";
import { open } from "./worker-test-helper.mjs";

const pages = new URL("../pages/", import.meta.url);
async function reader(name) {
  globalThis.self = globalThis;
  await import(new URL(`cassette/reader.js?${name}`, pages));
  const receive = self.onmessage;
  return (kind, frame) => new Promise((resolve, reject) => {
    globalThis.postMessage = resolve;
    receive({ data: { kind, frame } }).catch(reject);
  });
}

// Render the sender at four pixels per cell, shear the projection, then
// obscure a patch of the data. The receiver gets only the resulting pixels.
function camera(page) {
  const width = 800, height = 600, data = new Uint8ClampedArray(width * height * 4);
  const screen = {
    fillRect(x, y, w, h) {
      const pixel = { white: 0xffffffff, "#111": 0xff111111, "#ff00ce": 0xffce00ff }[this.fillStyle];
      const pixels = new Uint32Array(data.buffer);
      for (let row = y * 4; row < (y+h) * 4; row++) {
        const start = (20 + row) * width + 16 + Math.floor(row / 12) + x * 4;
        pixels.fill(pixel, start, start + 4 * w);
      }
    },
  };
  display(screen, page);
  screen.fillStyle = "#111";
  screen.fillRect(45, 28, 16, 6);
  return { data, width, height };
}

test("recover Night Orchard from only repair frames, fork the native room, relay it", async t => {
  const width = 960, height = 720, stride = width * height * 4;
  const frames = execFileSync("ffmpeg", ["-v", "error", "-ss", "3.5", "-i",
    new URL("cassette/night-orchard.mp4", pages).pathname, "-vf", "fps=4", "-pix_fmt", "rgba",
    "-f", "rawvideo", "-"], { maxBuffer: stride * 15 });
  assert.equal(frames.length, stride * 14);
  const read = await reader("movie");
  const page = i => read("movie", { width, height, data: frames.subarray(i * stride, (i+1) * stride) });
  for (let i = 13; i >= 1; i--) assert.equal((await page(i)).found, 14 - i);
  assert.equal((await page(1)).tape, undefined);
  const result = await page(0);
  assert.equal(result.digest, silverValley);
  assert.equal(result.tape.length, 104527);
  const shop = await printShop(async form => (await open(t, result.tape)).eval(form), result.digest);
  assert.equal(shop.tasks, 2);
  for (const ink of ["Moonrise", "Vermilion", "Marigold"]) {
    const proof = await shop.print(ink);
    assert.ok(proof.svg.includes(`Silver Valley · ${ink}`));
    assert.equal(proof.receipt, 42);
    assert.equal(proof.tasks, 0);
  }
  const { pages: loop } = await read("send");
  const scan = await reader("camera");
  let copy;
  for (const raw of loop.slice(14)) copy = await scan("scan", camera(raw));
  assert.deepEqual(copy.tape, result.tape);
});

function photo(path, side = 960) {
  const data = execFileSync("ffmpeg", ["-v", "error", "-i", new URL(path, pages).pathname,
    "-pix_fmt", "rgba", "-f", "rawvideo", "-"], { maxBuffer: side * side * 4 });
  return { data, width: side, height: side };
}

test("sail, sink, restart and light the beacon from the pixels of Starwake", async t => {
  const read = await reader("starwake");
  const { tape, canSend } = await read("photo", photo("cassette/starwake.png"));
  assert.ok(canSend);
  const q1 = await read("photo", photo("../../benchmarks/tapes/starwake-q1.jpg", 768));
  assert.deepEqual(q1.tape, tape);
  const vm = await open(t, tape);
  const first = await vm.run({ kind: "play" });
  assert.deepEqual(first.choices, ["← Left", "↑ Ahead", "→ Right"]);
  const move = index => vm.run({ kind: "answer", index });
  let turn;
  for (let i = 0; i < 6; i++) turn = await move(2);
  assert.match(turn.question, /Shipwreck/);
  assert.deepEqual((await move(1)).pixels, first.pixels);
  for (const step of "111333311123") turn = await move(Number(step));
  assert.match(turn.question, /lit the beacon/);
  assert.notDeepEqual(turn.pixels, first.pixels);
  assert.equal((await move(2)).text, "9 stars · 2 lives");

  // The same screen used to reappear with every prior picture still in
  // the continuation. Intercept :choose in Lisp and inspect both waits.
  const replay = await vm.eval(`(do
    (defun depth (k) (if (top? k) 0 (+ 1 (depth (ktx-hop k)))))
    (defun catch-choice (q k) k)
    (defun resume-at (k n) (call-with-prompt :choose (fn () (call k n)) #'catch-choice))
    (defun drift (k n)
      (if (eq? n 0) (resume-at k 1) (drift (resume-at k 2) (- n 1))))
    (let ((k (call-with-prompt :choose #'cassette-main #'catch-choice)))
      (eq? (depth k) (depth (drift k 6)))))`);
  assert.equal(replay.text, "T");
});

test("play the unpinned PNG and its raw tape, rejecting damaged file layouts", async t => {
  const read = await reader("signal");
  const { tape, digest } = await read("photo", photo("cassette/signal.png"));
  const raw = await read("tape", new Blob([tape]));
  assert.equal(raw.digest, digest);
  assert.notEqual(raw.digest, silverValley);
  assert.equal(raw.canSend, undefined);
  const vm = await open(t, raw.tape);
  assert.ok(vm.entry);
  assert.equal((await vm.eval("*calls*")).text, "0");
  assert.match((await vm.run({ kind: "play" })).question, /Midnight/);
  assert.match((await read("tape", new Blob([tape.slice(0, -1)]))).error, /Damaged/);
  assert.match((await read("tape", { size: (32 << 20) + 1 })).error, /32 MiB/);
});

test("reject oversized and broken photo packets before handing anything to Wisp", async () => {
  const read = await reader("photo");
  const data = new Uint8Array(4 * 4 * 4);
  data.set([87, 84, 67, 255, 49, 0, 2, 255, 0, 0, 1]); // WTC1, mode 0, 32 MiB + 1
  const photo = () => read("photo", { data, width: 4, height: 4 });
  assert.match((await photo()).error, /32 MiB/);
  data[6] = 0;
  assert.match((await photo()).error, /Damaged/);
});
