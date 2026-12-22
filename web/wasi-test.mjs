// deno run web/wasi-test.mjs
import assert from "node:assert/strict";
import WASI from "./wasi.js";

const wasi = new WASI();
const memory = new WebAssembly.Memory({ initial: 1 });
wasi.setMemory(memory);
const { fd_write } = wasi.exports();
const view = new DataView(memory.buffer);
function write(fd, ...chunks) {
  let ptr = 128;
  chunks.forEach((bytes, i) => {
    view.setUint32(8 * i, ptr, true);
    view.setUint32(8 * i + 4, bytes.length, true);
    new Uint8Array(memory.buffer, ptr, bytes.length).set(bytes);
    ptr += bytes.length;
  });
  assert.equal(fd_write(fd, 0, chunks.length, 64), 0);
  assert.equal(view.getUint32(64, true), ptr - 128);
}

const lines = [];
const { log, warn } = console;
try {
  console.log = line => lines.push(line);
  console.warn = line => lines.push(`err: ${line}`);
  const bytes = s => new TextEncoder().encode(s);
  write(1, bytes("first\n\nsecond\npart"), bytes("ial"));
  write(2, bytes("warning\n"));
  write(1, [0xc3]);
  write(1, [0xa9, 10]);
  assert.deepEqual(lines, ["first", "", "second", "err: warning", "partialé"]);
} finally {
  Object.assign(console, { log, warn });
}
