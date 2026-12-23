// WTC1, the inverse of benchmarks/tapes/packing.py. Treat every length,
// including the ones inside the decompressed tape, as untrusted.
import { XzReadableStream } from "xz-decompress";
import { initSync, BrotliDecStream } from "brotli-dec-wasm/web";
import brotli from "brotli-dec-wasm/web/bg.wasm";

export const view = b => new DataView(b.buffer, b.byteOffset, b.byteLength);
export const hex = b => Array.from(b, n => n.toString(16).padStart(2, "0")).join("");
export const hash = async b => new Uint8Array(await crypto.subtle.digest("SHA-256", b));
const widths = [2, 5, 5, 5, 2, 2, 3, 6, 5, 2];
const columns = 1 + widths.reduce((a, b) => a + b);
const header = 96;

function check(ok) {
  if (!ok) throw Error("Damaged or unsupported Wisp tape. Try the original file.");
}

async function expand(body, limit, population) {
  const stream = new XzReadableStream(new Blob([body]).stream()).getReader();
  const out = new Uint8Array(limit);
  let used = 0;
  for (;;) {
    const { value, done } = await stream.read();
    if (done) break;
    check(used + value.length <= limit);
    out.set(value, used);
    used += value.length;
  }
  if (!population) {
    check(used === limit);
    return out;
  }
  initSync({ module: brotli });
  const decoder = new BrotliDecStream();
  const result = decoder.dec(out.subarray(0, used), limit + 1);
  check(result.code === 1 && result.input_offset === used && decoder.total_out() === limit);
  const bytes = result.buf;
  result.free();
  decoder.free();
  return bytes;
}

function restore(data, mode) {
  const tape = mode === 4 ? data.subarray(columns) : data;
  const v = view(tape);
  const u32 = i => v.getUint32(i, true);
  const text = (i, n) => new TextDecoder().decode(tape.subarray(i, i + n));
  check(text(0, 32) === "wisp tape v0.9.0\n".padEnd(32, "\0"));
  const sizes = [u32(44), ...widths.flatMap((w, i) => Array(w).fill(u32(56 + 4 * i)))];
  const start = header + u32(40);
  const end = start + 4 * sizes.reduce((a, b) => a + b);
  check(end <= tape.length);

  function undo(offset, count, method) {
    check(method <= 3 && Number.isInteger(count));
    if (method & 1) {
      const planes = tape.slice(offset, offset + count * 4);
      for (let j = 0; j < 4; j++) {
        for (let i = 0; i < count; i++) tape[offset + 4 * i + j] = planes[j * count + i];
      }
    }
    if (method & 2) {
      let sum = 0;
      for (let i = offset; i < offset + count * 4; i += 4) {
        sum = (sum + u32(i)) >>> 0;
        v.setUint32(i, sum, true);
      }
    }
  }
  if (mode === 4) {
    let offset = start;
    sizes.forEach((n, i) => {
      undo(offset, n, data[i]);
      offset += 4 * n;
    });
  } else {
    undo(start, (tape.length - start) / 4, mode === 5 ? 3 : mode);
  }
  check(end === tape.length || (end + 16 <= tape.length && text(end, 8) === "wispins1" &&
    end + 16 + 8 * u32(end + 8) === tape.length));
  return tape;
}

export async function rawTape(file) {
  if (file.size > 32 << 20) throw Error("Choose a tape up to 32 MiB.");
  check(file.size >= header);
  const tape = restore(new Uint8Array(await file.arrayBuffer()), 0);
  return { tape, digest: hex(await hash(tape)) };
}

export async function unpack(bytes, tag) {
  check(bytes.length >= 45 && view(bytes).getUint32(0) === 0x57544331);
  const mode = bytes[4], size = view(bytes).getUint32(5), length = view(bytes).getUint32(9);
  if (size > 32 << 20) throw Error("This tape expands beyond 32 MiB. Use the desktop cassette tool.");
  check(mode <= 5 && size >= header && length > 0 && 45 + length <= bytes.length);
  const packet = bytes.subarray(0, 45 + length);
  if (tag) check(hex((await hash(packet)).subarray(0, 8)) === tag);
  const limit = size + (mode === 4 ? columns : 0);
  const tape = restore(await expand(packet.subarray(45), limit, mode === 5), mode);
  const digest = hex(await hash(tape));
  check(digest === hex(packet.subarray(13, 45)));
  return { tape, digest, packet };
}
