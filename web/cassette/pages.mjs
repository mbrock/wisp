import { initSync, Decoder, Encoder } from "raptorq";
import wasm from "raptorq/raptorq_bg.wasm";
import Field from "@zxing/library/esm/core/common/reedsolomon/GenericGF.js";
import ReedSolomonDecoder from "@zxing/library/esm/core/common/reedsolomon/ReedSolomonDecoder.js";
import ReedSolomonEncoder from "@zxing/library/esm/core/common/reedsolomon/ReedSolomonEncoder.js";
import { view, hash, hex } from "./packet.mjs";

const rs = new ReedSolomonDecoder(Field.QR_CODE_FIELD_256);
const symbol = 1800, magic = 0x57525131; // WRQ1
export const relayLimit = 60 * symbol;
initSync(wasm);

function crc(bytes) {
  let sum = -1;
  for (const b of bytes) {
    sum ^= b;
    for (let j = 0; j < 8; j++) sum = (sum >>> 1) ^ (sum & 1 ? 0xedb88320 : 0);
  }
  return ~sum >>> 0;
}

// Spatial neighbors belong to different Reed–Solomon groups. Most movie
// pages are pristine; only run the polynomial decoder after a CRC failure.
export function repair(raw, correct = true) {
  const groups = Math.floor(raw.length / 255);
  const block = new Int32Array(255), out = new Uint8Array(groups * 203);
  for (let i = 0; i < groups; i++) {
    for (let j = 0; j < 255; j++) block[j] = raw[i + j * groups];
    if (correct) rs.decode(block, 52);
    out.set(block.subarray(0, 203), i * 203);
  }
  return out;
}

function page(raw) {
  for (const correct of [false, true]) {
    let data;
    try { data = repair(raw, correct); } catch { return; }
    const body = data.subarray(0, -4);
    if (crc(body) === view(data).getUint32(body.length)) return body;
  }
}

// The square movie groups up to four data pages with one XOR page.
function assemble(pages, count) {
  const chunk = 2420, packet = new Uint8Array(count * chunk);
  for (let i = 0, slot = 0; i < count; i += 4, slot += 5) {
    const n = Math.min(4, count - i);
    let missing = -1;
    for (let j = 0; j < n; j++) {
      const bytes = pages.get(slot + j);
      if (bytes) packet.set(bytes, (i + j) * chunk);
      else if (missing >= 0) return;
      else missing = j;
    }
    if (missing < 0) continue;
    const parity = pages.get(slot + n);
    if (!parity) return;
    const start = (i + missing) * chunk;
    packet.set(parity, start);
    for (let j = 0; j < n; j++) {
      if (j === missing) continue;
      for (let k = 0; k < chunk; k++) packet[start + k] ^= packet[(i + j) * chunk + k];
    }
  }
  return packet;
}

export class Collector {
  pages = new Map();

  receive(raw) {
    const data = page(raw);
    if (!data) return;
    const v = view(data), fountain = raw.length === 2400;
    let size, count, number, tag;
    if (fountain) {
      size = v.getUint32(4);
      count = Math.ceil(size / symbol);
      number = v.getUint32(19);
      if (v.getUint32(0) !== magic || !count || count > 60 || number >= count * 2) return;
      tag = hex(data.subarray(8, 16));
    } else {
      count = v.getUint16(8);
      number = v.getUint16(10);
      if (!count || count > 96 || number >= count + Math.ceil(count / 4)) return;
      tag = hex(data.subarray(0, 8));
    }
    const key = `${tag}:${size}:${count}`;
    if (this.key && this.key !== key) throw Error("Two cassettes in view. Start again with just one.");
    this.key = key;
    if (this.pages.has(number)) return;
    this.pages.set(number, data.subarray(fountain ? 19 : 12));
    let packet;
    if (fountain) {
      // raptorq 1.7 uses the padded internal ID for repairs. WRQ1 and
      // raptorq 2 use the wire ID (RFC 6330 §5.3.1, Table 2 up to K=60).
      if (number >= count) {
        const padded = [10,12,18,20,26,30,32,36,42,46,48,49,55,60].find(k => k >= count);
        v.setUint32(19, number + padded - count);
      }
      this.decoder ??= Decoder.with_defaults(BigInt(size), symbol);
      packet = this.decoder.decode(this.pages.get(number));
      if (packet) this.decoder.free();
    } else if (this.pages.size >= count) {
      packet = assemble(this.pages, count);
    }
    return { found: this.pages.size, count, packet, tag };
  }
}

// Re-broadcast a recovered packet as ordinary WRQ1 pages, with black and
// white cells instead of a four-level drawing for the optical link.
export async function relay(packet) {
  if (packet.length > relayLimit) throw Error("Too large for camera transfer.");
  const tag = (await hash(packet)).subarray(0, 8);
  const encoder = Encoder.with_defaults(packet, symbol);
  const symbols = encoder.encode(Math.ceil(packet.length / symbol));
  encoder.free();
  const code = new ReedSolomonEncoder(Field.QR_CODE_FIELD_256);
  return symbols.map((bytes, number) => {
    const data = new Uint8Array(9 * 203), v = view(data);
    v.setUint32(0, magic);
    v.setUint32(4, packet.length);
    data.set(tag, 8);
    data.set(bytes, 19);
    v.setUint32(19, number); // Source symbols, then repairs without padding.
    v.setUint32(data.length - 4, crc(data.subarray(0, -4)));
    const raw = new Uint8Array(2400);
    for (let i = 0; i < 9; i++) {
      const block = new Int32Array(255);
      block.set(data.subarray(i * 203, (i + 1) * 203));
      code.encode(block, 52);
      for (let j = 0; j < 255; j++) raw[i + 9 * j] = block[j];
    }
    return raw;
  });
}
