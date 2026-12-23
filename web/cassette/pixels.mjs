import { repair } from "./pages.mjs";

function luma(p, i) {
  return 0.299 * p[i] + 0.587 * p[i + 1] + 0.114 * p[i + 2];
}

const cos = (n, x) => n ? 0.5 * Math.cos((x + 0.5) * Math.PI * n / 8) : Math.SQRT1_2 / 2;

// static1.py enumerates the triples in lexicographic order. The three
// strongest frequencies carry the position (9 bits) and their signs (3).
const triples = new Uint16Array(4096);
let rank = 0;
for (let a = 0; a < 14; a++) {
  for (let b = a + 1; b < 15; b++) {
    for (let c = b + 1; c < 16; c++) triples[a * 256 + b * 16 + c] = rank++;
  }
}

function triple(freq, start) {
  let a = -1, b = -1, c = -1;
  let high = -1, mid = -1, low = -1;
  for (let i = 0; i < 16; i++) {
    const v = Math.abs(freq[start + i]);
    if (v <= low) continue;
    if (v > high) {
      c = b; low = mid;
      b = a; mid = high;
      a = i; high = v;
    } else if (v > mid) {
      c = b; low = mid;
      b = i; mid = v;
    } else {
      c = i; low = v;
    }
  }
  // Pack in frequency order, independent of the surviving amplitudes.
  if (a > b) [a, b] = [b, a];
  if (b > c) [b, c] = [c, b];
  if (a > b) [a, b] = [b, a];
  const signs = (freq[start + a] > 0 ? 4 : 0) | (freq[start + b] > 0 ? 2 : 0) | (freq[start + c] > 0 ? 1 : 0);
  return ((triples[a * 256 + b * 16 + c] & 511) << 3) | signs;
}

const basis = Float32Array.from({ length: 64 }, (_, i) => cos(i >> 3, i % 8));

// Transform rows and transpose, so the second pass transforms columns.
function transform(input, output) {
  for (let row = 0; row < 64; row += 8) {
    for (let k = 0; k < 64; k += 8) {
      let sum = 0;
      for (let i = 0; i < 8; i++) sum += input[row + i] * basis[k + i];
      output[k + (row >> 3)] = sum;
    }
  }
}

function qualityOne(block, temp, raw, offset) {
  transform(block, temp);
  transform(temp, block);
  for (let i = 0; i < 64; i += 32) {
    const a = triple(block, i), b = triple(block, i + 16);
    raw[offset++] = a >> 4;
    raw[offset++] = (a << 4) | (b >> 8);
    raw[offset++] = b;
  }
}

// Selected AC frequencies, JPEG quantizers and bit widths from
// waves.scheme(26, 48, 1.4), the fixed 'city' profile.
const city = [
  [1,21,3], [2,19,3], [3,31,2], [4,46,2], [5,77,1], [6,98,1],
  [8,23,3], [9,23,3], [10,27,2], [11,36,2], [12,50,1], [16,27,2],
  [17,25,2], [18,31,2], [19,46,2], [20,77,1], [24,27,2], [25,33,2],
  [26,42,2], [27,56,1], [32,35,2], [33,42,2], [34,71,1], [40,46,2],
  [41,67,1], [48,94,1],
].map(([k, q, bits]) => {
  const wave = Float32Array.from({ length: 64 }, (_, i) =>
    cos(k >> 3, i >> 3) * cos(k % 8, i % 8) / (q * 1.4));
  return { wave, bits, top: (1 << bits) - 1 };
});

function jpeg(p, width) {
  const top = width === 1920 ? 1088 : Math.min(width / 8, 256);
  const raw = new Uint8Array(width * (width - top) / 64 * 6);
  const block = new Float32Array(64), temp = new Float32Array(64);
  let offset = 0;
  for (let y = top; y < width; y += 8) {
    for (let x = 0; x < width; x += 8) {
      for (let i = 0; i < 64; i++) {
        block[i] = luma(p, 4 * ((y + (i >> 3)) * width + x + i % 8)) - 128;
      }
      if (width !== 1920) {
        qualityOne(block, temp, raw, offset);
        offset += 6;
        continue;
      }
      let value = 0, pending = 0;
      for (const { wave, bits, top } of city) {
        let sum = 0;
        for (let i = 0; i < 64; i++) sum += wave[i] * block[i];
        value = (value << bits) | Math.max(0, Math.min(top, Math.round(sum + top / 2)));
        pending += bits;
        if (pending >= 8) raw[offset++] = value >>> (pending -= 8);
      }
    }
  }
  try { return repair(raw); } catch { throw Error("JPEG is unreadable. Try the original, uncropped image."); }
}

export function photo({ data: p, width, height }) {
  if (width === height) {
    if (p[0] === 87 && p[1] === 84 && p[2] === 67) {
      const rgb = new Uint8Array(width * height * 3);
      for (let i = 0, j = 0; i < p.length; i += 4) {
        rgb[j++] = p[i]; rgb[j++] = p[i+1]; rgb[j++] = p[i+2];
      }
      return rgb;
    }
    if (width === 960) {
      const sea = new Uint8Array(960 * 416);
      for (let i = 0, j = 4 * 960 * 544; i < sea.length; i++, j += 4) {
        sea[i] = (p[j] << 4) | (p[j + 2] & 15);
      }
      return sea;
    }
    if (width >= 640 && width <= 4096 && width % 128 === 0) return jpeg(p, width);
  }
  throw Error("Choose an original Wisp PNG or cassette JPEG.");
}

// Movies arrive scaled to 960 pixels wide. Sample only the central 2×2
// pixels of each cell so boundaries survive resizing and H.264 filtering.
export function movie({ data: p, height }) {
  const orchard = height === 720;
  const step = orchard ? 6 : 4, cols = 960 / step;
  const cells = new Float32Array(orchard ? 160 * 120 : 240 * 104);
  let sum = 0;
  for (let i = 0; i < cells.length; i++) {
    const x = (i % cols) * step + step / 2 - 1;
    const y = Math.floor(i / cols) * step + step / 2 - 1 + (orchard ? 0 : 544);
    const j = (y * 960 + x) * 4;
    cells[i] = (luma(p, j) + luma(p, j+4) + luma(p, j+3840) + luma(p, j+3844)) / 4;
    sum += cells[i];
  }
  const raw = new Uint8Array(cells.length / 8);
  for (let i = 0; i < cells.length; i++) {
    const c = cells[i];
    const near = j => cells[j] ?? c;
    const bit = orchard ? Math.min(c, 255 - c) > 36 :
      1.2 * c - 0.05 * (near(i-1) + near(i+1) + near(i-cols) + near(i+cols)) > sum / cells.length;
    if (bit) raw[i >> 3] |= 128 >> (i % 8);
  }
  return raw;
}
