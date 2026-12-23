import { repair } from "./pages.mjs";

function luma(p, i) {
  return 0.299 * p[i] + 0.587 * p[i + 1] + 0.114 * p[i + 2];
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
  const cos = (n, x) => n ? 0.5 * Math.cos((x + 0.5) * Math.PI * n / 8) : Math.SQRT1_2 / 2;
  const wave = Float32Array.from({ length: 64 }, (_, i) =>
    cos(k >> 3, i >> 3) * cos(k % 8, i % 8) / (q * 1.4));
  return { wave, bits, top: (1 << bits) - 1 };
});

function jpeg(p) {
  const raw = new Uint8Array(240 * 104 * 6), block = new Float32Array(64);
  let offset = 0;
  for (let y = 1088; y < 1920; y += 8) {
    for (let x = 0; x < 1920; x += 8) {
      for (let i = 0; i < 64; i++) {
        block[i] = luma(p, 4 * ((y + (i >> 3)) * 1920 + x + i % 8)) - 128;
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
    if (width === 1920) return jpeg(p);
  }
  throw Error("Choose an original Wisp PNG or a 1920 × 1920 cassette JPEG.");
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
