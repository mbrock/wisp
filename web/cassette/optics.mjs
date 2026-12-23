// 160 x 120 data cells. The four registration marks sit five cells
// outside the picture, on the same plane as the data.
export function display(context, page) {
  context.fillStyle = "#111";
  context.fillRect(0, 0, 180, 140);
  context.fillStyle = "#ff00ce";
  for (const x of [1, 171]) for (const y of [1, 131]) context.fillRect(x, y, 8, 8);
  context.fillStyle = "white";
  for (let i = 0; i < 160 * 120; i++) {
    if (page[i >> 3] & (128 >> (i % 8))) {
      context.fillRect(10 + i % 160, 10 + Math.floor(i / 160), 1, 1);
    }
  }
}

// Keep the largest connected magenta component in each quadrant, so a
// colored object in the background needn't skew the center of a mark.
function marks({ width: w, height: h, data }) {
  const mask = new Uint8Array(w * h);
  const best = Array(4).fill(null);
  for (let i = 0, p = 0; i < mask.length; i++, p += 4) {
    if (data[p] - data[p+1] > 65 && data[p+2] - data[p+1] > 50) mask[i] = 1;
  }
  const stack = [];
  function add(i) {
    if (mask[i]) {
      mask[i] = 0;
      stack.push(i);
    }
  }
  for (let i = 0; i < mask.length; i++) {
    if (!mask[i]) continue;
    let x = 0, y = 0, n = 0;
    add(i);
    while (stack.length) {
      const j = stack.pop();
      x += j % w + 0.5;
      y += Math.floor(j / w) + 0.5;
      n++;
      add(j - w); add(j + w);
      if (j % w) add(j - 1);
      if (j % w !== w - 1) add(j + 1);
    }
    if (n < 100 || n > w * h / 60) continue;
    x /= n; y /= n;
    const k = (x > w / 2 ? 1 : 0) + (y > h / 2 ? 2 : 0);
    if (!best[k] || best[k].n < n) best[k] = { x, y, n };
  }
  return best;
}

export function scan(frame) {
  const [a, b, c, d] = marks(frame);
  if (!(a && b && c && d)) return {};
  if (Math.min(b.x - a.x, d.x - c.x) < 510 || Math.min(c.y - a.y, d.y - b.y) < 390) {
    return { closer: true };
  }
  // Project the unit square onto the four mark centers. Sample *inside*
  // each cell in the source frame, without resampling the entire image.
  const dx = a.x - b.x - c.x + d.x, dy = a.y - b.y - c.y + d.y;
  const det = (b.x-d.x)*(c.y-d.y) - (c.x-d.x)*(b.y-d.y);
  if (!det) return {};
  const g = (dx*(c.y-d.y) - dy*(c.x-d.x)) / det;
  const h = (dy*(b.x-d.x) - dx*(b.y-d.y)) / det;
  const cells = new Uint8Array(160 * 120);
  let sum = 0;
  for (let i = 0; i < cells.length; i++) {
    const u = (5.5 + i % 160) / 170, v = (5.5 + Math.floor(i / 160)) / 130;
    const divisor = 1 + g*u + h*v;
    const x = (a.x + ((1+g)*b.x-a.x)*u + ((1+h)*c.x-a.x)*v) / divisor;
    const y = (a.y + ((1+g)*b.y-a.y)*u + ((1+h)*c.y-a.y)*v) / divisor;
    const j = 4 * (Math.floor(y) * frame.width + Math.floor(x));
    cells[i] = frame.data[j + 1];
    sum += cells[i];
  }
  const raw = new Uint8Array(2400);
  for (let i = 0; i < cells.length; i++) {
    if (cells[i] > sum / cells.length) raw[i >> 3] |= 128 >> (i % 8);
  }
  return { raw };
}
