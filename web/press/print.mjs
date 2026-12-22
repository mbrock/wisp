export const inks = ["Vermilion", "Marigold", "Moonrise"];
const colors = [
  ["#f5e4c7", "#ea4622", "#e6ab79", "#cf6a43", "#ae4832", "#76403a", "#453842", "#252935"],
  ["#fae5aa", "#f29817", "#d5bc73", "#96a078", "#648269", "#36655d", "#224849", "#132f32"],
  ["#354373", "#ffe7ba", "#ad93af", "#887dac", "#60598b", "#424977", "#273258", "#151d38"],
];

export function title(seed) {
  const place = ["Echo", "Juniper", "Copper", "Silver", "Willow", "Alder", "Cinder", "Cedar"];
  const land = ["Pass", "Range", "Valley", "Ridge", "Peak", "Canyon"];
  return `${place[seed % place.length]} ${land[Math.floor(seed / place.length) % land.length]}`;
}

// The same plate goes to the proof screen and the press. All dimensions are
// in paper coordinates; there are no external assets in the issued print.
export function printSVG([, , seed, , ink, x, y, ...terrain], serial) {
  const [sky, sun, ...shades] = colors[ink];
  let n = seed;
  const random = () => (n = n * 16807 % 2147483647) / 2147483647;
  const repeat = (count, draw) => Array.from({ length: count }, draw).join("");
  const stars = ink === 2 ? repeat(80, () =>
    `<circle cx="${Math.round(random()*768)}" cy="${Math.round(random()*220)}" r="${1 + random()}" fill="${sun}"/>`) : "";
  const birds = ink === 2 ? "" : repeat(5, (_, i) =>
    `<path transform="translate(${142+i*22} ${107+Math.round(random()*34)}) scale(${(0.5+random()*0.6).toFixed(2)})" d="M-12 -4 Q-5 -5 0 0 Q5 -6 12 -5 Q4 -2 0 4Z"/>`);
  const ridges = shades.map((color, i) => {
    const ys = terrain.slice(i * 129, (i + 1) * 129);
    const line = ys.map((h, j) => `${6 * j} ${h}`).join(" ");
    const forest = i < 3 ? "" : repeat(250, () => {
      const pos = random() * 128, j = Math.floor(pos);
      const base = Math.round(ys[j] + (ys[j+1] - ys[j]) * (pos-j)) + 5;
      const size = Math.round(5 + (i-2)**2 * random() * 4);
      return `M${Math.round(pos*6)} ${base-size}l${Math.ceil(size/6)} ${size}h-${2*Math.ceil(size/6)}Z`;
    });
    return `<path fill="${color}" d="M${line}V640H0Z"/><path fill="${color}" d="${forest}"/>`;
  }).join("");
  return `<svg xmlns="http://www.w3.org/2000/svg" width="848" height="820" viewBox="0 0 848 820">
    <title>${title(seed)} · ${inks[ink]}</title>
    <defs>
      <clipPath id="trim"><rect width="768" height="640"/></clipPath>
      <filter id="grain" x="0" y="0" width="100%" height="100%">
        <feTurbulence type="fractalNoise" baseFrequency=".48" numOctaves="3" stitchTiles="stitch"/>
        <feColorMatrix type="saturate" values="0"/>
      </filter>
    </defs>
    <rect width="848" height="820" fill="#fffaf0"/>
    <g transform="translate(40 40)" clip-path="url(#trim)">
      <rect width="768" height="640" fill="${sky}"/>${stars}
      <circle cx="${x}" cy="${y}" r="${ink === 2 ? 58 : 94}" fill="${sun}"/>
      <g fill="#302d2c">${birds}</g>${ridges}
    </g>
    <g fill="#282721">
      <text x="40" y="765" font-family="Georgia,serif" font-size="56" letter-spacing="-2">${title(seed)}</text>
      <g text-anchor="end" font-family="monospace" font-size="17" letter-spacing="2">
        <text x="808" y="739">${inks[ink].toUpperCase()} / ${seed}</text>
        <text x="808" y="770">${serial ? `WISP PRESS № ${String(serial).padStart(5, "0")}` : "ARTIST’S PROOF"}</text>
      </g>
    </g>
    <rect width="848" height="820" filter="url(#grain)" opacity=".36" style="mix-blend-mode:multiply"/>
  </svg>`;
}
