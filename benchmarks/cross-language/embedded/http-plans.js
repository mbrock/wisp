// Insert after `const wasd = new WASD` in a disposable server.js. Count
// compilation, not time. A moving collection starts a new identity space.
const seen = new Set();
let plans = 0, unique = 0, minor = 0, full = 0;
const imports = wasd.exports();
wasd.exports = () => ({
  ...imports,
  compiledPlan(exp, par) {
    plans++;
    const key = `${exp}:${par}`;
    if (!seen.has(key)) unique++;
    seen.add(key);
  },
  gcEvent(kind) {
    if (kind === 0) seen.clear();
    if (kind === 1) minor++;
    if (kind === 2) full++;
  },
});
const serve = Deno.serve;
Deno.serve = (options, handle) => {
  const server = serve(options, handle);
  setTimeout(async () => {
    const paths = ['/', '/index.js', '/demo.wisp'];
    for (let i = -150; i < 3000; i++) {
      const path = paths[(i + 150) % 3];
      const response = await fetch(`http://127.0.0.1:${options.port}${path}`);
      if (response.status !== 200 || !(await response.arrayBuffer()).byteLength) throw Error(path);
      if (i >= 0 && (i + 1) % 150 === 0) {
        console.log(JSON.stringify({ requests: i + 1, plans, unique, minor, full,
          pins: wisp.api.wisp_heap_pin_count(wisp.heap), wasm: wisp.api.memory.buffer.byteLength }));
      }
      if ((i + 1) % 150 === 0) plans = unique = minor = full = 0;
    }
    Deno.exit();
  }, 0);
  return server;
};
