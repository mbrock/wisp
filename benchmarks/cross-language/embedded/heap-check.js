// Append to a disposable copy of web/server.js. This is a separate, untimed
// loopback run: wait until each response has been consumed before collection.
const expected = await Deno.readTextFile('index.html');
async function checkPage() {
  const response = await fetch('http://127.0.0.1:8765/');
  if (response.status !== 200 || await response.text() !== expected) {
    throw new Error('wrong page');
  }
}
for (let retry = 0; ; retry++) {
  try {
    await checkPage();
    break;
  } catch (e) {
    if (!(e instanceof TypeError) || retry >= 100) throw e;
    await new Promise(resolve => setTimeout(resolve, 50));
  }
}

// Only the historical diagnostic retains a list of exported handles.
const pins = new Set();
if (!Deno.args.includes('--steady') && !Deno.args.includes('--released')) {
  const convert = wasd.convertFromWisp.bind(wasd);
  wasd.convertFromWisp = x => {
    if ((x >>> 27) === 0x1f) pins.add(x >>> 0);
    return convert(x);
  };
}

function collect() {
  if ((wisp.api.wisp_heap_tidy(wisp.heap) >>> 0) !== wisp.sys.nil) {
    throw new Error('collection failed');
  }
}

function sample(requests, phase) {
  const { api, heap } = wisp;
  console.log(JSON.stringify({
    requests, phase, bytes: api.wisp_heap_bytesize(heap),
    pins: api.wisp_heap_pin_count(heap), externals: wasd.ext.size,
    strings: api.wisp_heap_v08_len(heap), wasm: api.memory.buffer.byteLength,
    rss: Deno.memoryUsage().rss,
  }));
}
for (let n = 0; n <= 1000; n++) {
  if (n) await checkPage();
  if ([0, 100, 500, 1000].includes(n)) {
    sample(n, 'before');
    collect();
    sample(n, 'after');
  }
}
if (Deno.args.includes('--steady')) {
  // Exercise simultaneous reads, then let automatic collection run alone.
  await Promise.all(Array.from({ length: 32 }, checkPage));
  for (let n = 1033; n <= 10000; n++) await checkPage();
  sample(10000, 'before');
  collect();
  sample(10000, 'after');
} else if (!Deno.args.includes('--released')) {
  // Diagnostic only for the historical server, with no outstanding work.
  for (const pin of pins) wisp.freePin(pin);
  collect();
  sample(1000, 'unpin');
}
await checkPage();
Deno.exit(0);
