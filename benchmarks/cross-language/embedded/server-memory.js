// Insert before the server loads js.wisp. Use a separate HTTP client and
// --v8-flags=--expose-gc. Never time these requests.
const serve = Deno.serve;
let requests = 0;
Deno.serve = (options, handle) => serve(options, async request => {
  const response = await handle(request);
  requests++;
  if ([1, 1000, 5000, 10000, 20000, 30000].includes(requests)) {
    const { api, heap } = wisp;
    const before = Deno.memoryUsage();
    if ((api.wisp_heap_tidy(heap) >>> 0) !== wisp.sys.nil) throw new Error('GC failed');
    globalThis.gc();
    console.log(JSON.stringify({
      requests, before, after: Deno.memoryUsage(), wasm: api.memory.buffer.byteLength,
      pins: api.wisp_heap_pin_count(heap), externals: wasd.ext.size,
      bytes: api.wisp_heap_bytesize(heap), stdoutChunks: wasi.buffers[1].length,
    }));
  }
  return response;
});
