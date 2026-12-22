// Insert after `const wasd = new WASD` in a disposable server.js. Only for
// sequential file GETs: dispatch and file completion each call Wisp once.
const clock = () => Math.round(performance.now() * 1e6);
let current, gcStart;
const imports = wasd.exports();
wasd.exports = () => ({
  ...imports,
  gcEvent(kind) {
    if (!current) return;
    if (!kind) gcStart = clock();
    else current[kind === 1 ? 'minor' : 'full'] += clock() - gcStart;
  },
});
const serve = Deno.serve;
Deno.serve = (options, handle) => {
  const api = wisp.api;
  wisp.api = {
    ...api,
    wisp_call(heap, pin, args) {
      const start = clock();
      const result = api.wisp_call(heap, pin, args);
      if (current) current.calls.push(clock() - start);
      return result;
    },
  };
  return serve(options, async request => {
    if (current) throw new Error('concurrent requests');
    current = { calls: [], minor: 0, full: 0 };
    const start = clock();
    const response = await handle(request);
    const elapsed = clock() - start;
    const { calls, minor, full } = current;
    current = null;
    if (calls.length !== 2) throw new Error(`expected two calls, got ${calls.length}`);
    response.headers.set('x-trace', [...calls, elapsed, minor, full, api.wisp_heap_pin_count(wisp.heap)].join(','));
    return response;
  });
};
