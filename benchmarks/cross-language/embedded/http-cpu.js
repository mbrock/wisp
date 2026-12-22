// Insert before loading js.wisp in the disposable Deno server. Drive with
// one sequential client, 300 warmup requests followed by 6,000 samples.
import { Session } from 'node:inspector/promises';

const profiler = new Session();
profiler.connect();
await profiler.post('Profiler.enable');
await profiler.post('Profiler.setSamplingInterval', { interval: 250 });
const serve = Deno.serve;
let requests = 0;
Deno.serve = (options, handle) => serve(options, async request => {
  if (++requests === 301) await profiler.post('Profiler.start');
  const response = await handle(request);
  if (requests === 6300) {
    const { profile } = await profiler.post('Profiler.stop');
    profiler.disconnect();
    // Count leaves, not inclusive stacks. Aggregate identical functions
    // reached through different callers. Do not publish local paths.
    const counts = new Map();
    for (const { callFrame, hitCount } of profile.nodes) {
      if (!hitCount) continue;
      const file = callFrame.url.split('/').pop();
      const name = `${file}:${callFrame.functionName || callFrame.lineNumber + 1}`;
      counts.set(name, (counts.get(name) ?? 0) + hitCount);
    }
    console.log(JSON.stringify({ samples: profile.samples.length,
      leaves: Object.fromEntries([...counts].sort((a, b) => b[1] - a[1])) }));
  }
  return response;
});
