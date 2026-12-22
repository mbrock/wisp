import { createInterface } from "node:readline";
import process from "node:process";
import { Wisp, WASD } from "../../../web/wisp.js";
import WASI from "../../../web/wasi.js";

const wasi = new WASI();
const dom = new WASD();
const { instance } = await WebAssembly.instantiate(await Deno.readFile(Deno.args[0]), {
  wasi_snapshot_preview1: wasi.exports(),
  dom: dom.exports(),
});
const api = instance.exports;
wasi.setMemory(api.memory);

// Keep V8's compiled module warm, but give each sample a fresh Wisp heap.
for await (const line of createInterface({ input: process.stdin })) {
  const [setup, warmup, batch] = JSON.parse(line);
  const ctx = new Wisp(instance);
  dom.setWisp(ctx);
  const { heap } = ctx;
  if (api.wisp_eval(heap, ctx.read(setup), 0) !== 1) throw Error("bad setup");
  if ((api.wisp_heap_tidy(heap) >>> 0) !== ctx.sys.nil) throw Error("GC failed");
  if (api.wisp_eval(heap, ctx.read(warmup), 0) !== 1) throw Error("bad warmup");
  const form = ctx.read(batch);
  const start = performance.now();
  const value = api.wisp_eval(heap, form, 0);
  const elapsed = performance.now() - start;
  if (value !== 1) throw Error("bad result");
  api.wisp_heap_deinit(heap);
  console.log(Math.round(elapsed * 1e6));
}
