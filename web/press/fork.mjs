import WASI from "../wasi.js";
import { Wisp, WASD } from "../wisp.js";

// No source program, DOM imports or press capability. Each proof starts
// at the same pending approval and stops at the next effect.
export async function proofReader(module, tape) {
  const wasi = new WASI();
  const dom = Object.fromEntries(WebAssembly.Module.imports(module)
    .filter(i => i.module === "dom")
    .map(i => [i.name, () => { throw new Error("No browser effects in a proof"); }]));
  const instance = await WebAssembly.instantiate(module, { wasi_snapshot_preview1: wasi.exports(), dom });
  wasi.setMemory(instance.exports.memory);
  const ctx = new Wisp(instance);
  const bridge = new WASD();
  bridge.setWisp(ctx);
  return ink => {
    if (![0, 1, 2].includes(ink)) throw new Error("Unknown ink");
    ctx.restore(tape);
    const result = ctx.api.wisp_eval(ctx.heap, ctx.read(`(press-answer :approve ${ink})`), 0) >>> 0;
    if (result === ctx.sys.zap) throw new Error("Could not resume the proof");
    return bridge.convertFromWisp(result);
  };
}
