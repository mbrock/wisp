import { readFileSync } from "node:fs";
import { Wisp, WASD } from "./wisp.js";
import WASI from "./wasi.js";

const text = name => readFileSync(new URL(name, import.meta.url), "utf8");
export const escape = s => s.replaceAll("&", "&amp;").replaceAll("<", "&lt;").replaceAll(">", "&gt;");

// Stream DEXP to HTML instead of patching a DOM. Only render trusted
// program forms here, never source submitted by a visitor.
export async function renderer(module) {
  const wasi = new WASI(), host = new WASD();
  let html;
  const read = (p, n) => ctx.getString(p, n);
  const dom = {
    ...host.exports(),
    globalThis: () => host.newExt({}),
    get: () => host.newExt({}), // inert browser handles during editor initialization
    open_start(p, n) { html += `<${read(p, n).toLowerCase()}`; },
    attr(p, n, v, l) {
      html += ` ${read(p, n).toLowerCase()}="${escape(read(v, l)).replaceAll('"', '&quot;')}"`;
    },
    open_end() { html += ">"; },
    text(p, n) { html += escape(read(p, n)); },
    close(p, n) { html += `</${read(p, n).toLowerCase()}>`; },
  };
  const instance = await WebAssembly.instantiate(module, { dom, wasi_snapshot_preview1: wasi.exports() });
  wasi.setMemory(instance.exports.memory);
  const ctx = new Wisp(instance);
  host.setWisp(ctx);
  function evaluate(code) {
    if (ctx.api.wisp_eval(ctx.heap, ctx.read(`(do ${code}\n 1)`), 0) !== 1) {
      throw Error("Cannot typeset Wisp example");
    }
  }
  evaluate(`(set-symbol-function! 'print (fn (x &optional stream) x))`);
  evaluate(text("js.wisp"));
  evaluate(text("dexp.wisp"));
  return {
    render(source) {
      html = "";
      evaluate(`(render-sexp '${source})`);
      return html;
    },
    close: () => ctx.close(),
  };
}
