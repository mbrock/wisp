import { Wisp, WASD } from "./wisp.js";
import WASI from "./wasi.js";

async function text(name) {
  const { readFile } = await import("node:fs/promises");
  return readFile(new URL(name, import.meta.url), "utf8");
}

export const escape = s => s.replaceAll("&", "&amp;").replaceAll("<", "&lt;").replaceAll(">", "&gt;");

// Stream the editor's DEXP into HTML in a separate image. Only the printer
// itself is evaluated. A submitted program crosses the bridge as a string.
export async function renderer(module, load = text) {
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
  evaluate(await load("./js.wisp"));
  evaluate(await load("./dexp.wisp"));
  const name = "RENDER-SOURCE";
  const pkg = ctx.allocString("WISP"), fn = ctx.allocString(name);
  return {
    render(source) {
      html = "";
      if (ctx.api.wisp_call_package_function(
        ctx.heap, pkg, 4, fn, name.length, ctx.newv08(source)
      ) === 1) return html;
      return `<pre>${escape(source)}</pre>`;
    },
    close() {
      ctx.free_0(pkg, fn);
      ctx.close();
    },
  };
}
