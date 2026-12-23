import { readFileSync, writeFileSync } from "node:fs";
import { fileURLToPath } from "node:url";
import esbuild from "esbuild";
import { drive } from "../drive.mjs";
import { printSVG } from "../press/print.mjs";
import { Wisp, WASD } from "../wisp.js";
import WASI from "../wasi.js";
import { addition, receipt } from "./examples.mjs";

const path = name => fileURLToPath(new URL(name, import.meta.url));
const text = name => readFileSync(path(name), "utf8");
const escape = s => s.replaceAll("&", "&amp;").replaceAll("<", "&lt;").replaceAll(">", "&gt;");
const press = text("../press/press.wisp");

// Give the playground's Lisp renderer a streaming HTML destination instead
// of an Incremental DOM patch. Neither the editor nor its Wasm ships here.
async function typeset() {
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
  const { instance } = await WebAssembly.instantiate(readFileSync(path("../pages/dist/wisp.wasm")), {
    dom, wasi_snapshot_preview1: wasi.exports(),
  });
  wasi.setMemory(instance.exports.memory);
  const ctx = new Wisp(instance);
  host.setWisp(ctx);
  function evaluate(code) {
    if (ctx.api.wisp_eval(ctx.heap, ctx.read(`(do ${code}\n 1)`), 0) !== 1) {
      throw Error("Cannot typeset Wisp example");
    }
  }
  evaluate(`(set-symbol-function! 'print (fn (x &optional stream) x))`);
  evaluate(text("../js.wisp"));
  evaluate(text("../dexp.wisp"));
  function example(source, label) {
    html = "";
    evaluate(`(render-sexp '${source})`);
    return `<figure class="example">
      <figcaption hidden><span>${label}</span><button type="button">Show source</button></figcaption>
      <div class="dexp" hidden>${html}</div>
      <pre><code>${escape(source)}</code></pre>
    </figure>`;
  }
  const examples = {
    ARTIST: example(press.match(/^\(defun make-print .*?(?=\n\n)/ms)[0], "press.wisp"),
    ADDITION: example(addition, "Asking for an integer"),
    RECEIPT: example(receipt, "Presenting a receipt"),
  };
  ctx.close();
  return examples;
}

// Render a native proof for readers without WebAssembly. The interactive
// proofs always start from the checkpoint inside the original JPEG.
let proof;
await drive(path("../pages/essay/"), null, async turn => {
  await turn(`(do (set-symbol-function! 'print (fn (x &optional stream) x))
    ${press}\n (start-press 3379))`);
  const { view } = await turn("(press-answer :approve 0)");
  proof = printSVG(view);
});

// Keep the page playable when saved as a single HTML file.
const { outputFiles } = await esbuild.build({
  entryPoints: [path("main.js")],
  target: "es2022",
  bundle: true,
  minify: true,
  write: false,
  loader: { ".wasm": "binary" },
});
const parts = {
  ...await typeset(),
  DEXP_CSS: text("../dexp.css"),
  PROOF: "data:image/svg+xml;base64," + Buffer.from(proof).toString("base64"),
  EARLY: "data:image/webp;base64," + readFileSync(path("early.webp"), "base64"),
  JPEG: "data:image/jpeg;base64," + readFileSync(path("silver-valley.jpg"), "base64"),
  ROOT: "https://github.com/mbrock/wisp/blob/132929b3464ad50479df28f2c445461d56fb8b15",
  LISP: escape(text("proof.wisp")),
  LICENSE: escape(text("../pages/cassette/notices.txt") + "\n\n" + text("../../COPYING")),
  SCRIPT: outputFiles[0].text.replace(/<\/script/gi, "<\\/script"),
};
const html = text("article.html").replace(/@@(\w+)@@/g, (_, key) => {
  if (!(key in parts)) throw Error(`Unknown placeholder: ${key}`);
  return parts[key];
});
writeFileSync(path("../pages/essay/index.html"), html);
