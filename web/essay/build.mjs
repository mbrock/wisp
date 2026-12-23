import { readFileSync, writeFileSync } from "node:fs";
import { fileURLToPath } from "node:url";
import esbuild from "esbuild";
import { drive } from "../drive.mjs";
import { printSVG } from "../press/print.mjs";
import { renderer, escape } from "../render.mjs";
import { addition, receipt } from "./examples.mjs";

const path = name => fileURLToPath(new URL(name, import.meta.url));
const text = name => readFileSync(path(name), "utf8");
const press = text("../press/press.wisp");

async function typeset() {
  const ctx = await renderer(await WebAssembly.compile(readFileSync(path("../pages/dist/wisp.wasm"))));
  function example(source, label) {
    return `<figure class="example">
      <figcaption hidden><span>${label}</span><button type="button">Show source</button></figcaption>
      <div class="dexp" hidden>${ctx.render(source)}</div>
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
