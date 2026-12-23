import { lezerPlugin } from "@nota-lang/esbuild-lezer"

import esbuild from "esbuild"

await esbuild.build({
  entryPoints: [
    "lib/codemirror.ts",
    "lib/git.ts",
    "lib/idom.ts",
    "lib/wisplang.grammar",
  ],
  outdir: "lib",
  bundle: true,
  sourcemap: true,
  format: "esm",
  loader: {
    ".wisp": "text",
    ".wasm": "file",
  },
  plugins: [
    lezerPlugin(),
  ],
})

await esbuild.build({
  entryPoints: ["cassette/player.mjs", "cassette/reader.mjs", "cassette/runtime.mjs"],
  outdir: "dist/cassette",
  target: "es2022",
  bundle: true,
  format: "esm",
  loader: { ".wasm": "binary" },
})
