import { readFileSync } from "node:fs";
import { createServer } from "node:http";
import { Conflict, studio } from "./studio.mjs";

const press = studio(process.env.PRESS_DIR || "wisp-tapes/press");
const assets = new Map();
for (const path of ["index.html", "style.css", "client.mjs", "fork.mjs", "print.mjs", "press.wisp",
  "../wisp.js", "../wasi.js", "../lib/idom.js", "../../core/zig-out/bin/wisp.wasm"]) {
  const ext = path.split(".").at(-1);
  const type = { html: "text/html", css: "text/css", wasm: "application/wasm", wisp: "text/plain" }[ext];
  const route = path === "index.html" ? "/" : ext === "wasm" ? "/wisp.wasm" : "/" + path.replace(/^\.\.\//, "");
  assets.set(route, [type || "text/javascript", readFileSync(new URL(path, import.meta.url))]);
}

const active = new Set();
const server = createServer(async (req, res) => {
  res.setHeader("Cache-Control", "no-store");
  res.setHeader("X-Content-Type-Options", "nosniff");
  res.setHeader("Referrer-Policy", "no-referrer");
  const send = (type, data) => {
    if (!data) return res.writeHead(404).end();
    res.writeHead(200, { "Content-Type": type }).end(data);
  };
  const json = data => send("application/json", JSON.stringify(data));
  const job = req.headers["x-wisp-job"];
  const path = req.url.split("?")[0];
  try {
    if (req.method === "GET" && assets.has(path)) return send(...assets.get(path));
    if (req.method === "POST" && req.headers["x-wisp-action"] !== "turn") return res.writeHead(403).end();
    if (req.method === "POST" && path === "/new") return json({ job: await press.start() });
    if (!job || !/^[a-f0-9-]{36}$/.test(job)) return res.writeHead(404).end();
    if (req.method === "GET") {
      if (path === "/job") {
        const info = press.inspect(job);
        if (!info) return res.writeHead(404).end();
        const tag = `"${info.view[0]}:${info.receipt?.number || 0}:${info.turns[1]?.killed || 0}"`;
        if (req.headers["if-none-match"] === tag) return res.writeHead(304).end();
        res.setHeader("ETag", tag);
        return json(info);
      }
      if (/^\/tape\/[012]$/.test(path)) return send("application/octet-stream", press.tape(job, Number(path.at(-1))));
      if (path === "/print") return send("image/svg+xml", press.print(job));
    }
    const approval = path.match(/^\/approve\/([012])\/(crash|normal)$/);
    if (req.method === "POST" && (approval || path === "/recover")) {
      if (active.has(job)) return res.writeHead(409).end();
      active.add(job);
      try {
        if (approval) await press.advance(job, 0, Number(approval[1]), approval[2] === "crash");
        else await press.advance(job, 1);
        return json(press.inspect(job));
      } finally {
        active.delete(job);
      }
    }
    res.writeHead(404).end();
  } catch (error) {
    if (error instanceof Conflict) return res.writeHead(409).end();
    console.error(error);
    res.writeHead(500).end();
  }
});
server.listen(Number(process.env.PORT ?? 8789), "127.0.0.1", () => {
  console.log(`Wisp Press listening on ${server.address().port}`);
});
