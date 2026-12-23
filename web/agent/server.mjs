import { randomUUID } from "node:crypto";
import { readFileSync } from "node:fs";
import { createServer } from "node:http";
import { Conflict, desk } from "./desk.mjs";

if (!process.env.OPENAI_API_KEY) throw new Error("Set OPENAI_API_KEY before starting Fieldwork.");
const agent = desk(process.env.AGENT_DIR || "wisp-tapes/agent");
const assets = new Map();
for (const file of ["index.html", "style.css", "client.mjs", "../press/fork.mjs", "../wisp.js",
  "../wasi.js", "../lib/idom.js", "../../core/zig-out/bin/wisp.wasm"]) {
  const ext = file.split(".").at(-1);
  const route = file === "index.html" ? "/" : ext === "wasm" ? "/wisp.wasm" : "/" + file.replace(/^\.\.\//, "");
  const type = { html: "text/html", css: "text/css", wasm: "application/wasm" }[ext] ?? "text/javascript";
  assets.set(route, [type, readFileSync(new URL(file, import.meta.url))]);
}

const server = createServer(async (req, res) => {
  res.setHeader("Cache-Control", "no-store");
  res.setHeader("X-Content-Type-Options", "nosniff");
  res.setHeader("Referrer-Policy", "no-referrer");
  const send = (status, type, body) => res.writeHead(status, { "Content-Type": type }).end(body);
  const json = value => send(200, "application/json", JSON.stringify(value));
  const path = req.url.split("?")[0];
  const job = req.headers["x-wisp-job"];
  try {
    if (req.method === "GET" && assets.has(path)) return send(200, ...assets.get(path));
    if (!job || !/^[a-f0-9-]{36}$/.test(job)) return res.writeHead(403).end();
    if (req.method === "GET") {
      if (path === "/job") {
        const tag = agent.version(job);
        if (!tag) return res.writeHead(404).end();
        res.setHeader("ETag", tag);
        if (req.headers["if-none-match"] === tag) return res.writeHead(304).end();
        return json(agent.inspect(job));
      }
      const download = path.match(/^\/(tape|bundle)\/(\d+)$/);
      if (download) {
        const step = Number(download[2]);
        const bytes = download[1] === "tape" ? agent.tape(job, step) : agent.pack(job, step);
        if (bytes) return send(200, "application/octet-stream", bytes);
      }
    } else if (req.method === "POST") {
      let raw = "";
      req.setEncoding("utf8");
      for await (const chunk of req) {
        raw += chunk;
        if (raw.length > 16000) return res.writeHead(413).end();
      }
      const data = JSON.parse(raw);
      if (!data || typeof data !== "object") return res.writeHead(400).end();
      if (path === "/start") {
        if (typeof data.goal !== "string" || !data.goal.trim() || data.goal.length > 2000) return res.writeHead(400).end();
        await agent.start(job, data.goal, data.codeMode === true);
        agent.run(job);
        return json({ job });
      }
      if (path === "/answer") {
        agent.answer(job, data);
        agent.run(job);
        return json({ job });
      }
      if (path === "/fork" && Number.isSafeInteger(data.step)) {
        const fork = randomUUID();
        agent.restore(fork, agent.pack(job, data.step));
        return json({ job: fork });
      }
    }
    res.writeHead(404).end();
  } catch (error) {
    if (error instanceof Conflict) return res.writeHead(409).end();
    if (error instanceof SyntaxError) return res.writeHead(400).end();
    console.error(error.message);
    res.writeHead(500).end();
  }
});

server.listen(Number(process.env.PORT || 8790), "127.0.0.1", () => {
  console.log(`Fieldwork listening on ${server.address().port}`);
  if (process.argv[2]) {
    const id = randomUUID();
    agent.restore(id, readFileSync(process.argv[2]));
    console.log(`Restored investigation: open /#${id}`);
  }
  agent.recover();
});
