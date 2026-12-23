import { createHmac, randomBytes } from "node:crypto";
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { createServer } from "node:http";
import { join } from "node:path";
import { edition, printing, proofs } from "./edition.mjs";
import { Conflict, town } from "./kernel.mjs";

const directory = process.env.TOWN_DIR || "wisp-tapes/town";
mkdirSync(directory, { recursive: true, mode: 0o700 });
const press = printing(directory);
const kernel = town(directory, new Map([[1, press.adapter]]));
const images = await proofs(directory);
const page = readFileSync(new URL("index.html", import.meta.url));
const style = readFileSync(new URL("../press/style.css", import.meta.url));
const client = readFileSync(new URL("client.mjs", import.meta.url));
const prints = readFileSync(new URL("../press/print.mjs", import.meta.url));
const keyFile = join(directory, "invitations.key");
if (!existsSync(keyFile)) writeFileSync(keyFile, randomBytes(32), { mode: 0o600, flag: "wx" });
const key = readFileSync(keyFile);

// A link grants either the editor's controls or just one desk. Never pass
// these tokens to the room, the press, or the other desk.
function invite(room, role) {
  const name = `${room}.${role}`;
  return `${name}.${createHmac("sha256", key).update(name).digest("base64url")}`;
}

// Only the fixed edition runs here. Each pass gives each ready room one
// turn. A bad worker must not spin or prevent other rooms from waking.
const paused = new Set();
async function pump() {
  let worked = false;
  for (const room of kernel.ready()) {
    if (paused.has(room)) continue;
    worked = true;
    try {
      if (await kernel.step(room)) continue;
      const order = kernel.inspect(room).effects.find(e => e.status === "ready");
      if (order) await kernel.dispatch(room, order.id);
    } catch (e) {
      if (e instanceof Conflict) continue;
      console.error("Room paused:", e.message);
      paused.add(room);
    }
  }
  setTimeout(pump, worked ? 0 : 150);
}

const server = createServer(async (req, res) => {
  const send = (code, type, body) => res.writeHead(code, { "Content-Type": type }).end(body);
  const json = (value, status = 200) => send(status, "application/json", JSON.stringify(value));
  res.setHeader("Cache-Control", "no-store");
  res.setHeader("Referrer-Policy", "no-referrer");
  res.setHeader("X-Content-Type-Options", "nosniff");
  const path = req.url.split("?")[0];
  try {
    if (req.method === "GET") {
      if (path === "/") return send(200, "text/html; charset=utf-8", page);
      if (path === "/style.css") return send(200, "text/css", style);
      if (path === "/client.mjs") return send(200, "text/javascript", client);
      if (path === "/print.mjs") return send(200, "text/javascript", prints);
      if (images.has(path)) return send(200, "image/svg+xml", images.get(path));
    } else if (req.method === "POST") {
      if (req.headers["x-wisp-action"] !== "turn") return res.writeHead(403).end();
      if (path === "/new") return json({ token: invite(await kernel.create(edition), 0) });
    }
    const token = req.headers["x-wisp-room"] ?? "";
    const [room, role] = token.split(".");
    if (!["0", "1", "2"].includes(role) || token !== invite(room, role)) return res.writeHead(403).end();
    const state = kernel.inspect(room);
    if (!state) return res.writeHead(404).end();
    const editor = role === "0";
    if (req.method === "GET" && path === "/room") {
      if (editor) state.links = [invite(room, 1), invite(room, 2)];
      else state.questions = state.questions.filter(q => q.topic === Number(role));
      const [order] = kernel.effects(room);
      state.history = kernel.history(room).map(({ seq, tasks, bytes, display }) =>
        ({ seq, tasks, bytes, display, ordered: seq === order?.opened }));
      state.paused = paused.has(room);
      return json(state);
    }
    if (req.method === "GET" && path === "/print" && state.display[2]) {
      const [order] = kernel.effects(room);
      const svg = press.print(`${room}:${order.id}`);
      if (svg) return send(200, "image/svg+xml", svg);
    }
    if (req.method === "POST") {
      let raw = "";
      for await (const chunk of req) {
        raw += chunk;
        if (raw.length > 1024) return res.writeHead(413).end();
      }
      const data = JSON.parse(raw);
      if (!data || typeof data !== "object") return res.writeHead(400).end();
      if (path === "/answer") {
        if (!editor && data.topic !== Number(role)) return res.writeHead(403).end();
        const outcome = kernel.post(room, data);
        return json({ outcome }, outcome === "pending" ? 202 : outcome === "stale" ? 409 : 200);
      }
      if (editor && path === "/resolve") {
        if (!Number.isInteger(data.id) || !Number.isInteger(data.attempt)) throw new Conflict();
        kernel.resolve(room, data.id, data.attempt, data.decision);
        return json({ ok: true });
      }
      if (editor && path === "/resume") {
        paused.delete(room);
        return json({ ok: true });
      }
    }
    res.writeHead(404).end();
  } catch (e) {
    if (e instanceof Conflict) return res.writeHead(409).end();
    if (e instanceof SyntaxError) return res.writeHead(400).end();
    console.error(e.message);
    res.writeHead(500).end();
  }
});
server.listen(Number(process.env.PORT ?? 8791), "127.0.0.1", () => {
  console.log(`Wisp Town listening on ${server.address().port}`);
  pump();
});
