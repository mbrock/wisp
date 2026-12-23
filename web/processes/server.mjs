import { readFileSync } from "node:fs";
import { createServer } from "node:http";
import { basename, join } from "node:path";
import { Conflict } from "../town/kernel.mjs";
import { browser, ferry, printShop } from "./browser.mjs";

// Only the operator can install native programs. Keep the print shop's
// original directory and bare UUID links, and isolate every other grant set.
const directory = process.env.PROCESS_DIR || "wisp-tapes/processes";
const apps = new Map([["press", printShop], ["ferry", ferry]]);
for (const path of process.argv.slice(2)) {
  const id = basename(path, ".wisp");
  if (!/^[\w-]+$/.test(id) || apps.has(id)) throw Error(`Invalid or duplicate room name: ${id}`);
  apps.set(id, { name: id, source: readFileSync(path, "utf8") });
}
const desks = new Map();
for (const [id, app] of apps)
  desks.set(id, await browser(app === printShop ? directory : join(directory, id), app));
const files = new Map([
  ["/", ["text/html", "index.html"]], ["/style.css", ["text/css", "style.css"]],
  ["/client.mjs", ["text/javascript", "client.mjs"]], ["/dexp.js", ["text/javascript", "../dexp.js"]],
  ["/dexp.css", ["text/css", "../dexp.css"]],
]);
let handlers = 0;
const server = createServer(async (req, res) => {
  const send = (status, type, body) => res.writeHead(status, { "Content-Type": `${type}; charset=utf-8` }).end(body);
  const json = value => send(200, "application/json", JSON.stringify(value));
  const fail = status => res.writeHead(status).end();
  res.setHeader("Cache-Control", "no-store");
  res.setHeader("Referrer-Policy", "no-referrer");
  res.setHeader("X-Content-Type-Options", "nosniff");
  const path = req.url.split("?")[0];
  try {
    if (req.method === "GET" && files.has(path)) {
      const [type, name] = files.get(path);
      return send(200, type, readFileSync(new URL(name, import.meta.url)));
    }
    if (req.method !== "POST" || req.headers["x-wisp-action"] !== "turn") return fail(403);
    if (path === "/apps") return json(Array.from(apps, ([id, { name, handler }]) => ({ id, name, handler })));
    let raw = "";
    req.setEncoding("utf8");
    for await (const chunk of req) {
      raw += chunk;
      if (raw.length > 8192) return fail(413);
    }
    const data = JSON.parse(raw || "{}");
    if (!data || typeof data !== "object") return fail(400);
    if (path === "/new") {
      const app = data.app ?? "press";
      if (!desks.has(app)) return fail(400);
      const room = await desks.get(app).create();
      return json({ room: app === "press" ? room : `${app}.${room}` });
    }
    const link = /^(?:([\w-]+)\.)?([a-f0-9-]{36})$/.exec(req.headers["x-wisp-room"]);
    if (!link) return fail(403);
    const [, app = "press", room] = link;
    const desk = desks.get(app);
    if (!desk) return fail(403);
    const { head, source, answers, seq, id } = data;
    if (path === "/view") return json(desk.inspect(room, seq));
    if (path === "/print" && Number.isInteger(id)) {
      const svg = desk.print(room, id);
      return svg ? send(200, "image/svg+xml", svg) : fail(404);
    }
    if (!Number.isInteger(head)) return fail(400);
    if (path === "/advance") return json(await desk.advance(room, head));
    if (path === "/apply" && Array.isArray(answers) && answers.every(a => a && typeof a === "object"))
      return json(await desk.apply(room, head, answers));
    if (path === "/policy" && typeof source === "string") {
      if (handlers >= 3) return fail(429);
      handlers++;
      try { return json(await desk.policy(room, head, source)); }
      finally { handlers--; }
    }
    return fail(400);
  } catch (e) {
    if (e instanceof Conflict) return fail(409);
    if (e instanceof SyntaxError) return fail(400);
    console.error(e.message);
    return fail(500);
  }
});
server.listen(Number(process.env.PORT ?? 8792), "127.0.0.1", () => {
  console.log(`Process browser listening on ${server.address().port}`);
});
