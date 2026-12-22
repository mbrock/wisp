// node --test web/press/test.mjs after building both hosts with zig build
import assert from "node:assert/strict";
import { spawn } from "node:child_process";
import { once } from "node:events";
import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { DatabaseSync } from "node:sqlite";
import { test } from "node:test";
import { proofReader } from "./fork.mjs";

test("a native approval survives worker and host death, with one immutable print", async t => {
  const directory = mkdtempSync(join(tmpdir(), "wisp-press-"));
  let host, base, job;
  async function boot() {
    host = spawn(process.execPath, ["server.mjs"], {
      cwd: new URL(".", import.meta.url), stdio: ["ignore", "pipe", "inherit"],
      env: { ...process.env, PORT: "0", PRESS_DIR: directory },
    });
    const [line] = await once(host.stdout, "data", { signal: AbortSignal.timeout(10000) });
    base = `http://127.0.0.1:${String(line).match(/listening on (\d+)/)[1]}`;
  }
  async function stop() {
    if (!host || host.exitCode !== null || host.signalCode !== null) return;
    const exit = once(host, "exit");
    host.kill("SIGKILL");
    assert.deepEqual(await exit, [null, "SIGKILL"]);
  }
  t.after(async () => { await stop(); rmSync(directory, { recursive: true }); });
  const get = path => fetch(base + path, { headers: { "X-Wisp-Job": job } });
  const send = path => fetch(base + path, {
    method: "POST", headers: { "X-Wisp-Action": "turn", "X-Wisp-Job": job || "" },
  });
  const inspect = async () => (await get("/job")).json();
  const tape = async step => (await get(`/tape/${step}`)).arrayBuffer();

  await boot();
  job = (await (await send("/new")).json()).job;
  const proof = await tape(0);
  const fork = await proofReader(await WebAssembly.compileStreaming(get("/wisp.wasm")), proof);
  const plates = [0, 1, 2].map(fork);
  assert.equal(plates[0].length, 7 + 6 * 129);
  assert.deepEqual(plates.map(p => p[4]), [0, 1, 2]);
  assert.deepEqual(plates.map(p => p[6]), [152, 185, 104]);
  assert.deepEqual(plates[2].slice(7), plates[0].slice(7));
  assert.deepEqual(fork(0), plates[0]);
  assert.equal((await get("/print")).status, 404);
  assert.equal((await send("/recover")).status, 409);
  assert.equal((await send("/approve/3/crash")).status, 404);

  const responses = await Promise.all([1, 2].map(i => send(`/approve/${i}/crash`)));
  assert.deepEqual(responses.map(r => r.status).sort(), [200, 409]);
  const winner = responses.findIndex(r => r.ok) + 1;
  const pending = await inspect();
  assert.deepEqual(pending.view, plates[winner]);
  assert.equal(pending.receipt.number, 1);
  assert.ok(pending.turns[1].killed >= pending.receipt.at);
  assert.throws(() => process.kill(pending.turns[1].pid, 0), { code: "ESRCH" });
  const original = await (await get("/print")).text();
  assert.match(original, /WISP PRESS № 00001/);
  const order = await tape(1);

  await stop();
  await boot();
  assert.deepEqual(await inspect(), pending);
  assert.equal((await send("/approve/0/normal")).status, 409);
  const recoveries = await Promise.all([send("/recover"), send("/recover")]);
  assert.deepEqual(recoveries.map(r => r.status).sort(), [200, 409]);
  const final = await inspect();
  assert.deepEqual(final.view, [2, 1, ...plates[winner].slice(2)]);
  assert.equal(final.view[3], 1); // survey was not run a second time
  assert.notEqual(final.turns[2].pid, pending.turns[1].pid);
  assert.deepEqual(final.receipt, pending.receipt);
  assert.deepEqual(await tape(0), proof);
  assert.deepEqual(await tape(1), order);
  assert.equal(await (await get("/print")).text(), original);
  assert.equal((await send("/recover")).status, 409);
  const db = new DatabaseSync(join(directory, "studio.sqlite"), { readOnly: true });
  assert.equal(db.prepare("SELECT count(*) AS n FROM prints").get().n, 1);
  db.close();

  job = (await (await send("/new")).json()).job;
  assert.equal((await send("/approve/0/normal")).status, 200);
  const normal = await inspect();
  assert.deepEqual(normal.view.slice(0, 2), [2, 2]);
  assert.equal(normal.turns[1].pid, normal.turns[2].pid);
  assert.equal(normal.turns[1].killed, null);
});
