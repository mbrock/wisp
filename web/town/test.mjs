import assert from "node:assert/strict";
import { spawn, spawnSync } from "node:child_process";
import { once } from "node:events";
import { mkdtempSync, readFileSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { DatabaseSync } from "node:sqlite";
import { test } from "node:test";
import { setTimeout as delay } from "node:timers/promises";
import { tapeReader } from "../press/fork.mjs";
import { Conflict, town } from "./kernel.mjs";
import { edition, printing } from "./edition.mjs";

function directory(t) {
  const dir = mkdtempSync(join(tmpdir(), "wisp-town-"));
  t.after(() => rmSync(dir, { recursive: true }));
  return dir;
}

const plate = { event: "picture", wait: 1, topic: 1, choice: 1493 };
const ink = { event: "ink", wait: 2, topic: 2, choice: 3 };

function crash(dir, room, script) {
  const child = spawnSync(process.execPath, ["--input-type=module", "-e", `
    import { town } from './kernel.mjs';
    import { printing } from './edition.mjs';
    const [dir, room] = process.argv.slice(1);
    const die = () => process.kill(process.pid, 'SIGKILL');
    const press = printing(dir);
    const services = new Map([[1, press.adapter]]);
    ${script}
    die();
  `, dir, room], { cwd: new URL(".", import.meta.url), timeout: 15000 });
  assert.equal(child.signal, "SIGKILL", child.stderr.toString());
}

test("two desks, one old screen, a duplicate and a competing answer", async t => {
  const dir = directory(t), press = printing(dir);
  const k = town(dir, new Map([[1, press.adapter]]));
  assert.throws(() => town(dir), /locked/);
  const room = await k.create(edition);
  const initial = k.tape(room, 0);
  const read = await tapeReader(await WebAssembly.compile(readFileSync(new URL("../../core/zig-out/bin/wisp.wasm", import.meta.url))));
  assert.deepEqual(read(initial, "(room-turn 0 2 3)").slice(0, 8), [0, 86400, 2, 4, 0, 3, 0, 1]);
  assert.deepEqual(k.inspect(room).questions, [
    { id: 1, topic: 1, choices: [1493, 3379] }, { id: 2, topic: 2, choices: [1, 2, 3] },
  ]);
  for (const change of [{ topic: 1 }, { choice: 1493 }, { choice: "3" }, { wait: 3 }, { event: ":receipt:3" }])
    assert.throws(() => k.post(room, { ...ink, ...change }), Conflict);
  const late = { ...ink, choice: 2, event: "other" };
  assert.equal(k.post(room, ink), "pending");
  const advancing = k.step(room);
  await assert.rejects(k.step(room), Conflict);
  assert.equal(k.post(room, ink), "pending");
  assert.equal(k.post(room, late), "pending");
  assert.equal(k.post(room, plate), "pending");
  await advancing;
  assert.equal(k.inspect(room).questions[0].id, plate.wait);
  while (await k.step(room)) continue;
  assert.equal(k.post(room, ink), "accepted");
  assert.equal(k.post(room, plate), "accepted");
  assert.equal(k.post(room, late), "stale");
  assert.throws(() => k.post(room, { ...ink, choice: 1 }), Conflict);
  assert.throws(() => k.post(room, { ...ink, event: "new" }), Conflict);
  assert.throws(() => k.post(room, { ...plate, event: "forge", wait: 3 }), Conflict);
  assert.deepEqual(k.tape(room, 0), initial);
  // Source may take an extra CPU slice to draw the landscape.
  assert.deepEqual(k.history(room).map(t => t.reason).filter(s => s !== ":slice"), [":start", "ink", "picture"]);
  assert.equal(press.print(`${room}:3`), undefined);
  await k.dispatch(room, 3);
  await assert.rejects(k.dispatch(room, 3), Conflict);
  await k.step(room);
  assert.deepEqual(k.inspect(room).display, [1493, 3, 1, 1]);
  assert.deepEqual(k.ready(), []);
  assert.match(press.print(`${room}:3`), /MOONRISE \/ 1493/);
  k.close(); press.close();
});

test("a keyed offer survives a fork, a host restart and a reordered menu", async t => {
  const dir = directory(t), k = town(dir);
  const room = await k.create(`(defun room-main ()
    (with-room-decisions 9
      (let* ((a (vector 41)) (b (vector 41))
             (first (offer "Copy?" (option 17 "Same" a) (option 0 "Same" b)))
             (next (offer "Copy?" (option 0 "B" b) (option 17 "A" a))))
        (set! *room-display* (list (if (eq? first next) 1 0) (if (eq? next b) 1 0))))))`);
  const pick = { event: "first", wait: 1, topic: 9, choice: 0 };
  k.post(room, pick);
  await k.step(room);
  assert.deepEqual(k.inspect(room).questions, [{ id: 2, topic: 9, choices: [0, 17] }]);
  const tape = k.tape(room, 1);
  k.close();
  const read = await tapeReader(await WebAssembly.compile(readFileSync(new URL("../../core/zig-out/bin/wisp.wasm", import.meta.url))));
  assert.deepEqual(read(tape, "(room-turn 0 2 17)").slice(4), [0, 0]);
  assert.deepEqual(read(tape, "(room-turn 0 2 0)").slice(4), [1, 1]);
  const live = town(dir);
  assert.throws(() => live.post(room, { ...pick, event: "late" }), Conflict);
  live.post(room, { ...pick, event: "next", wait: 2 });
  await live.step(room);
  assert.deepEqual(live.inspect(room).display, [1, 1]);
  live.close();
});

test("a reviewed batch is admitted in full at an idle head, or not at all", async t => {
  const k = town(directory(t));
  const room = await k.create(edition);
  for (const last of [{ ...ink, choice: 9 }, { ...ink, event: plate.event }, { ...plate, event: "again" }]) {
    assert.throws(() => k.postBatch(room, 0, [plate, last]), Conflict);
    assert.equal(await k.step(room), false);
  }
  assert.throws(() => k.postBatch(room, 1, [plate, ink]), Conflict);
  k.postBatch(room, 0, [ink]);
  assert.throws(() => k.postBatch(room, 0, [plate]), Conflict);
  await k.step(room);
  assert.equal(k.post(room, ink), "accepted");
  assert.equal(await k.step(room), false);
  k.close();
});

test("a denied effect rolls back its whole checkpoint, including the answer", async t => {
  const dir = directory(t), denied = town(dir);
  const room = await denied.create(`(defun room-main ()
    (room-effect! 1 (list (room-choose! 2 '((3 . 71))))))`);
  const answer = { ...ink, wait: 1 };
  denied.post(room, answer);
  await assert.rejects(denied.step(room), /No grant/);
  assert.equal(denied.inspect(room).head, 0);
  assert.equal(denied.post(room, answer), "pending");
  assert.equal(denied.tape(room, 1), undefined);
  denied.close();
  const granted = town(dir, new Map([[1, { name: "sink", send: () => 1 }]]));
  await granted.step(room);
  assert.equal(granted.post(room, answer), "accepted");
  assert.equal(granted.inspect(room).effects[0].status, "ready");
  granted.close();
});

test("SIGKILL after admission, checkpoint, press commit and receipt never repeats the print", async t => {
  const dir = directory(t), start = town(dir);
  const room = await start.create(edition);
  start.close();
  crash(dir, room, `const k = town(dir, services); k.post(room, ${JSON.stringify(plate)}); k.post(room, ${JSON.stringify(ink)});`);
  crash(dir, room, `await town(dir, services).step(room);`);
  crash(dir, room, `const k = town(dir, services); while (await k.step(room)) continue;`);
  crash(dir, room, `
    const issue = press.adapter.send;
    press.adapter.send = (...args) => { issue(...args); die(); };
    await town(dir, services).dispatch(room, 3);
  `);
  const press = printing(dir);
  const original = press.print(`${room}:3`);
  assert.match(original, /WISP PRESS № 00001/);
  press.close();
  crash(dir, room, `await town(dir, services).dispatch(room, 3);`);
  const recovered = town(dir);
  assert.deepEqual(recovered.ready(), [room]);
  assert.equal(recovered.inspect(room).effects[0].status, "received");
  await recovered.step(room);
  assert.deepEqual(recovered.inspect(room).display, [1493, 3, 1, 1]);
  assert.deepEqual(recovered.ready(), []);
  recovered.close();
  const db = new DatabaseSync(join(dir, "studio.sqlite"), { readOnly: true });
  assert.deepEqual(db.prepare("SELECT svg FROM prints").all().map(p => p.svg), [original]);
  db.close();
});

test("an ambiguous call to an ordinary service needs a fresh operator decision", async t => {
  const dir = directory(t), adapter = { name: "ordinary", send: () => { throw new Error("lost"); } };
  const services = new Map([[2, adapter]]);
  const start = town(dir, services);
  const room = await start.create(`(defun room-main ()
    (set! *room-display* (list (or (room-effect! 2 '(42)) 17))))`);
  start.close();
  crash(dir, room, `services.set(2, { name: 'ordinary', send: die }); await town(dir, services).dispatch(room, 1);`);
  const k = town(dir, services);
  assert.deepEqual(k.ready(), []);
  assert.equal(k.inspect(room).effects[0].status, "uncertain");
  await assert.rejects(k.dispatch(room, 1), Conflict);
  k.resolve(room, 1, 1, "retry");
  await k.dispatch(room, 1);
  assert.throws(() => k.resolve(room, 1, 1, "retry"), Conflict);
  k.resolve(room, 1, 2, "stop");
  await k.step(room);
  assert.deepEqual(k.inspect(room).display, [17]);
  k.close();
});

test("admission before the deadline survives downtime; ties expire before delivery", async t => {
  const dir = directory(t);
  let now = 12345;
  const start = town(dir, new Map(), () => now);
  const early = await start.create(edition), tie = await start.create(edition);
  now = start.inspect(early).due - 1;
  start.post(early, plate); start.post(early, ink);
  now++;
  start.post(tie, plate);
  start.close();
  now += 500000;
  const k = town(dir, new Map([[1, { name: "press", send: () => 8 }]]), () => now);
  for (const room of k.ready()) while (await k.step(room)) continue;
  assert.equal(k.post(early, ink), "accepted");
  assert.equal(k.inspect(early).effects.length, 1);
  assert.equal(k.post(tie, plate), "stale");
  assert.equal(k.inspect(tie).state, "done");
  assert.deepEqual(k.inspect(tie).display, [0, 0, 0, 1]);
  assert.deepEqual(k.inspect(tie).questions, []);
  assert.equal(k.inspect(tie).tasks, 0);
  k.close();
});

test("a cancelled child cannot be resurrected by a late adapter receipt", async t => {
  const dir = directory(t), { promise, resolve } = Promise.withResolvers();
  let now = 0;
  const k = town(dir, new Map([[7, { name: "slow", send: () => promise }]]), () => now);
  const room = await k.create(`(defun room-main ()
    (room-spawn! (fn () (set! *room-display* (list (room-effect! 7 '(5))))))
    (sleep-until! 10) (set! *room-display* '(6)))`);
  const delivery = k.dispatch(room, 1);
  now = 10000;
  assert.deepEqual(k.ready(), [room]);
  await k.step(room);
  resolve(99);
  await delivery;
  await k.step(room);
  assert.deepEqual(k.inspect(room).display, [6]);
  assert.deepEqual(k.ready(), []);
  k.close();
  const db = new DatabaseSync(join(dir, "town.sqlite"), { readOnly: true });
  assert.equal(db.prepare("SELECT receipt FROM waits").get().receipt, 99);
  db.close();
});

test("a bounded CPU turn and an identically worded second wait survive fresh workers", async t => {
  const k = town(directory(t));
  const room = await k.create(`(defun work (n) (when (< 0 n) (yield!) (work (- n 1))))
    (defun ask-again () (room-choose! 4 '((2 . 71))))
    (defun room-main () (work 130) (set! *room-display* (list (ask-again) (ask-again))))`);
  assert.equal(k.inspect(room).state, "runnable");
  while (await k.step(room)) continue;
  const msg = { event: "first", wait: 1, topic: 4, choice: 2 };
  k.post(room, msg);
  await k.step(room);
  assert.equal(k.inspect(room).questions[0].id, 2);
  assert.throws(() => k.post(room, { ...msg, event: "old" }), Conflict);
  k.post(room, { ...msg, event: "fresh", wait: 2 });
  await k.step(room);
  assert.deepEqual(k.inspect(room).display, [71, 71]);
  k.close();
});

test("desk invitations survive a server restart and cannot answer for a sibling", async t => {
  const dir = directory(t);
  let base, host;
  async function boot() {
    host = spawn(process.execPath, ["server.mjs"], {
      cwd: new URL(".", import.meta.url), stdio: ["ignore", "pipe", "inherit"],
      env: { ...process.env, PORT: "0", TOWN_DIR: dir },
    });
    const [line] = await once(host.stdout, "data", { signal: AbortSignal.timeout(10000) });
    base = `http://127.0.0.1:${String(line).match(/listening on (\d+)/)[1]}`;
  }
  async function stop() {
    if (!host || host.exitCode !== null || host.signalCode !== null) return;
    const exit = once(host, "exit");
    host.kill("SIGKILL");
    await exit;
  }
  t.after(stop);
  const request = (token, path, data) => fetch(base + path, {
    method: data ? "POST" : "GET", headers: { "X-Wisp-Room": token, "X-Wisp-Action": "turn" },
    body: JSON.stringify(data),
  });
  await boot();
  const { token } = await (await request("", "/new", {})).json();
  const { links: [picture, color] } = await (await request(token, "/room")).json();
  const view = await (await request(color, "/room")).json();
  assert.equal(view.links, undefined);
  assert.deepEqual(view.questions.map(q => q.topic), [2]);
  assert.equal((await request(color, "/answer", plate)).status, 403);
  assert.equal((await request(picture, "/answer", ink)).status, 403);
  assert.equal((await request(color, "/answer", { ...ink, wait: plate.wait })).status, 409);
  const replies = await Promise.all([request(picture, "/answer", plate), request(color, "/answer", ink)]);
  assert.deepEqual(replies.map(r => r.status), [202, 202]);
  await stop();
  await boot();
  for (let i = 0; i < 100; i++) {
    if ((await (await request(color, "/room")).json()).state === "done") break;
    await delay(50);
  }
  assert.equal((await request(color, "/answer", ink)).status, 200);
  assert.equal((await request(color, "/answer", { ...ink, event: "second" })).status, 409);
  const svg = await (await request(picture, "/print")).text();
  assert.match(svg, /WISP PRESS № 00001/);
  assert.equal(await (await request(color, "/print")).text(), svg);
  await stop();
});
