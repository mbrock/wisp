import assert from "node:assert/strict";
import { spawn } from "node:child_process";
import { once } from "node:events";
import { mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { test } from "node:test";
import { Conflict, town } from "../town/kernel.mjs";
import { browser, ferry } from "./browser.mjs";

function temporary(t) {
  const directory = mkdtempSync(join(tmpdir(), "wisp-processes-"));
  t.after(() => rmSync(directory, { recursive: true }));
  return directory;
}

test("a rehearsal cannot issue a print or deliver an answer to another wait", async t => {
  const directory = temporary(t);
  let desk = await browser(directory);
  const room = await desk.create();
  const { head, jobs, receipts } = desk.inspect(room);
  const [main, silver, alder, reader, binder] = jobs;
  assert.match(main.detail, /:EXIT/);
  assert.deepEqual(receipts.map(r => r.receipt), [1, 2]);
  assert.equal(jobs.flatMap(j => j.options ?? []).length, 10);
  const expected = [silver, alder].map(job => {
    const number = Number(new Map(job.locals).get("RECEIPT"));
    const { id } = receipts.find(r => r.receipt === number);
    assert.ok(desk.print(room, id).includes(job.name));
    assert.match(job.html, /WISP:RESTART-CHOICE/);
    assert.equal(job.options[1].service, 1);
    return `(:REGISTERED ${number})`;
  });
  assert.notEqual(expected[0], expected[1]);
  assert.deepEqual([silver, alder].map(j => j.options[0].result), expected);

  const { answers } = await desk.policy(room, head, "(fn (q keys) (when (includes? keys 10) 10))");
  assert.deepEqual(answers, [silver, alder].map(({ wait }) => ({ wait, key: 10 })));
  const odd = await desk.policy(room, head, `(let ((n 0)) (fn (q keys)
    (set! n (+ 1 n)) (when (eq? (mod n 2) 1) (head keys))))`);
  assert.deepEqual(odd.answers, [answers[0], { wait: reader.wait, key: 31 }]);
  const denied = await desk.policy(room, head, '(fn (q keys) (search "secret"))');
  assert.match(denied.error, /Handlers can only/);
  for (const invalid of [[], [answers[0], answers[0]], [answers[0], { wait: alder.wait, key: 20 }],
    [{ wait: reader.wait, key: 10 }], [{ wait: 0, key: 10 }], [{ wait: silver.wait, key: "10" }]])
    await assert.rejects(desk.apply(room, head, invalid), Conflict);
  assert.equal(desk.inspect(room).head, head);
  assert.throws(() => desk.inspect(room, head - 1), Conflict);

  const applying = desk.apply(room, head, answers);
  await assert.rejects(desk.apply(room, head, [{ wait: reader.wait, key: 31 }]), Conflict);
  const saved = await applying;
  assert.deepEqual(saved.jobs.slice(1, 3).map(j => j.result), expected);
  assert.deepEqual(saved.jobs[1].locals, silver.locals);
  assert.deepEqual(saved.receipts, receipts);
  assert.deepEqual(desk.inspect(room, head).jobs, jobs);
  await assert.rejects(desk.apply(room, head, [{ wait: reader.wait, key: 31 }]), Conflict);
  desk.close();

  // Lose the browser host between the two native turns of the next batch.
  const kernel = town(directory);
  kernel.postBatch(room, saved.head, [reader, binder].map(({ pid, wait }, i) => {
    const choice = [31, 42][i];
    return { event: `answer_${wait}_${choice}`, wait, topic: pid, choice };
  }));
  await kernel.step(room);
  kernel.close();
  desk = await browser(directory);
  const final = desk.inspect(room);
  assert.deepEqual(final.jobs.map(j => j.result), [":CLOSED", ...expected, "42", "(:BOUND :ULTRAMARINE)"]);
  assert.deepEqual(final.receipts, receipts);
  assert.deepEqual(desk.inspect(room, final.jobs[4].before).jobs.map(j => j.wait),
    [undefined, undefined, undefined, undefined, binder.wait]);
  desk.close();
});

test("a message wakes a peer, whose next decision and restart survive a reboot", async t => {
  const directory = temporary(t);
  let desk = await browser(directory, ferry);
  const room = await desk.create();
  const initial = desk.inspect(room);
  const [master, tower] = initial.jobs;
  assert.match(master.detail, /:INBOX 0 1 :OPEN.*:TIMER 12/);
  assert.deepEqual(tower.options.map(o => o.next[0].question), ["Depth 6 m. Which ferry?", "Depth 3 m. Which ferry?"]);
  assert.equal(initial.timer.result, ":HARBOUR-CLOSED");
  const west = await desk.apply(room, initial.head, [{ wait: tower.wait, key: 3 }]);
  assert.equal(west.timer, null);
  assert.equal(west.jobs[0].question, tower.options[1].next[0].question);
  assert.equal(new Map(west.jobs[0].locals).get("DEPTH"), "3");
  assert.match(west.jobs[0].html, /WISP:OFFER/);
  assert.match(west.jobs[0].options[0].next[0].question, /Too shallow/);
  assert.equal(west.jobs[0].options[1].result, "(:ARRIVED :WEST 2)");
  await assert.rejects(desk.advance(room, west.head), Conflict);
  desk.close();
  desk = await browser(directory, ferry);
  const stuck = await desk.apply(room, west.head, [{ wait: west.jobs[0].wait, key: 4 }]);
  assert.match(stuck.jobs[0].html, /WISP:RESTART-CHOICE/);
  const final = await desk.apply(room, stuck.head, [{ wait: stuck.jobs[0].wait, key: 0 }]);
  assert.equal(final.jobs[0].result, ":MOORED");
  assert.equal(final.jobs[0].before, stuck.head);
  assert.deepEqual(desk.inspect(room, initial.head).jobs, initial.jobs);
  const late = await desk.create();
  const closed = await desk.advance(late, 0);
  assert.equal(closed.jobs[0].result, initial.timer.result);
  assert.equal(closed.jobs[1].status, "CANCELLED");
  await assert.rejects(desk.apply(late, 0, [{ wait: tower.wait, key: 6 }]), Conflict);
  desk.close();
});

test("a combined proposal can wake an unselected process that requests forbidden I/O", async t => {
  const desk = await browser(temporary(t), { source: `(defun room-main ()
    (let ((box (make-inbox 2)))
      (room-spawn! (fn () (send-message! box (choose "A?" 11 12))))
      (room-spawn! (fn () (send-message! box (room-choose! 99 '((7 . 42))))))
      (receive! box) (receive! box) (room-effect! 1 '(0))))` });
  t.after(() => desk.close());
  const room = await desk.create();
  const { jobs: [, first, second], head } = desk.inspect(room);
  assert.equal(first.name, "Task 2");
  assert.equal(second.question, "99");
  assert.equal(second.html, null);
  const { answers, blocked } = await desk.policy(room, head, "(fn (q keys) (head keys))");
  assert.match(blocked, /external service/);
  await assert.rejects(desk.apply(room, head, answers), Conflict);
  assert.equal(desk.inspect(room).head, head);
  const one = await desk.apply(room, head, [answers[1]]);
  assert.equal(one.jobs[1].options[0].boundary, "service 1");
  assert.deepEqual(one.receipts, []);
  await assert.rejects(desk.apply(room, one.head, [answers[0]]), Conflict);
});

test("a failure or retired wait stops the rehearsal before the next delivery", async t => {
  const desk = await browser(temporary(t), { source: `(defun room-main ()
    (room-spawn! (fn () (choose "Child?" 42)))
    (restart-choice "Parent?" (1 "Finish" :finished) (2 "Fail" (error :bad))))` });
  t.after(() => desk.close());
  const room = await desk.create();
  const { jobs: [parent, child], head } = desk.inspect(room);
  assert.match(parent.options[1].blocked, /fail/);
  const batch = [{ wait: parent.wait, key: 1 }, { wait: child.wait, key: 1 }];
  await assert.rejects(desk.apply(room, head, batch), Conflict);
  const result = await desk.apply(room, head, batch.toReversed());
  assert.deepEqual(result.jobs.map(j => j.result), [":FINISHED", "42"]);
});

test("only locally installed programs can start and room links stay in their database", async t => {
  const directory = temporary(t), file = join(directory, "parcel.wisp");
  writeFileSync(file, `(defun room-main ()
    (let ((parcel (choose "Deliver what?" :letter :book)))
      (offer "Where?" (option 7 "Home" (list parcel :home)) (option 0 "Office" (list parcel :office)))))`);
  const host = spawn(process.execPath, ["server.mjs", file], {
    cwd: new URL(".", import.meta.url), stdio: ["ignore", "pipe", "inherit"],
    env: { ...process.env, PROCESS_DIR: directory, PORT: "0" },
  });
  try {
    const [line] = await once(host.stdout, "data", { signal: AbortSignal.timeout(10000) });
    const port = String(line).match(/listening on (\d+)/)[1];
    const post = (path, room = "", data = {}) => fetch(`http://127.0.0.1:${port}/${path}`, {
      method: "POST", headers: { "X-Wisp-Room": room, "X-Wisp-Action": "turn" }, body: JSON.stringify(data),
    });
    assert.equal((await post("new", "", { app: file })).status, 400);
    const { room } = await (await post("new", "", { app: "parcel", source: "(error :ignored)" })).json();
    assert.match(room, /^parcel\./);
    assert.equal((await post("view", room.split(".")[1])).status, 409);
    const apply = async (head, wait, key) => (await post("apply", room, { head, answers: [{ wait, key }] })).json();
    const next = await apply(0, 1, 2);
    assert.equal(next.jobs[0].question, "Where?");
    assert.equal((await apply(next.head, next.jobs[0].wait, 0)).jobs[0].result, "(:BOOK :OFFICE)");
  } finally {
    const closed = once(host, "close");
    host.kill();
    await closed;
  }
});
