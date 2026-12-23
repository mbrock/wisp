import assert from "node:assert/strict";
import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { test } from "node:test";
import { Conflict, town } from "../town/kernel.mjs";
import { browser } from "./browser.mjs";

test("a rehearsal cannot issue a print or deliver an answer to another wait", async t => {
  const directory = mkdtempSync(join(tmpdir(), "wisp-processes-"));
  t.after(() => rmSync(directory, { recursive: true }));
  let desk = await browser(directory);
  const room = await desk.create();
  const { head, jobs, receipts } = desk.inspect(room);
  const [silver, alder, reader, binder] = jobs;
  assert.deepEqual(receipts.map(r => r.receipt), [1, 2]);
  assert.equal(jobs.flatMap(j => j.options).length, 10);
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
  assert.deepEqual(saved.jobs.slice(0, 2).map(j => j.result), expected);
  assert.deepEqual(saved.jobs[0].locals, silver.locals);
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
  assert.deepEqual(final.jobs.map(j => j.result), [...expected, "42", "(:BOUND :ULTRAMARINE)"]);
  assert.deepEqual(final.receipts, receipts);
  assert.deepEqual(desk.inspect(room, final.jobs[3].before).jobs.map(j => j.wait),
    [undefined, undefined, undefined, binder.wait]);
  desk.close();
});
