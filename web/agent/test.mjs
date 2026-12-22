import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { mkdtempSync, readFileSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { test } from "node:test";
import { tapeReader } from "../press/fork.mjs";
import { Conflict, desk } from "./desk.mjs";
import { decision, inference } from "./research.mjs";

function directory(t) {
  const path = mkdtempSync(join(tmpdir(), "fieldwork-"));
  t.after(() => rmSync(path, { recursive: true }));
  return path;
}

function call(name, args) {
  return { status: "completed", output: [{ type: "function_call", call_id: crypto.randomUUID(),
    name, arguments: JSON.stringify(args) }] };
}

// Kill the process owning SQLite, not just a disposable Lisp evaluator.
function crash(dir, script) {
  const child = spawnSync(process.execPath, ["--input-type=module", "-e", `
    import { desk } from './desk.mjs';
    const call = ${call};
    const die = () => process.kill(process.pid, 'SIGKILL');
    const dir = process.argv[1];
    ${script}
  `, dir], { cwd: new URL(".", import.meta.url), timeout: 15000 });
  assert.equal(child.signal, "SIGKILL", child.stderr.toString());
}

test("a missing model receipt needs permission; a committed one skips inference", async t => {
  const dir = directory(t);
  crash(dir, `
    const d = desk(dir, () => call('finish', { text: 'recorded' }));
    await d.start('safe', 'goal');
    await d.step('safe');
    d.close();
    const next = desk(dir, die);
    await next.start('unknown', 'goal');
    await next.run('unknown');
  `);
  const requests = [];
  const d = desk(dir, request => { requests.push(request); return call("finish", { text: "replacement" }); });
  assert.throws(() => desk(dir), /locked/);
  await Promise.all(d.recover());
  assert.equal(requests.length, 0);
  const safe = d.inspect("safe").rows;
  assert.equal(safe[0].receipt.args.text, "recorded");
  assert.equal(safe[1].state, "review");
  const uncertain = d.inspect("unknown").rows.at(-1);
  assert.equal(uncertain.state, "uncertain");
  d.answer("unknown", { ...uncertain, action: "retry" });
  await d.run("unknown");
  assert.equal(requests.length, 1);
  assert.equal(d.inspect("unknown").rows[0].attempt, 2);
  assert.throws(() => d.answer("unknown", { ...uncertain, action: "retry" }), Conflict);
  d.close();
  crash(dir, `
    const d = desk(dir, die);
    d.answer('safe', { step: 2, attempt: 0, action: 'approve' });
    await d.step('safe');
    await d.step('safe');
    die();
  `);
  const recovered = desk(dir);
  assert.equal(recovered.inspect("safe").rows.at(-1).receipt.text, "recorded");
  await Promise.all(recovered.recover());
  const rows = recovered.inspect("safe").rows;
  assert.deepEqual(rows.map(r => r.kind), ["model", "review", "save", "done"]);
  assert.equal(rows.at(-1).ref, 3);
  assert.deepEqual(recovered.recover(), []);
  recovered.close();
});

test("a scout rejoins its parent, then a human wait travels to Wasm and another database", async t => {
  const dir = directory(t), requests = [];
  const script = [call("delegate", { question: "Find answer!" }),
    call("search", { query: "(defun answer!" }), call("finish", { text: "Ticket checked" }),
    call("ask", { question: "Short or long?" }), call("finish", { text: "First draft" }),
    call("finish", { text: "Second draft" })];
  const model = request => { requests.push(request); return script.shift(); };
  const d = desk(dir, model);
  await d.start("a", "Compare tickets");
  await d.run("a");
  assert.equal(requests[1].input[0].content, "Find answer!");
  assert.match(requests[2].input.at(-1).output, /engine.wisp:\d+:/);
  assert.equal(requests[3].input.length, 3);
  assert.equal(requests[3].input.at(-1).output, "Ticket checked");
  const rows = d.inspect("a").rows, wait = rows.at(-1);
  assert.equal(wait.state, "ask");
  const evaluate = await tapeReader(await WebAssembly.compile(readFileSync(new URL("../../core/zig-out/bin/wisp.wasm", import.meta.url))));
  const tasks = "(length (parked-tasks *desk*))";
  assert.equal(evaluate(d.tape("a", 2), tasks), 2);
  assert.equal(evaluate(d.tape("a", wait.step), tasks), 1);
  const text = 'short\n") (raise :oops) ; 你好';
  d.answer("a", { ...wait, action: "answer", text });
  assert.throws(() => d.answer("a", { ...wait, action: "answer", text: "lost" }), Conflict);
  await d.run("a");
  assert.equal(requests[4].input.at(-1).output, text);
  const review = d.inspect("a").rows.at(-1);
  assert.equal(review.state, "review");
  const tape = d.tape("a", review.step);
  assert.deepEqual(evaluate(tape, `(resume-desk :approve ${review.step})`), [6, review.ref]);
  assert.equal(evaluate(tape, `(resume-desk :revise ${review.step})`)[0], 1);
  d.answer("a", { ...review, action: "revise", text: "Explain why" });
  await d.run("a");
  assert.throws(() => d.answer("a", { ...review, action: "approve" }), Conflict);
  const next = d.inspect("a").rows.at(-1);
  d.answer("a", { ...next, action: "approve" });
  await d.run("a");
  assert.equal(d.inspect("a").rows.at(-2).receipt.text, "Second draft");
  assert.throws(() => d.pack("a", 1), Conflict);
  const copy = desk(directory(t), model);
  copy.restore("b", d.pack("a", review.step));
  assert.deepEqual(copy.tape("b", review.step), tape);
  assert.deepEqual(copy.inspect("b").rows.at(-1), review);
  copy.answer("b", { ...review, action: "approve" });
  await copy.run("b");
  assert.equal(copy.inspect("b").rows.at(-2).receipt.text, "First draft");
  assert.equal(requests.length, 6);
  copy.close();
  d.close();
});

test("late model results, unauthorized paths, delegation and actions cannot advance a turn", async t => {
  const pending = Promise.withResolvers();
  const d = desk(directory(t), () => pending.promise);
  await d.start("a", "question");
  const work = d.run("a");
  const current = d.inspect("a").rows.at(-1);
  assert.equal(current.state, "calling");
  d.answer("a", { ...current, action: "cancel" });
  pending.resolve(call("finish", { text: "late" }));
  await work;
  assert.equal(d.inspect("a").rows[0].state, "cancelled");
  assert.equal(d.inspect("a").rows[0].receipt, null);
  d.close();
  const request = inference("question", [1, 0, 2, 0]);
  assert.throws(() => decision(request, call("read", { file: "../.env", line: 1 })));
  assert.throws(() => decision(request, call("delegate", { question: "more" })));
  assert.throws(() => decision(request, call("approve", {})));
  assert.deepEqual(inference("question", [1, 0, 1, 1]).tools.map(t => t.name), ["finish"]);
});
