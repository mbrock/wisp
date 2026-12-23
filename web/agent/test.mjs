import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { mkdtempSync, readFileSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { test } from "node:test";
import { Worker } from "node:worker_threads";
import { tapeReader } from "../press/fork.mjs";
import { chosen, runCode, runPolicy } from "./code.mjs";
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
  assert.throws(() => decision(request, call("code", { source: "42" })));
  assert.deepEqual(inference("question", [1, 0, 1, 1]).tools.map(t => t.name), ["finish"]);
});

test("a guest can combine reads across GC without passing library text to the reader", async () => {
  const result = await runCode(`
    (let* ((hit (head (search "(defun answer!")))
           (src (head (lines (head hit) (second hit))))
           (xs (samples "changes-1000" "vm")))
      (gc)
      (list (string-equal? (third hit) (third src))
            (search "no-such-wisp-source-786") (head xs) (medians xs)
            (medians (samples "changes-1000" "deno"))))`);
  assert.equal(result.text, "(T NIL (2506266 59489201 641) (2595699 87664) (17931260 2755))");
  assert.deepEqual(result.calls.map(c => c.request[0]), ["search", "lines", "samples", "search", "samples"]);
  assert.deepEqual(result.calls.at(-1), { request: ["samples", "changes-1000", "deno"], rows: 12, bytes: 144 });
});

test("a guest can update a field defined earlier in the same submission", async () => {
  const result = await runCode(`
    (deflayout basket count)
    (let ((b (make-basket 41))) (inc! (basket-count b)) (basket-count b))`);
  assert.equal(result.text, "42");
});

test("only validated library requests leave a disposable guest", async () => {
  const first = await runCode('(write "search") (defun guest-only () 42) (guest-only)');
  assert.deepEqual(first, { action: "result", text: "42", calls: [] });
  for (const [source, reason] of [
    ['(guest-only)', /UNDEFINED-FUNCTION/], ['(load "README.org")', /AccessDenied/],
    ['(lines "../.env" 1)', /outside/], ['(lines "README.org" 0)', /positive/],
    ['(send! :library (vector "save" "x"))', /Denied/],
    ['(samples "fields" "unknown")', /Unknown/], ['(string-repeat "x" 9000)', /8 KiB/],
    ['é'.repeat(2001), /4000 bytes/],
  ]) {
    const result = await runCode(source);
    assert.equal(result.failed, true, source);
    assert.match(result.text, reason);
    assert.deepEqual(result.calls, []);
  }
  const many = await runCode(`(defun again (n) (when (< 0 n) (samples "tak" "vm") (again (- n 1)))) (again 33)`);
  assert.match(many.text, /32 reads/);
  assert.equal(many.calls.length, 32);
});

test("an infinite guest can be cancelled or timed out without blocking the desk", async t => {
  const source = "(defun spin () (spin)) (spin)";
  const d = desk(directory(t), () => call("code", { source }));
  await d.start("a", "question", true);
  await d.step("a");
  await d.step("a");
  const running = d.run("a");
  const current = d.inspect("a").rows.at(-1);
  assert.equal(current.kind, "code");
  d.answer("a", { ...current, action: "cancel" });
  await running;
  assert.equal(d.inspect("a").rows.at(-1).state, "cancelled");
  d.close();
  const timeout = runCode(source);
  assert.equal((await runCode("(+ 20 22)")).text, "42");
  assert.match((await timeout).text, /3 seconds/);
});

test("Code Mode recovers a pending program, returns only its value and survives a review fork", async t => {
  const dir = directory(t);
  crash(dir, `
    const d = desk(dir, () => call('code', { source: '(lines "../.env" 1)' }));
    await d.start('a', 'question', true);
    await d.step('a');
    await d.step('a');
    die();
  `);
  const requests = [];
  const d = desk(dir, request => {
    requests.push(request);
    return requests.length === 1 ? call("code", { source: '(length (samples "fields" "lua"))' })
      : call("finish", { text: "Checked." });
  });
  await Promise.all(d.recover());
  assert.equal(requests.length, 2);
  assert.match(requests[0].input.at(-1).output, /outside/);
  assert.equal(requests[1].input.at(-1).output, "12");
  const { rows, codeMode } = d.inspect("a");
  assert.ok(codeMode);
  assert.equal(rows[3].receipt.calls.length, 1);
  const review = rows.at(-1);
  assert.equal(review.state, "review");
  d.restore("b", d.pack("a", review.step));
  d.answer("b", { ...review, action: "revise", text: "Check again" });
  await d.run("b");
  assert.deepEqual(requests.at(-1).tools.map(t => t.name), ["finish", "code", "ask"]);
  assert.equal(d.inspect("a").rows.at(-1).state, "review");
  d.close();
});

test("a kill between committing a read and delivering it needs neither earlier read again", async t => {
  const dir = directory(t);
  crash(dir, `
    import { Worker } from 'node:worker_threads';
    const send = Worker.prototype.postMessage;
    let replies = 0;
    Worker.prototype.postMessage = function (bytes) {
      if (++replies === 2) die();
      return send.call(this, bytes);
    };
    const source = '(let* ((a (medians (samples "changes-1000" "vm"))) (b (medians (samples "changes-1000" "deno")))) (list a b))';
    const d = desk(dir, () => call('code', { source }));
    await d.start('a', 'compare', true);
    await d.run('a');
  `);
  const send = t.mock.method(Worker.prototype, "postMessage");
  const requests = [];
  const d = desk(dir, request => { requests.push(request); return call("finish", { text: "Checked" }); });
  await Promise.all(d.recover());
  assert.equal(send.mock.callCount(), 0);
  assert.equal(requests.length, 1);
  assert.equal(requests[0].input.at(-1).output, "((2595699 87664) (17931260 2755))");
  assert.equal(d.inspect("a").rows[1].receipt.calls.length, 2);
  d.close();
});

test("a choice travels with its closure, forks after answering, and returns once to the model", async t => {
  const source = `(let* ((n (length (samples "tak" "vm"))) (f (fn (x) (+ n x)))
                        (first (choose "Where?" "Here" "There"))
                        (m (length (samples "fields" "lua")))
                        (last (choose "When?" "Now" "Later")))
                   (list first last (call f m)))`;
  const requests = [];
  const model = request => {
    requests.push(request);
    return requests.length === 1 ? call("code", { source }) : call("finish", { text: "Checked" });
  };
  const dir = directory(t), d = desk(dir, model);
  await d.start("a", "choose", true);
  await d.run("a");
  assert.equal(requests[0].model, "gpt-6.2-sol");
  const wait = d.inspect("a").rows.at(-1);
  assert.equal(wait.state, "choice");
  assert.match(wait.choice.locals, /N = 12/);
  assert.equal(wait.choice.calls.length, 1);
  assert.ok(wait.choice.bytes > 0 && !('image' in wait.choice));
  const pick = { ...wait, action: "choose", index: 0 };
  for (const index of [-1, 2, "1", 0.5]) assert.throws(() => d.answer("a", { ...pick, index }), Conflict);
  d.answer("a", pick);
  assert.throws(() => d.answer("a", pick), Conflict);
  d.close();
  const resumed = desk(dir, model);
  await Promise.all(resumed.recover());
  const second = resumed.inspect("a").rows.at(-1);
  assert.equal(second.choice.question, "When?");
  assert.match(second.choice.locals, /FIRST = "Here"/);
  assert.equal(second.choice.calls.length, 1);
  assert.throws(() => resumed.answer("a", pick), Conflict);
  const copy = desk(directory(t), model);
  copy.restore("b", resumed.pack("a", wait.step));
  assert.deepEqual(copy.inspect("b").rows.at(-1), wait);
  copy.answer("b", { ...pick, index: 1 });
  await copy.run("b");
  assert.equal(requests.length, 1);
  for (const [desk, job, index, output] of [[resumed, "a", 0, '("Here" "Now" 24)'], [copy, "b", 1, '("There" "Later" 24)']]) {
    desk.answer(job, { ...second, action: "choose", index });
    await desk.run(job);
    const input = requests.at(-1).input;
    assert.equal(input.length, 3);
    assert.equal(input.at(-1).output, output);
    assert.equal(desk.inspect(job).rows.at(-1).state, "review");
  }
  assert.equal(requests.length, 3);
  copy.restore("c", resumed.pack("a", second.step));
  copy.answer("c", { ...second, action: "cancel" });
  assert.throws(() => copy.answer("c", { ...second, action: "choose", index: 0 }), Conflict);
  copy.close();
  resumed.close();
});

test("a saved loop forgets finished turns and forks the unfinished collection", async () => {
  const stop = start => runCode(`
    (collecting
      (emit! :start)
      (iterate next ((i ${start}) (sum 0))
        (if (eq? i 0) (emit! sum)
          (let* ((j (- i 1))
                 (count (or (not (eq? i 500)) (equal? "Yes" (choose "Count 500?" "Yes" "No")))))
            (call next j (if count (+ sum i) sum)))))
      (emit! :end))`, undefined, { canChoose: true });
  const first = await stop(500), later = await stop(1500);
  for (const wait of [first, later]) assert.equal(wait.question, "Count 500?", wait.text);
  assert.equal(Buffer.from(later.image, "base64").length, Buffer.from(first.image, "base64").length);
  for (const [index, sum] of [[0, 1125750], [1, 1125250]]) {
    const result = await runCode(null, undefined, { saved: chosen(later, index) });
    assert.equal(result.text, `(:START ${sum} :END)`);
  }
});

test("stateless policy tapes do not retain the questions they answered", async () => {
  const policy = { source: "(fn (q xs) (head xs))" };
  let size;
  for (let turn = 0; turn < 4; turn++) {
    const question = `retention-probe-${turn}`;
    const result = await runPolicy({ question, options: ["Yes", "No"], policy });
    assert.equal(result.index, 0, result.error);
    policy.image = result.image;
    const bytes = Buffer.from(result.image, "base64");
    assert.ok(!bytes.includes("retention-probe-"));
    size ??= bytes.length;
    assert.equal(bytes.length, size);
  }
});

test("nested decision handlers can ask outward, decline and resume with their scope intact", async () => {
  const wait = await runCode(`
    (defun pick (q) (choose q "A" "B"))
    (with-decision-handler (fn (q xs) (when (string-equal? q "outer") (head xs)))
      (let ((count 0))
        (with-decision-handler
          (fn (q xs)
            (set! count (+ count 1))
            (if (eq? count 1) nil
              (if (eq? count 2) (choose "Confirm" "A" "B") (second xs))))
          (list (pick "outer") (pick "inner") (pick "outer") count))))`, undefined, { canChoose: true });
  assert.equal(wait.question, "Confirm");
  assert.match(wait.locals, /COUNT = 2/);
  for (const [index, answer] of [[0, "A"], [1, "B"]]) {
    const result = await runCode(null, undefined, { saved: chosen(wait, index) });
    assert.equal(result.text, `("A" "${answer}" "B" 3)`);
  }
  const bad = await runCode(`(with-decision-handler (fn (q xs) "C")
    (try (choose "test" "A" "B") (catch (e k) e)))`);
  assert.equal(bad.text, '(INVALID-DECISION "C")');
});

test("a desk reply selects the guest's original object across a tape boundary", async () => {
  for (const choice of ['(choose "Pick" x "Other")', '(offer "Pick" (option 19 "First" x) (option 7 "Other" nil))']) {
    const wait = await runCode(`(let ((x (string-append "Fi" "rst"))) (eq? x ${choice}))`, undefined, { canChoose: true });
    assert.deepEqual(wait.options, ["First", "Other"]);
    const result = await runCode(null, undefined, { saved: chosen(wait, 0) });
    assert.equal(result.text, "T");
  }
});

test("a separate Wisp handler survives a kill, a library read and a portable human fork", async t => {
  const dir = directory(t);
  const source = `(let* ((x (choose "One" "A" "B")) (n (length (samples "fields" "vm")))
                       (y (choose "Two" "C" "D")) (z (choose "Three" "E" "F")))
                  (list x n y z))`;
  const policy = `(let ((private-counter 0)) (fn (q options)
    (set! private-counter (+ 1 private-counter))
    (if (eq? private-counter 1) (second options)
      (if (eq? private-counter 3) (head options) nil))))`;
  crash(dir, `
    const d = desk(dir, () => call('code', { source: ${JSON.stringify(source)} }));
    await d.start('a', 'question', true);
    await d.run('a');
    d.answer('a', { step: 2, attempt: 0, action: 'handler', text: ${JSON.stringify(policy)} });
    die();
  `);
  const requests = [];
  const model = request => { requests.push(request); return call("finish", { text: "Checked" }); };
  const d = desk(dir, model, null);
  await d.step("a");
  assert.equal(d.inspect("a").rows.at(-1).receipt.by, "wisp");
  d.close();
  const next = desk(dir, model, null);
  await Promise.all(next.recover());
  const wait = next.inspect("a").rows.at(-1);
  assert.equal(wait.choice.question, "Two");
  assert.equal(wait.state, "choice");
  assert.equal(wait.choice.calls.length, 1);
  assert.ok(wait.choice.policy.bytes > 0 && !("image" in wait.choice.policy));
  assert.doesNotMatch(wait.choice.locals, /PRIVATE-COUNTER/);
  const copy = desk(directory(t), model, null);
  copy.restore("override", next.pack("a", 2));
  assert.equal(copy.inspect("override").rows.at(-1).choice.policy, undefined);
  copy.restore("b", next.pack("a", wait.step));
  for (const [host, job, index, value] of [[next, "a", 1, "D"], [copy, "b", 0, "C"]]) {
    host.answer(job, { ...wait, action: "choose", index });
    await host.run(job);
    const rows = host.inspect(job).rows;
    assert.deepEqual(rows.filter(r => r.choice).map(r => r.receipt.by), ["wisp", "human", "wisp"]);
    assert.equal(rows[4].receipt.text, `("B" 12 "${value}" "E")`);
    assert.match(requests.at(-1).input.at(-1).output, /Wisp handler selected option 1 at desk choice #3/);
    assert.doesNotMatch(JSON.stringify(requests.at(-1)), /private-counter/);
    assert.equal(rows.at(-1).state, "review");
    assert.throws(() => host.answer(job, { ...rows.at(-1), action: "handler", text: policy }), Conflict);
  }
  assert.equal(requests.length, 2);
  next.close();
  copy.close();
});

test("a failed handler cannot consume a choice, read files or grant another Jev call", async t => {
  const source = '(choose "What?" "A" "B")';
  let calls = 0;
  const d = desk(directory(t), () => call("code", { source }), () => { calls++; throw Error(); });
  await d.start("a", "test", true);
  await d.run("a");
  const current = () => d.inspect("a").rows.at(-1);
  const handler = text => ({ ...current(), action: "handler", text });
  for (const text of [" ", "é".repeat(1501)]) assert.throws(() => d.answer("a", handler(text)), Conflict);
  for (const text of ['(fn (q xs) (lines "README.org" 1))', '(fn (q xs) "approve")',
    '(fn (q xs) (send! :library (vector "policy" "pick" "C")))', '(fn (q xs) (choose "Q" "A" "B"))']) {
    const install = handler(text);
    d.answer("a", install);
    assert.throws(() => d.answer("a", install), Conflict);
    await d.run("a");
    assert.equal(current().state, "choice");
    assert.ok(current().choice.policy.error);
    assert.equal(current().receipt, null);
    assert.throws(() => d.answer("a", { ...install, action: "choose", index: 0 }), Conflict);
  }
  assert.equal(calls, 0);
  d.answer("a", handler("(fn (q xs) nil)"));
  await d.run("a");
  assert.ok(current().choice.canAskJev);
  d.answer("a", { ...current(), action: "jev", text: "" });
  await d.run("a");
  d.answer("a", { ...current(), action: "detach" });
  assert.equal(current().choice.policy, undefined);
  assert.throws(() => d.answer("a", { ...current(), action: "jev", text: "" }), Conflict);
  assert.equal(calls, 1);
  d.answer("a", handler("(fn (q xs) (head xs))"));
  d.answer("a", { ...current(), action: "cancel" });
  d.restore("fork", d.pack("a", current().step));
  const fork = d.inspect("fork").rows.at(-1);
  assert.equal(fork.state, "choice");
  assert.equal(fork.choice.policy, undefined);
  d.close();
});

test("a restored guest keeps its authority and remaining budgets", async () => {
  const ask = '(choose "Next?" "A" "B")';
  assert.match((await runCode(ask)).text, /No more human choices/);
  const run = (source, saved) => runCode(source, undefined, { canChoose: true, saved });
  assert.match((await run('(choose "Next?" "A" "A")')).text, /distinct/);
  assert.match((await run(`(let* ((x (string-repeat "x" 2100000)) (y ${ask})) (list x y))`)).text, /2 MiB/);
  let wait = await run(`${ask} `.repeat(5));
  for (let i = 0; i < 4; i++) {
    const saved = chosen(wait, 0);
    wait = await run(null, saved);
    if (i < 3) assert.ok(wait.remaining < saved.remaining);
  }
  assert.match(wait.text, /No more human choices/);
  const full = await run(`(defun more (n) (when (< 0 n) (samples "tak" "vm") (more (- n 1))))
    (more 31) ${ask} (more 2)`);
  const result = await run(null, chosen(full, 1));
  assert.match(result.text, /32 reads/);
  assert.equal(result.calls.length, 1);
});

test("Jev can supply a choice once, but cannot approve or replace a weak decision", async t => {
  const dir = directory(t), requests = [];
  const source = '(let* ((private 42)) (list private (choose "Which?" "A" "B")))';
  const model = request => request.input.length === 1 ? call("code", { source }) : call("finish", { text: request.input.at(-1).output });
  const result = (p, support, choice = "option1") => ({ model: "jev-test", answers: {
    pick: { type: "choice", choice, probabilities: { option0: 1 - p, option1: p } },
    supported: { type: "noul", noul: support },
  } });
  const pending = Promise.withResolvers();
  const results = [result(0.9, 0.8), result(0.99, 0.79), result(0.89, 1), result(1, 1, "approve"), pending.promise];
  const judge = request => { requests.push(request); return results.shift(); };
  const d = desk(dir, model, judge);
  await d.start("a", "original", true);
  await d.run("a");
  const wait = d.inspect("a").rows.at(-1);
  const delegate = { ...wait, action: "jev", text: "my policy" };
  d.answer("a", delegate);
  assert.throws(() => d.answer("a", delegate), Conflict);
  await d.step("a");
  assert.deepEqual(requests, [{ context: "my policy", question: "Which?", options: ["A", "B"] }]);
  d.close();
  const next = desk(dir, model, judge);
  await Promise.all(next.recover());
  assert.equal(requests.length, 1);
  const rows = next.inspect("a").rows;
  assert.equal(rows[1].receipt.by, "jev");
  assert.equal(rows[2].receipt.text, '(42 "B")');
  assert.match(rows.at(-2).receipt.args.text, /Jev selected option 2/);
  assert.doesNotMatch(rows.at(-2).receipt.args.text, /my policy/);
  assert.throws(() => next.answer("a", { ...delegate, step: rows.at(-1).step }), Conflict);
  const fork = next.pack("a", wait.step);
  for (const id of ["unsupported", "split", "invalid"]) {
    next.restore(id, fork);
    assert.deepEqual(next.inspect(id).rows.at(-1), wait);
    next.answer(id, { ...delegate, text: "" });
    await next.run(id);
    assert.equal(requests.at(-1).context, "original");
    const human = next.inspect(id).rows.at(-1);
    assert.equal(human.state, "choice");
    assert.equal(human.choice.canAskJev, false);
    assert.throws(() => next.answer(id, { ...delegate, attempt: human.attempt }), Conflict);
    next.answer(id, { ...human, action: "choose", index: 0 });
    await next.run(id);
    assert.equal(next.inspect(id).rows.at(-2).receipt.args.text, '(42 "A")');
  }
  next.restore("late", fork);
  next.answer("late", delegate);
  const work = next.run("late");
  next.answer("late", { ...next.inspect("late").rows.at(-1), action: "cancel" });
  pending.resolve(result(1, 1));
  await work;
  assert.equal(next.inspect("late").rows.at(-1).state, "cancelled");
  next.close();
});

test("an interrupted Jev call returns the suspended program to a human without retrying", async t => {
  const dir = directory(t);
  crash(dir, `
    const d = desk(dir, () => call('code', { source: '(choose "Which?" "A" "B")' }), die);
    await d.start('a', 'goal', true);
    await d.run('a');
    d.answer('a', { step: 2, attempt: 0, action: 'jev', text: '' });
    await d.run('a');
  `);
  const d = desk(dir, () => call("finish", { text: "Checked" }), null);
  assert.deepEqual(d.recover(), []);
  const wait = d.inspect("a").rows.at(-1);
  assert.equal(wait.state, "choice");
  assert.equal(wait.attempt, 1);
  d.restore("fork", d.pack("a", wait.step));
  assert.throws(() => d.answer("fork", { ...wait, attempt: 0, action: "jev", text: "" }), Conflict);
  d.answer("a", { ...wait, action: "choose", index: 1 });
  await d.run("a");
  assert.equal(d.inspect("a").rows[2].receipt.text, '"B"');
  d.close();
});
