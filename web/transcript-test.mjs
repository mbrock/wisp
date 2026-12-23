// node web/transcript-test.mjs [path/to/wisp.wasm]
import assert from "node:assert/strict";
import { readFile } from "node:fs/promises";
import { argv } from "node:process";
import { Wisp, WASD } from "./wisp.js";
import WASI from "./wasi.js";
import { turn } from "./transcript.js";
import { renderer } from "./render.mjs";
import { addition, receipt } from "./essay/examples.mjs";

const path = argv[2] ?? new URL("../core/zig-out/bin/wisp.wasm", import.meta.url);
const wasi = new WASI();
const wasd = new WASD();
const module = await WebAssembly.compile(await readFile(path));
const instance = await WebAssembly.instantiate(module, {
  wasi_snapshot_preview1: wasi.exports(), dom: wasd.exports(),
});
wasi.setMemory(instance.exports.memory);
const ctx = new Wisp(instance);
wasd.setWisp(ctx);
for (const n of [-1073741824, -1, 0, 1073741823]) {
  assert.equal(wasd.convert(n), ctx.read(String(n)) >>> 0);
  assert.equal(wasd.convertFromWisp(wasd.convert(n)), n);
}
for (const n of [-1073741825, 1073741824]) assert.throws(() => wasd.convert(n), RangeError);

// The playground passes a list of forms through the DOM patch callback.
// Its tagged word must not be range-checked as a JavaScript integer.
const draw = ctx.exec(`(defvar *drawn* nil)
  (make-pinned-value (fn (forms) (set! *drawn* (head forms))))`);
wasd.exports().patch(wasd.newExt({ firstChild: null }), draw, ctx.read("(-42)"));
ctx.freePin(draw);
assert.equal(wasd.convertFromWisp(ctx.exec("*drawn*")), -42);

const source = await readFile(new URL("transcript.wisp", import.meta.url), "utf8");
ctx.exec(source);
let records, now = 0;
function send(action, id, value) {
  const [delay, view] = turn({ ctx, wasd }, action, id, value, now);
  if (view) records = view;
  return delay;
}
function settle(...event) {
  let delay = send(...event);
  for (let i = 0; i < 100 && delay === 0; i++) delay = send("tick");
  assert.notEqual(delay, 0);
}
const run = code => settle("run", null, code);
const last = kind => records.findLast(r => r[2] === kind);
const result = () => last("result")[3];

// Multiple forms are data, even when one looks like a command to the editor.
const printer = await renderer(module);
const html = printer.render(`; [ # "\n(:button "<img>&" (:input todo done))
  (error :never-called) [(:section #:local) (:article <tag>)]`);
for (const name of ["BUTTON", "INPUT", "TODO", "DONE", "ERROR", "LOCAL"]) {
  assert.match(html, new RegExp(`data-symbol-name="${name}"`));
}
assert.match(html, /&lt;img&gt;&amp;/);
assert.match(html, /data-symbol-name="&lt;TAG&gt;"/);
assert.doesNotMatch(html, /<(?!\/?span\b)|onclick|wisp-widget/);
assert.match(printer.render(`x) (error :injected) ("<img>")`), /^<pre>.*&lt;img&gt;.*<\/pre>$/);
for (const bad of ["(+ 1", "[", '"unfinished', "#<opaque>"]) {
  assert.match(printer.render(bad), /^<pre>/);
  run(bad);
  assert.equal(last("process")[3], bad);
  assert.match(last("condition")[3], /UNREADABLE-INPUT/);
  assert.match(printer.render(last("condition")[4]), /data-symbol-name="⦿"/);
  settle("source", last("restart")[0], "42");
  assert.equal(result(), "42");
}
assert.match(printer.render(receipt), /data-callee="WISP:LET"/);
printer.close();
settle("clear");

run(`(with-section "Log" (print 9) (read-string "Name"))`);
const name = last("input")[0];
assert.equal(last("text")[1], last("section")[0]);
assert.equal(last("input")[1], last("section")[0]);
run(`(defvar *calls* 0) (set! *calls* (+ 1 *calls*)) (+ 1 (error :first))`);
const first = last("restart")[0];
settle("source", first, "(+ 10 (error :second))");
assert.equal(last("condition")[1], records.find(r => r[0] === first)[1]);
const second = last("restart")[0];
const tape = ctx.snapshot();
for (const [input, answer] of [[31, 42], [1, 12]]) {
  ctx.restore(tape);
  settle("view");
  settle("source", first, "200");
  assert.equal(last("restart")[0], second);
  settle("source", second, String(input));
  assert.equal(result(), String(answer));
  run("*calls*");
  assert.equal(result(), "1");
  assert.equal(last("input")[0], name);
}
settle("input", name, "λ (error :literal)");
assert.equal(result(), '"λ (error :literal)"');
run(`(set! *calls* (+ 1 *calls*)) (if (eq? *calls* 2) (error :retry-me) *calls*)`);
settle("retry", last("restart")[0]);
assert.equal(result(), "3");
settle("clear");
assert.deepEqual(records, []);

run(`(let ((x (vector 41)))
       (eq? x (offer "Which?" (option 17 "Copy" (vector 41)) (option 0 "Original" x))))`);
const decision = last("decision")[0];
assert.deepEqual(last("decision")[4], [[17, "Copy"], [0, "Original"]]);
settle("decide", decision, 1);
assert.equal(last("decision")[0], decision);
settle("decide", decision, 0);
assert.equal(result(), "T");
run(`(restart-choice "Again?" (0 "Yes" (choose "Now?" 1 2)) (1 "No" nil))`);
settle("decide", decision, 0);
assert.equal(last("decision")[3], "Again?");
settle("decide", last("decision")[0], 0);
settle("decide", last("decision")[0], 2);
assert.equal(result(), "2");
settle("clear");

run(`(with-decision-handler (fn (q keys) (when (eq? q :auto) 7))
       (with-section "Outer" (with-section "Inner"
         (list (offer :auto (option 7 "Seven" 7)) (choose "Manual" 1 2)))))`);
assert.equal(last("decision")[3], "Manual");
assert.equal(last("decision")[1], last("section")[0]);
settle("decide", last("decision")[0], 2);
assert.equal(result(), "(7 2)");
settle("clear");

// The preview stops at cycles. Picking it still returns the original object.
run(`(let ((x (list -3)))
       (setf (tail x) x)
       (present x 'ring)
       (eq? x (accept 'ring "Pick a cycle")))`);
assert.equal(last("value")[3], "(-3 . #<cycle>)");
settle("pick", last("accept")[0], last("value")[0]);
assert.equal(result(), "T");
settle("clear");

run(`(let ((x (read-line))) (wait-for-button x) (read))`);
settle("input", last("input")[0], "Save");
assert.equal(last("button")[3], "Save");
settle("click", last("button")[0]);
settle("input", last("input")[0], "(+ 2 3)");
assert.equal(result(), "(+ 2 3)");

run(receipt);
const pick = last("accept")[0];
run("(vector 41)");
settle("pick", pick, last("result")[0]);
assert.equal(last("accept")[0], pick);
ctx.snapshot();
settle("pick", pick, last("value")[0]);
assert.equal(result(), "T");
run("41");
const fortyOne = last("result")[0];
run(addition);
settle("pick", last("accept")[0], fortyOne);
assert.equal(result(), "42");
run(`(accept 'integer "Number")`);
const number = last("accept")[0];
settle("source", number, '"41"');
assert.notEqual(last("accept")[0], number);
settle("source", last("accept")[0], "(+ 40 2)");
assert.equal(result(), "42");

run(`(spawn-view! "Clock" (fn () (live! "n" 1) (pause-ms 100) (live! "n" 2)))
     (wait-for-button "Next")`);
const parent = last("button")[1];
const slot = last("live")[0];
settle("click", last("button")[0]);
settle("clear");
assert.equal(records[0][0], parent);
now = 99;
settle("tick");
assert.equal(last("live")[4], "1");
now = 100;
settle("tick");
assert.equal(last("live")[0], slot);
assert.equal(last("live")[4], "2");
settle("clear");
assert.deepEqual(records, []);

run(`(spawn-view! "Child" (fn () (read-string "Child"))) (wait-for-button "Parent")`);
const stale = last("input")[0];
settle("stop", records[0][0]);
settle("input", stale, "too late");
assert.equal(last("result"), undefined);
assert.equal(last("input"), undefined);
assert.equal(last("button"), undefined);
assert.equal(send("run", null, "(loop (fn () 0))"), 0);
const busy = last("process")[0];
send("run", null, "(+ 6 7)");
assert.equal(result(), "13");
settle("stop", busy);
settle("clear");
assert.deepEqual(records, []);
assert.equal(ctx.api.wisp_heap_pin_count(ctx.heap), 0);
ctx.close();
console.log("Transcript OK");
