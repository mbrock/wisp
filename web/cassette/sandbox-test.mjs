import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { test } from "node:test";
import { Wisp, WASD } from "../wisp.js";
import WASI from "../wasi.js";
import { open } from "./worker-test-helper.mjs";

const read = name => readFileSync(new URL(name, import.meta.url));
const boot = read("../../core/boot.core");

test("sandbox has no host imports and cannot grow past 128 MiB", () => {
  const module = new WebAssembly.Module(read("../../core/zig-out/bin/sandbox.wasm"));
  assert.deepEqual(WebAssembly.Module.imports(module), []);
  const { memory } = new WebAssembly.Instance(module).exports;
  memory.grow(2048 - memory.buffer.byteLength / 65536);
  assert.throws(() => memory.grow(1), RangeError);
});

test("a browser tape keeps its web jet numbers, never its browser authority", async t => {
  const wasi = new WASI(), dom = new WASD();
  const { instance } = await WebAssembly.instantiate(read("../pages/dist/wisp.wasm"), {
    wasi_snapshot_preview1: wasi.exports(), dom: dom.exports(),
  });
  wasi.setMemory(instance.exports.memory);
  const ctx = new Wisp(instance);
  dom.setWisp(ctx);
  const tape = ctx.snapshot();
  ctx.close();
  const vm = await open(t, tape);
  assert.equal(vm.entry, false);
  for (const form of ['(load "secrets")', '(write-error "private")',
    '(read-line)', '(save)', '(js-global-this)', '(idom-text! "hello")']) {
    const result = await vm.eval(form);
    assert.ok(result.condition, form);
    assert.match(result.text, /AccessDenied/, form);
  }
  const output = await vm.eval('(do (write "hello") 21)');
  assert.equal(output.stdout, "hello");
  assert.equal(output.text, "21");
  assert.equal((await vm.eval("(eq? (fresh-symbol!) (fresh-symbol!))")).text, "NIL");
  assert.equal((await vm.eval("(do (gc) (+ 19 23))")).text, "42");
  assert.match((await vm.eval("(js-global-this)")).text, /AccessDenied/);
});

test("only Play grants choices, and each answer resumes one suspended call", async t => {
  const vm = await open(t, boot);
  const code = read("signal.wisp").toString();
  assert.equal((await vm.eval(code)).entry, true);
  assert.equal((await vm.eval("(cassette-main)")).condition, true);
  assert.equal((await vm.eval(`(vector "Question" "<button>")`)).text, `#<"Question" "<button>">`);
  for (const [band, reply, expected] of [[1, 2, /boat/], [2, 1, /twenty years/]]) {
    assert.deepEqual((await vm.run({ kind: "play" })).choices, ["The harbor", "The moon"]);
    assert.deepEqual((await vm.run({ kind: "answer", index: band })).choices, ["Answer", "Keep listening"]);
    assert.match((await vm.run({ kind: "answer", index: reply })).text, expected);
  }
  assert.equal((await vm.eval("*calls*")).text, "3");
  assert.equal((await open(t, boot)).entry, false);
  await assert.rejects(vm.run({ kind: "answer", index: 1 }), /stopped/);
});

test("bound input, cyclic output and the number of buttons", async t => {
  const vm = await open(t, boot);
  assert.match((await vm.eval("λ".repeat(2049))).issue, /4 KiB/);
  assert.match((await vm.eval("1 2")).issue, /one complete/);
  assert.match((await vm.eval("(let ((x (list 1))) (do (set-tail! x x) x))")).issue, /8 KiB/);
  await vm.eval('(defun cassette-main () (send! :choose (vector "?" "1" "2" "3" "4" "5")))');
  assert.match((await vm.run({ kind: "play" })).issue, /Invalid choice/);
  assert.equal((await vm.eval("(+ 1 1)")).text, "2");
});

test("doubling a string runs out of guest memory without taking the host down", async t => {
  const vm = await open(t, boot);
  const result = await vm.eval('(do (defun grow (s) (grow (string-append s s))) (grow "abcdefg"))');
  assert.equal(result.condition, true);
  assert.match(result.text, /OutOfMemory/);
  assert.equal((await vm.eval("(+ 20 22)")).text, "42");
});

test("bad heaps, runaway evaluation and manual stop leave the original usable", async t => {
  const bad = Buffer.from(boot);
  bad.writeUInt32LE(0xffffffff, 36); // invalid current package, intact layout
  await assert.rejects(open(t, bad), /stopped/);
  const loop = "(do (defun spin () (spin)) (spin))";
  const vm = await open(t, boot);
  await assert.rejects(vm.eval(loop), /3 seconds/);
  const copy = await open(t, boot);
  const pending = copy.eval(loop);
  copy.stop();
  await assert.rejects(pending, /stopped/);
  assert.equal((await (await open(t, boot)).eval("(+ 20 22)")).text, "42");
});
