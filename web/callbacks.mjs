// deno run --allow-read web/callbacks.mjs [path/to/wisp.wasm]
import assert from "node:assert/strict";
import { Wisp, WASD, promiseHooks } from "./wisp.js";
import WASI from "./wasi.js";

globalThis.NodeList = class {};
globalThis.HTMLCollection = class {};
globalThis.wisp = { ...promiseHooks };
const dom = new WASD();
const wasi = new WASI();
const path = Deno.args[0] ?? new URL("../core/zig-out/bin/wisp.wasm", import.meta.url);
const { instance } = await WebAssembly.instantiate(await Deno.readFile(path), {
  wasi_snapshot_preview1: wasi.exports(),
  dom: dom.exports(),
});
wasi.setMemory(instance.exports.memory);
const ctx = new Wisp(instance);
dom.setWisp(ctx);
const { api, heap } = ctx;
const pins = () => api.wisp_heap_pin_count(heap);
const collect = () => assert.equal(api.wisp_heap_tidy(heap) >>> 0, ctx.sys.nil);
function run(source) {
  const word = api.wisp_eval(heap, ctx.read(`(do ${source})`), 0) >>> 0;
  assert.notEqual(word, ctx.sys.zap);
  return dom.convertFromWisp(word);
}

run(await Deno.readTextFile(new URL("js.wisp", import.meta.url)) + "\nnil");
const listener = run("(callback (x) (+ x 1))");
const baseline = pins();
assert.equal(listener(10), 11);

// Reentry can detach Wasm views. Raw words and converted arrays must survive.
assert.deepEqual(ctx.getVector(-1, 0), []);
const words = ctx.loadVector(ctx.newv32([ctx.sys.nil, ctx.sys.t]));
globalThis.wisp.reenter = (n, data) => {
  api.memory.grow(0);
  return [listener(n), data];
};
assert.deepEqual(run(`(js-call-function (js-get *wisp* "reenter") 41
                      (vector "café 🫖" (vector) nil t))`),
                 [42, ["café 🫖", [], null, true]]);
assert.deepEqual(words, [ctx.sys.nil, ctx.sys.t]);

const a = Promise.withResolvers();
const b = Promise.withResolvers();
Object.assign(globalThis.wisp, { a: a.promise, b: b.promise });
const first = run('(async (fn () (+ 2 (await (js-get *wisp* "a")))))');
const second = run(`(js-catch (js-then (js-get *wisp* "b") (fn (x) 0))
                             (fn (e) e))`);
assert.equal(pins(), baseline + 4);
collect();
b.reject("café 🫖");
assert.equal(await second, "café 🫖");
assert.equal(pins(), baseline + 2);
collect();
a.resolve(40);
assert.equal(await first, 42);
assert.equal(pins(), baseline);

// A rejection returned by the success callback still reaches the catch.
assert.equal(await run(`(js-catch (js-then (js-get *wisp* "a")
                                          (fn (x) (js-get *wisp* "b")))
                                  (fn (e) 17))`), 17);
globalThis.wisp.fail = () => { throw new Error("host failure"); };
await assert.rejects(run(`(js-then (js-get *wisp* "a")
                                   (fn (x) (js-call *wisp* "fail")))`), /host failure/);
assert.equal(pins(), baseline);
assert.equal(api.wisp_heap_root_count(heap), 0);
collect();
globalThis.wisp.thenable = { then(resolve) { resolve(7); resolve(8); } };
assert.equal(await run(`(async (fn () (do (sleep 0)
  (+ (await (js-get *wisp* "thenable")) (await (js-get *wisp* "a"))))))`), 47);
assert.equal(run("(js-catch (js-then 9 (fn (x) (+ x 1))) (fn (e) 0))"), 10);
collect();
assert.equal(pins(), baseline);

for (const opened of [true, false]) {
  const socket = globalThis.wisp.socket = {};
  run(`(install-socket-handlers! (js-get *wisp* "socket")
          (fn (e) 1) (fn (x) (+ x 2)) (fn (e) 3)) nil`);
  assert.equal(pins(), baseline + 3);
  collect();
  if (opened) {
    assert.equal(socket.onopen(), 1);
    assert.equal(socket.onmessage(1), 3);
    assert.equal(socket.onmessage(2), 4);
  }
  assert.equal(socket.onclose(), 3);
  assert.deepEqual(socket, { onopen: null, onmessage: null, onclose: null });
  assert.equal(pins(), baseline);
}
assert.equal(listener(20), 21);
listener.release();
assert.equal(pins(), baseline - 1);
api.wisp_heap_deinit(heap);
