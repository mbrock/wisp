// Run with node after zig build. Exercise the real JS handle release import.
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { WASI } from 'node:wasi';

const wasi = new WASI({ version: 'preview1' });
const module = new WebAssembly.Module(readFileSync(process.argv[2] ?? new URL('zig-out/bin/wisp.wasm', import.meta.url)));
const released = [];
let next = 1;
const dom = new Proxy({
    globalThis: () => globalThisImport(),
    release: id => released.push(id),
}, { get: (obj, key) => obj[key] ?? (() => assert.fail(key)) });
const instance = new WebAssembly.Instance(module, { ...wasi.getImportObject(), dom });
wasi.start(instance);
const api = instance.exports;
const heap = api.wisp_heap_init();
assert.ok(heap);
let globalThisImport = () => api.wisp_heap_new_ext(heap, next++);
const nil = evaluate('nil');

function evaluate(source) {
    const bytes = Buffer.from(source + '\0');
    const ptr = api.wisp_alloc(heap, bytes.length);
    new Uint8Array(api.memory.buffer, ptr, bytes.length).set(bytes);
    const form = api.wisp_read(heap, ptr);
    api.wisp_free_n(heap, ptr, bytes.length);
    return api.wisp_eval(heap, form, 0);
}

function fillNursery() {
    for (let i = 0; i < 131072; i++) api.wisp_cons(heap, i, i);
}

function collectYoung(era, expected) {
    fillNursery();
    assert.equal(evaluate('17'), 17);
    assert.equal(api.wisp_heap_era(heap), era);
    assert.deepEqual(released, expected);
}

evaluate("(set-symbol-value! '*old* (js-global-this))");
evaluate("(set-symbol-value! '*young* nil)");
api.wisp_heap_tidy(heap);
assert.deepEqual(released, []);
assert.equal(api.wisp_heap_get_ext_idx(heap, evaluate('*old*')), 1);
const era = api.wisp_heap_era(heap);
evaluate('(js-global-this)');
evaluate('(set! *young* (js-global-this))');
collectYoung(era, [2]);
assert.equal(api.wisp_heap_get_ext_idx(heap, evaluate('*young*')), 3);
evaluate('(set! *old* nil)');
evaluate('(js-global-this)');
collectYoung(era, [2, 4]);
api.wisp_heap_tidy(heap);
assert.equal(api.wisp_heap_era(heap), era ^ 1);
assert.deepEqual(released, [2, 4, 1]);
assert.equal(api.wisp_heap_get_ext_idx(heap, evaluate('*young*')), 3);
evaluate('(set! *young* nil)');
api.wisp_heap_tidy(heap);
assert.deepEqual(released, [2, 4, 1, 3]);

// A top-level event may collect. A synchronous callback inside a JS import
// must leave the outer run alone until the import returns.
const pin = evaluate('(make-pinned-value (fn (x) (+ x 1)))');
const call = () => api.wisp_call(heap, pin, api.wisp_cons(heap, 10, nil));
fillNursery();
assert.equal(call(), 11);
assert.ok(api.wisp_heap_bytesize(heap) < 1024 * 1024);
globalThisImport = () => {
    fillNursery();
    assert.equal(call(), 11);
    assert.ok(api.wisp_heap_bytesize(heap) > 1024 * 1024);
    const zap = new DataView(api.memory.buffer).getInt32(api.wisp_sys_zap.value, true);
    assert.equal(api.wisp_heap_tidy(heap), zap);
    return 32;
};
assert.equal(evaluate('(let ((x (list 10))) (+ (js-global-this) (head x)))'), 42);
assert.ok(api.wisp_heap_bytesize(heap) < 1024 * 1024);
api.wisp_heap_free_pin(heap, pin);

// A host import can edit a warmed callee and call its caller recursively.
evaluate("(set-symbol-function! 'leaf (fn () 7))");
evaluate("(set-symbol-function! 'read-leaf (fn () (+ 1 (leaf))))");
assert.equal(evaluate('(read-leaf)'), 8);
globalThisImport = () => {
    evaluate("(set-code! #'leaf 42)");
    return evaluate('(read-leaf)');
};
assert.equal(evaluate('(+ (read-leaf) (+ (js-global-this) (read-leaf)))'), 94);

// Keep the actor parked on its next receive. A retained singleton DO
// frame in its loop used to keep an extra reply alive on every turn.
evaluate("(set-symbol-value! '*deck* (make-deck 256))");
evaluate("(set-symbol-value! '*actor* (spawn-actor! *deck* 1 (fn (x) (+ 1 x))))");
evaluate(`(set-symbol-function! 'requests
    (fn (n) (if (< n 1) 42
      (do (assert (eq? (+ n 1) (ask! *actor* n))) (requests (- n 1))))))`);
function afterRequests(n) {
    assert.equal(evaluate(`(let ((client (spawn! *deck* (fn () (requests ${n})))))
        (assert (eq? :blocked (pump! *deck* 0 50000)))
        (engine-value client))`), 42);
    api.wisp_heap_tidy(heap);
    return api.wisp_heap_bytesize(heap);
}
const parked = afterRequests(8);
assert.equal(afterRequests(256), parked);
api.wisp_heap_deinit(heap);
