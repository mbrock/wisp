// One worker, one import-free VM, one program. Only the parent has tools.
import { readFileSync } from "node:fs";
import { parentPort, workerData } from "node:worker_threads";

const read = name => readFileSync(new URL(name, import.meta.url));
const module = new WebAssembly.Module(read("../../core/zig-out/bin/sandbox.wasm"));
if (WebAssembly.Module.imports(module).length) throw Error("Unexpected sandbox imports");
const vm = new WebAssembly.Instance(module).exports;

function copy(bytes) {
  const ptr = vm.allocate(bytes.length);
  if (!ptr) throw Error("Allocation failed");
  // Zig's zero-length sentinel isn't an address in linear memory.
  if (bytes.length) new Uint8Array(vm.memory.buffer, ptr, bytes.length).set(bytes);
  return ptr;
}

function evaluate(fn, bytes) {
  if (bytes.length > 4096) throw Error("Form too large");
  new Uint8Array(vm.memory.buffer, vm.source(), bytes.length).set(bytes);
  return fn(bytes.length);
}

function report(status) {
  const issue = { 3: "Check parentheses, string escapes and tool arguments.",
    4: "Result exceeds 8 KiB. Return fewer rows.", 5: "Evaluation failed or reached a memory limit." }[status];
  if (issue) return parentPort.postMessage({ error: issue });
  const size = vm.length() >>> 0, prefix = vm.written() >>> 0;
  if (size > 8192 || prefix > size) throw Error("Invalid output");
  // Discard stdout, including DEFUN announcements. It cannot issue tool calls.
  const bytes = new Uint8Array(vm.memory.buffer, vm.result() + prefix, size - prefix);
  const text = new TextDecoder("utf-8", { fatal: true }).decode(bytes);
  if (status === 7) {
    parentPort.once("message", rows => report(vm.supply(copy(rows), rows.length)));
    parentPort.postMessage({ request: text.split("\0") });
  } else if (status === 0) parentPort.postMessage({ value: text });
  else if (status === 1) parentPort.postMessage({ error: text });
  else throw Error("Invalid sandbox status");
}

const boot = read("../../core/boot.core");
if (!vm.restore(copy(boot), boot.length) || evaluate(vm.run_form, read("code.wisp")) !== 0)
  throw Error("Could not load Code Mode");
report(evaluate(vm.run_code, Buffer.from(`(with-library (fn ()\n${workerData}\n))`)));
