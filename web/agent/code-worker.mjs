// Each worker runs until a human wait or return. Only the parent has tools.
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
    const request = text.split("\0");
    let locals;
    if (request[0] === "choose") {
      const n = vm.locals() >>> 0;
      if (n > 8192) throw Error("Invalid locals");
      locals = new TextDecoder().decode(new Uint8Array(vm.memory.buffer, vm.result(), n));
    }
    const ptr = vm.checkpoint(), length = vm.length() >>> 0;
    if (!ptr || length > 2 << 20) return parentPort.postMessage({ error: "Cannot save program within 2 MiB." });
    const image = Buffer.from(vm.memory.buffer, ptr, length).toString("base64");
    parentPort.once("message", rows => report(vm.supply(copy(rows), rows.length)));
    parentPort.postMessage({ request, image, locals });
  } else if (status === 0) parentPort.postMessage({ value: text });
  else if (status === 1) parentPort.postMessage({ error: text });
  else throw Error("Invalid sandbox status");
}

if (workerData.image) {
  const image = Buffer.from(workerData.image, "base64"), input = Buffer.from(workerData.input, "base64");
  if (!vm.restore(copy(image), image.length)) throw Error("Could not restore program");
  report(vm.supply(copy(input), input.length));
} else {
  const boot = read("../../core/boot.core");
  if (!vm.restore(copy(boot), boot.length) || evaluate(vm.run_form, read("code.wisp")) !== 0)
    throw Error("Could not load Code Mode");
  // Delay expansion until earlier top-level definitions have run.
  report(evaluate(vm.run_code, Buffer.from(`(with-library (fn () (eval '(do\n${workerData.source}\n))))`)));
}
