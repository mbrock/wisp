// The only executable is bundled at build time. Even a completely corrupt
// guest can only return a status, bounded text and a fixed-size image.
import binary from "../../core/zig-out/bin/sandbox.wasm";

const module = new WebAssembly.Module(binary);
if (WebAssembly.Module.imports(module).length) throw Error("Unexpected sandbox imports");
let vm, waiting = 0;

function turn({ kind, tape, form, index }) {
  if (!vm) {
    if (kind !== "open" || !(tape instanceof Uint8Array) || tape.length > 32 << 20) throw Error();
    vm = new WebAssembly.Instance(module, {}).exports;
    const ptr = vm.allocate(tape.length);
    if (!ptr) throw Error();
    new Uint8Array(vm.memory.buffer, ptr, tape.length).set(tape);
    if (!vm.restore(ptr, tape.length)) throw Error();
    return { entry: !!vm.has_entry() };
  }

  let status;
  if (waiting) {
    if (kind !== "answer" || !Number.isInteger(index) || index < 1 || index > waiting) throw Error();
    waiting = 0;
    status = vm.answer(index);
  } else if (kind === "play") {
    status = vm.play();
  } else if (kind === "eval") {
    const bytes = new TextEncoder().encode(form);
    if (bytes.length > 4096) return { issue: "Use at most 4 KiB of source." };
    new Uint8Array(vm.memory.buffer, vm.source(), bytes.length).set(bytes);
    status = vm.run_form(bytes.length);
  } else throw Error();

  if (status === 3) return { issue: kind === "eval" ? "Enter one complete Wisp form." : "Invalid choice or drawing request." };
  if (status === 4) return { issue: "Result exceeds 8 KiB. Try a smaller expression." };
  const length = vm.length() >>> 0, prefix = vm.written() >>> 0;
  if (length > 8192 || prefix > length) throw Error();
  const bytes = new Uint8Array(vm.memory.buffer, vm.result(), length);
  const stdout = new TextDecoder().decode(bytes.subarray(0, prefix));
  const text = new TextDecoder().decode(bytes.subarray(prefix));
  if ((status === 2 || status === 6) && kind !== "eval") {
    const [question, ...choices] = text.split("\0");
    if (!question.trim() || question.length > 512 || !choices.length || choices.length > 4 ||
        choices.some(s => !s.trim() || s.length > 64)) throw Error();
    waiting = choices.length;
    if (status === 6) {
      // Copy only the screen, never a view backed by the entire guest heap.
      const pixels = new Uint8ClampedArray(vm.memory.buffer, vm.frame(), 160 * 128 * 4).slice();
      return { stdout, question, choices, pixels };
    }
    return { stdout, question, choices };
  }
  if (status !== 0 && status !== 1) throw Error();
  return { stdout, text, condition: status === 1, entry: !!vm.has_entry() };
}

self.onmessage = ({ data }) => {
  try { postMessage(turn(data)); }
  catch { postMessage({ failed: true }); }
};
