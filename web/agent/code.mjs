import { Worker } from "node:worker_threads";
import { readRows, samples, searchRows } from "./library.mjs";

function dispatch(fields) {
  if (fields.some(s => !s.trim() || Buffer.byteLength(s) > 512)) throw Error("Invalid argument.");
  const [op, a, b] = fields;
  if (op === "search" && fields.length === 2) return searchRows(a);
  if (op === "lines" && fields.length === 3 && /^\d+$/.test(b)) return readRows(a, Number(b), 30);
  if (op === "samples" && fields.length === 3) return samples(a, b);
  throw Error("Denied. Use (search query), (lines file start) or (samples job engine).");
}

// Match sandbox.supply: prepend each triple to a Lisp list, without evaluating text.
function encode(rows) {
  const bytes = Buffer.alloc(65536);
  let pos = 0;
  for (const row of rows.toReversed()) {
    for (const field of row) {
      if (typeof field === "string") {
        const length = Buffer.byteLength(field);
        if (pos + 4 + length > bytes.length) throw Error("Tool result exceeds 64 KiB.");
        pos = bytes.writeUInt32LE(0x80000000 + length, pos);
        pos += bytes.write(field, pos);
      } else {
        if (!Number.isInteger(field) || field < 0 || field >= 0x80000000) throw Error("Expected a fixnum.");
        pos = bytes.writeUInt32LE(field, pos);
      }
    }
  }
  return bytes.subarray(0, pos);
}

export async function runCode(source, signal) {
  const calls = [];
  const failure = error => ({ action: "result", failed: true, text: `Wisp error: ${error}`, calls });
  if (Buffer.byteLength(source) > 4000) return failure("Use at most 4000 bytes of source.");
  signal?.throwIfAborted();
  const worker = new Worker(new URL("code-worker.mjs", import.meta.url), { workerData: source, env: {}, execArgv: [] });
  const { promise, resolve } = Promise.withResolvers();
  const abort = () => resolve(failure("Stopped."));
  const timer = setTimeout(() => resolve(failure("Program exceeded 3 seconds.")), 3000);
  signal?.addEventListener("abort", abort, { once: true });
  worker.once("error", () => resolve(failure("Sandbox stopped. Check recursion and memory use.")));
  worker.once("exit", () => resolve(failure("Sandbox exited without a result.")));
  worker.on("message", ({ request, value, error }) => {
    if (!request) {
      resolve(error !== undefined ? failure(error) : { action: "result", text: value, calls });
      return;
    }
    if (calls.length >= 32) return resolve(failure("Limit of 32 reads per program."));
    try {
      const rows = dispatch(request);
      const bytes = encode(rows);
      calls.push({ request, rows: rows.length, bytes: bytes.length });
      worker.postMessage(bytes);
    } catch (err) {
      resolve(failure(err.message));
    }
  });
  try {
    return await promise;
  } finally {
    clearTimeout(timer);
    signal?.removeEventListener("abort", abort);
    await worker.terminate();
  }
}
