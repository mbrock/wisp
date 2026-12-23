import { Worker } from "node:worker_threads";
import { readRows, samples, searchRows } from "./library.mjs";

function dispatch(fields) {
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

export function chosen(wait, index) {
  const { image, remaining, priorReads, calls, choices, options } = wait;
  const input = encode([[0, index, options[index]]]).toString("base64");
  const policy = wait.policy?.image ? wait.policy : undefined;
  return { image, input, remaining, priorReads: priorReads + calls.length, choices: choices + 1, policy };
}

// The handler never shares a VM with the program. Supply labels as literal
// data, even when they contain reader syntax. Only the desk selects this mode.
export async function runPolicy({ question, options, policy }, signal) {
  const rows = encode(options.map((label, i) => [i, question, label]));
  const saved = policy.image && { image: policy.image, input: rows.toString("base64") };
  const program = `(%serve-decisions\n${policy.source}\n(send! :library (vector "policy" "start")))`;
  const result = await runCode(program, signal, { saved, decision: { rows: saved ? null : rows, options: options.map(String) } });
  if (!result.image) return { error: result.failed ? result.text : "Expected a decision handler." };
  return result;
}

export async function runCode(source, signal, { saved, commit, canChoose = false, decision } = {}) {
  const { calls = [], priorReads = 0, choices = 0, remaining = 3000 } = saved ?? {};
  const failure = error => ({ action: "result", failed: true, text: `Wisp error: ${error}`, calls });
  if (!saved && Buffer.byteLength(source) > 4000) return failure("Use at most 4000 bytes of source.");
  signal?.throwIfAborted();
  const workerData = saved ? { image: saved.image, input: saved.input } : { source };
  const deadline = performance.now() + remaining;
  const worker = new Worker(new URL("code-worker.mjs", import.meta.url), { workerData, env: {}, execArgv: [] });
  const { promise, resolve, reject } = Promise.withResolvers();
  const abort = () => resolve(failure("Stopped."));
  const timeout = () => resolve(failure("Program exceeded 3 seconds."));
  const timer = setTimeout(timeout, remaining);
  signal?.addEventListener("abort", abort, { once: true });
  worker.once("error", () => resolve(failure("Sandbox stopped. Check recursion and memory use.")));
  worker.once("exit", () => resolve(failure("Sandbox exited without a result.")));
  worker.on("message", ({ request, value, error, image, locals }) => {
    if (signal?.aborted) return abort();
    const left = deadline - performance.now();
    if (left <= 0) return timeout();
    if (!request) {
      resolve(error !== undefined ? failure(error) : { action: "result", text: value, calls });
      return;
    }
    if (request.some(s => !s.trim() || Buffer.byteLength(s) > 512)) return resolve(failure("Invalid argument."));
    if (decision) {
      const [op, action, label] = request;
      if (op !== "policy") return resolve(failure("Handlers can only return an option or nil."));
      if (decision.rows) {
        if (action !== "start" || request.length !== 2) return resolve(failure("Expected a decision handler."));
        worker.postMessage(decision.rows);
        decision.rows = null;
        return;
      }
      if (action === "pass" && request.length === 2) return resolve({ image });
      const index = decision.options.indexOf(label);
      if (action === "pick" && request.length === 3 && index >= 0) return resolve({ image, index });
      return resolve(failure("Return an exact option or nil."));
    }
    const checkpoint = { image, remaining: left, calls, priorReads, choices, policy: saved?.policy };
    if (request[0] === "choose") {
      const [, question, ...options] = request;
      if (!canChoose || choices >= 4) return resolve(failure("No more human choices available."));
      if (options.length < 2 || options.length > 3 || new Set(options).size !== options.length ||
          options.some(s => Buffer.byteLength(s) > 64)) return resolve(failure("Give 2 or 3 distinct short choices."));
      return resolve({ ...checkpoint, question, options, locals });
    }
    if (priorReads + calls.length >= 32) return resolve(failure("Limit of 32 reads per program."));
    let bytes;
    try {
      const rows = dispatch(request);
      bytes = encode(rows);
      calls.push({ request, rows: rows.length, bytes: bytes.length });
    } catch (err) {
      return resolve(failure(err.message));
    }
    // Publish the continuation and the exact reply together, before delivery.
    // Storage failure must pause the desk, not turn into a guest result.
    try {
      commit?.({ ...checkpoint, input: bytes.toString("base64") });
      worker.postMessage(bytes);
    } catch (err) {
      reject(err);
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
