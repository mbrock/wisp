import { mkdirSync, readFileSync } from "node:fs";
import { join } from "node:path";
import { DatabaseSync } from "node:sqlite";
import { gzipSync, gunzipSync } from "node:zlib";
import { drive } from "../drive.mjs";
import { decision, inference, respond } from "./research.mjs";
import { lookup } from "./library.mjs";
import { chosen, runCode, runPolicy } from "./code.mjs";
import { askJev, judgment } from "./jev.mjs";

const program = readFileSync(new URL("agent.wisp", import.meta.url), "utf8");
const boot = codeMode => `(do (set-symbol-function! 'print (fn (x &optional stream) x))\n${program}\n(open-desk ${codeMode ? "t" : "nil"}))`;
const operations = ["done", "model", "search", "read", "ask", "review", "save", "code", "model"];
const waits = ["ask", "review", "choice"];
export class Conflict extends Error {}

export function desk(directory, model = respond, judge = process.env.TYPESAFE_API_KEY ? askJev : null) {
  mkdirSync(directory, { recursive: true, mode: 0o700 });
  const db = new DatabaseSync(join(directory, "desk.sqlite"));
  // A single owner may declare a previous model attempt orphaned. SQLite
  // releases this lock on process death, even on SIGKILL.
  db.exec(`
    PRAGMA locking_mode = EXCLUSIVE;
    PRAGMA synchronous = FULL;
    CREATE TABLE IF NOT EXISTS turns (
      job TEXT, step INTEGER, goal TEXT, kind TEXT, ref INTEGER, state TEXT,
      attempt INTEGER DEFAULT 0, view TEXT, tape BLOB, pid INTEGER,
      request TEXT, receipt TEXT, PRIMARY KEY(job, step)
    );
    UPDATE turns SET state='uncertain' WHERE state='calling';
    UPDATE turns SET state='choice' WHERE state='judging';
  `);
  const head = db.prepare("SELECT * FROM turns WHERE job=? ORDER BY step DESC LIMIT 1");
  function facts(job) {
    return new Map(db.prepare("SELECT step, receipt FROM turns WHERE job=? AND receipt IS NOT NULL ORDER BY step")
      .all(job).map(row => [row.step, JSON.parse(row.receipt)]));
  }

  async function checkpoint(job, goal, previous, codeMode) {
    // The only interpolated values are validated action names and integers.
    const form = previous ? `(resume-desk :${JSON.parse(previous.receipt).action} ${previous.step})` : boot(codeMode);
    await drive(directory, previous?.tape, async turn => {
      const { view, tape, pid } = await turn(form);
      const [code, ref] = view, kind = operations[code];
      if (!kind) throw new Error("Unknown agent operation");
      const state = ["done", "ask", "review"].includes(kind) ? kind : "ready";
      const request = kind === "model" ? JSON.stringify(inference(goal, view, facts(job))) : null;
      const { changes } = db.prepare(`INSERT INTO turns(job, step, goal, kind, ref, state, view, tape, pid, request)
        VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?) ON CONFLICT DO NOTHING`)
        .run(job, (previous?.step ?? 0) + 1, goal, kind, ref, state, JSON.stringify(view), tape, pid, request);
      if (!changes) throw new Conflict();
    });
  }

  function transition(row, state, receipt = null, guest = null) {
    const bump = ["calling", "judging", "handling"].includes(state) || state === row.state;
    const { changes } = db.prepare(`UPDATE turns SET state=?, receipt=?, attempt=attempt+?,
      request=CASE WHEN kind='code' THEN NULL ELSE coalesce(?, request) END
      WHERE job=? AND step=? AND state=? AND attempt=? AND receipt IS NULL`)
      .run(state, receipt && JSON.stringify(receipt), Number(bump), guest && JSON.stringify(guest), row.job, row.step, row.state, row.attempt);
    if (!changes) throw new Conflict();
  }

  function choose(row, guest, index, by) {
    if (!Number.isInteger(index) || index < 0 || index >= guest.options.length) throw new Conflict();
    transition(row, "received", { action: "choose", index, text: guest.options[index], by }, guest);
  }

  async function step(job, signal = new AbortController().signal) {
    const row = head.get(job);
    if (row.state === "handling") {
      const guest = JSON.parse(row.request);
      const { image, index, error } = await runPolicy(guest, signal);
      if (signal.aborted) return false;
      // Commit the new handler closure together with its answer. Until
      // then we can safely rerun the isolated, I/O-free handler.
      guest.policy = { source: guest.policy.source, image, error };
      if (index === undefined) transition(row, "choice", null, guest);
      else choose(row, guest, index, "wisp");
    } else if (row.state === "judging") {
      const guest = JSON.parse(row.request);
      const { question, options, jev } = guest;
      const start = performance.now();
      try {
        const result = await judge({ context: jev.guidance || row.goal, question, options }, signal);
        Object.assign(jev, judgment(result, options), { ms: Math.round(performance.now() - start) });
      } catch {
        // The provider may already have charged. Leave the same wait to
        // the person, as on a restart, without issuing a second request.
        if (!signal.aborted) transition(row, "choice");
        return false;
      }
      if (signal.aborted) return false;
      if (jev.accepted) choose(row, guest, jev.index, "jev");
      else transition(row, "choice", null, guest);
    } else if (row.state === "received" && row.kind === "choice") {
      // The native desk is still waiting on the original code call. Only
      // its guest advances, with a fresh step number for the next wait.
      const saved = chosen(JSON.parse(row.request), JSON.parse(row.receipt).index);
      db.prepare(`INSERT INTO turns(job, step, goal, kind, ref, state, view, tape, pid, request)
        VALUES (?, ?, ?, 'code', ?, 'ready', ?, ?, ?, ?)`).run(job, row.step + 1,
          row.goal, row.ref, row.view, row.tape, row.pid, JSON.stringify(saved));
    } else if (row.state === "received") {
      await checkpoint(job, row.goal, row);
    } else if (row.state !== "ready") {
      return false;
    } else if (row.kind === "model") {
      const request = JSON.parse(row.request);
      transition(row, "calling");
      const attempt = head.get(job);
      let receipt;
      try {
        receipt = decision(request, await model(request, signal));
      } catch (error) {
        if (signal.aborted) return false;
        console.warn("Model call interrupted:", error.message.match(/^Provider HTTP \d+$/)?.[0] ?? error.name);
        transition(attempt, "uncertain");
        return false;
      }
      if (signal.aborted) return false;
      transition(attempt, "received", receipt);
    } else {
      const receipts = facts(job), call = receipts.get(row.ref);
      if (row.kind === "save") {
        // This immutable receipt IS the local note. No second file write to reconcile.
        const review = db.prepare("SELECT kind, ref FROM turns WHERE job=? AND step=?").get(job, row.step - 1);
        if (review.kind !== "review" || review.ref !== row.ref ||
            receipts.get(row.step - 1).action !== "approve" || call.action !== "finish")
          throw new Error("Missing approval");
        transition(row, "received", { action: "saved", text: call.args.text });
      } else if (row.kind === "code" && call.action === "code") {
        // Keep only the most recent read checkpoint. A choice, unlike an
        // automatic read, remains an immutable fork point in the journal.
        const commit = saved => {
          const waiting = !!saved.options;
          const state = !waiting ? "ready" : saved.policy ? "handling" : "choice";
          const { changes } = db.prepare(`UPDATE turns SET request=?, kind=?, state=?
            WHERE job=? AND step=? AND kind='code' AND state='ready'`)
            .run(JSON.stringify(saved), waiting ? "choice" : "code", state, job, row.step);
          if (!changes) throw new Conflict();
        };
        const author = db.prepare("SELECT ref FROM turns WHERE job=? AND step=?").get(job, row.ref).ref === 0;
        const result = await runCode(call.args.source, signal, { saved: JSON.parse(row.request), commit, canChoose: author });
        if (signal.aborted) return false;
        if (result.options) commit(result);
        else transition(row, "received", result);
      } else {
        if (row.kind !== call.action || !["search", "read"].includes(row.kind)) throw new Error("Wrong tool");
        transition(row, "received", { action: "result", text: lookup(call) });
      }
    }
    return true;
  }

  const active = new Map();
  function run(job) {
    if (active.has(job)) return active.get(job).done;
    const controller = new AbortController();
    const done = (async () => {
      while (await step(job, controller.signal)) continue;
    })().catch(error => {
      console.error("Could not advance checkpoint:", error.message);
      db.prepare("UPDATE turns SET state='paused' WHERE job=? AND step=(SELECT max(step) FROM turns WHERE job=?) AND state IN ('ready','received')").run(job, job);
    }).finally(() => active.delete(job));
    active.set(job, { controller, done });
    return done;
  }

  function answer(job, { step, attempt, action, text, index }) {
    const row = head.get(job);
    if (!row || row.step !== step || row.attempt !== attempt) throw new Conflict();
    if (action === "cancel" && [...waits, "handling", "judging", "calling", "uncertain", "ready"].includes(row.state) && row.kind !== "save") {
      // An interrupted handler hasn't passed. Don't carry its pre-answer
      // state into a fork as though it had seen this question.
      const guest = row.state === "handling" ? JSON.parse(row.request) : null;
      if (guest) delete guest.policy;
      transition(row, "cancelled", null, guest);
      active.get(job)?.controller.abort();
    } else if (action === "retry" && row.state === "uncertain") {
      transition(row, "ready");
    } else if (action === "resume" && row.state === "paused") {
      db.prepare("UPDATE turns SET state=CASE WHEN receipt IS NULL THEN 'ready' ELSE 'received' END WHERE job=? AND step=?").run(job, step);
    } else if (row.state === "review" && action === "approve") {
      transition(row, "received", { action });
    } else if (row.state === "choice" && action === "handler") {
      if (typeof text !== "string" || !text.trim() || Buffer.byteLength(text) > 3000) throw new Conflict();
      transition(row, "handling", null, { ...JSON.parse(row.request), policy: { source: text.trim() } });
    } else if (row.state === "choice" && action === "detach") {
      const guest = JSON.parse(row.request);
      if (!guest.policy) throw new Conflict();
      delete guest.policy;
      transition(row, "choice", null, guest);
    } else if (row.state === "choice" && action === "jev" && judge) {
      const guest = JSON.parse(row.request);
      if (guest.jev || typeof text !== "string" || text.length > 500) throw new Conflict();
      transition(row, "judging", null, { ...guest, jev: { guidance: text.trim() } });
    } else if (row.state === "choice" && action === "choose") {
      choose(row, JSON.parse(row.request), index, "human");
    } else if ((row.state === "ask" && action === "answer") ||
               (row.state === "review" && action === "revise" && JSON.parse(row.view)[2])) {
      if (typeof text !== "string" || !text.trim() || text.length > 2000) throw new Conflict();
      transition(row, "received", { action, text });
    } else throw new Conflict();
  }

  function inspect(job) {
    const rows = db.prepare(`SELECT step, kind, ref, state, attempt, pid, length(tape) AS bytes, receipt,
      CASE WHEN kind='choice' THEN request END AS guest,
      json_extract(view, '$[2]') AS remaining FROM turns WHERE job=? ORDER BY step`).all(job);
    if (!rows.length) return null;
    const { goal, view } = db.prepare("SELECT goal, view FROM turns WHERE job=? AND step=1").get(job);
    return { goal, codeMode: JSON.parse(view)[0] === 8, rows: rows.map(({ guest, ...row }) => {
      if (guest) {
        const { image, question, options, locals, calls, jev, policy } = JSON.parse(guest);
        row.choice = { question, options, locals, calls, jev, canAskJev: !!judge && !jev,
          bytes: Buffer.byteLength(image, "base64") };
        if (policy) row.choice.policy = { source: policy.source, error: policy.error,
          bytes: policy.image ? Buffer.byteLength(policy.image, "base64") : 0 };
      }
      return { ...row, receipt: JSON.parse(row.receipt) };
    }) };
  }

  // Only human waits can be fork points. Never copy an in-flight call, a
  // pending write or the answer the original received after this point.
  function pack(job, step) {
    const rows = db.prepare(`SELECT step, goal, kind, ref, state, attempt, view, tape, pid, receipt,
      CASE WHEN kind='choice' THEN request END AS guest
      FROM turns WHERE job=? AND step<=? ORDER BY step`).all(job, step);
    const last = rows.at(-1);
    if (last?.step !== step || !waits.includes(last.kind)) throw new Conflict();
    if (last.kind === "choice") {
      const guest = JSON.parse(last.guest);
      // A fork can override an automatic pick. A handler that declined
      // has already advanced to the next question and travels with the wait.
      if (last.state === "handling" || JSON.parse(last.receipt)?.by === "wisp") delete guest.policy;
      delete guest.jev;
      last.guest = JSON.stringify(guest);
      last.attempt = 0;
    }
    last.state = last.kind;
    last.receipt = null;
    for (const row of rows) row.tape = Buffer.from(row.tape).toString("base64");
    return gzipSync(JSON.stringify({ format: "wisp-desk-1", rows }));
  }

  // Trusted images only. The HTTP interface accepts a job and step, never bytes.
  function restore(job, bytes) {
    const { format, rows } = JSON.parse(gunzipSync(bytes));
    if (format !== "wisp-desk-1" || !waits.includes(rows.at(-1).state)) throw new Conflict();
    const insert = db.prepare(`INSERT INTO turns(job, step, goal, kind, ref, state, attempt, view, tape, pid, receipt, request)
      VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)`);
    db.exec("BEGIN");
    try {
      for (const row of rows) insert.run(job, row.step, row.goal, row.kind, row.ref, row.state,
        row.attempt, row.view, Buffer.from(row.tape, "base64"), row.pid, row.receipt, row.guest ?? null);
      db.exec("COMMIT");
    } catch (error) {
      db.exec("ROLLBACK");
      throw error;
    }
  }

  return {
    start: (job, goal, codeMode = false) => checkpoint(job, goal, null, codeMode), inspect, answer, run, step, pack, restore,
    version(job) {
      const row = db.prepare("SELECT step, state, attempt FROM turns WHERE job=? ORDER BY step DESC LIMIT 1").get(job);
      return row && `"${row.step}:${row.state}:${row.attempt}"`;
    },
    tape: (job, step) => db.prepare("SELECT tape FROM turns WHERE job=? AND step=?").get(job, step)?.tape,
    recover: () => db.prepare(`SELECT job FROM turns WHERE (job, step) IN
      (SELECT job, max(step) FROM turns GROUP BY job) AND state IN ('ready','received','handling')`)
      .all().map(({ job }) => run(job)),
    close: () => db.close(),
  };
}
