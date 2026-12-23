import { readFileSync } from "node:fs";
import { runPolicy } from "../agent/code.mjs";
import { tapeReader } from "../press/fork.mjs";
import { renderer } from "../render.mjs";
import { printing } from "../town/edition.mjs";
import { Conflict, town } from "../town/kernel.mjs";

const read = name => readFileSync(new URL(name, import.meta.url));
const monitor = read("monitor.wisp"), proof = read("rehearse.wisp");
export const printShop = {
  name: "Print shop", source: ["../press/press.wisp", "jobs.wisp"].map(read).join("\n"),
  handler: "(fn (question keys)\n  (when (includes? keys 10) 10))",
};
export const ferry = { name: "Last ferry", source: read("ferry.wisp").toString() };

export async function browser(directory, app = printShop) {
  const module = await WebAssembly.compile(read("../../core/zig-out/bin/wisp.wasm"));
  const evaluate = await tapeReader(module);
  const dexp = await renderer(module);
  const press = app === printShop ? printing(directory) : null;
  // Keep the original press database on its wall clock. In the other
  // rooms only an explicit timer step moves Town's persisted clock.
  const kernel = press ? town(directory, new Map([[1, press.adapter]])) : town(directory, new Map(), () => 0);
  const active = new Set();

  // The only grant is to issue the original plates. Rehearsals have no
  // adapter at all. A live recovery must not create a new print intent.
  async function settle(room, time) {
    if (active.has(room)) throw new Conflict();
    active.add(room);
    try {
      for (let n = 0; n < 64; n++) {
        if (await kernel.step(room, time)) continue;
        const { effects } = kernel.inspect(room);
        if (!effects.length) return;
        if (effects[0].status !== "ready" || kernel.history(room).some(t => t.reason.startsWith("answer_")))
          throw Error("Recovery cannot issue a print");
        await kernel.dispatch(room, effects[0].id);
      }
      throw Error("Room did not settle within 64 turns");
    } finally { active.delete(room); }
  }

  // Finish a previously admitted batch even if the browser host died.
  for (const room of kernel.ready()) await settle(room);

  function checkpoint(room, expected, seq) {
    const state = kernel.inspect(room);
    if (!state || active.has(room) || (expected !== undefined && state.head !== expected)) throw new Conflict();
    const tape = kernel.tape(room, seq ?? state.head);
    const jobs = evaluate(tape, "(processes)").map(([pid, name, status, result, wait, info, , detail]) => {
      if (!info) return { pid, name, status, result, detail };
      const [question, options, form, locals] = info;
      return { pid, name, status, wait, question, options, form, locals };
    });
    return { state, tape, jobs };
  }

  // Only validated integers from the committed menu enter a proof. Each
  // invocation restores a fresh copy, including for a multi-answer preview.
  function rehearse({ jobs, tape }, answers, tick = false) {
    if ((!tick && !answers.length) || answers.length > Math.min(jobs.length, 48)) throw new Conflict();
    const seen = new Set();
    const forms = answers.map(({ wait, key }) => {
      const job = jobs.find(j => j.wait === wait);
      if (seen.has(wait) || !job?.options?.some(([k]) => k === key)) throw new Conflict();
      seen.add(wait);
      return `(cons ${wait} ${key})`;
    });
    const [blocked, service, results] = evaluate(tape,
      `(call ${proof} (list ${forms.join(" ")}) ${tick ? "t" : "nil"})`);
    if (blocked) return { blocked, service, boundary: service == null ? null :
      press && service === 1 ? "press.issue" : `service ${service}` };
    const owner = tick ? jobs[0] : jobs.find(j => j.wait === answers[0].wait);
    const [, , status, result, , , , detail] = results.find(([pid]) => pid === owner.pid);
    const next = results.filter(([, , , , wait, info]) => info && !jobs.some(j => j.wait === wait))
      .map(([pid, name, , , , info]) => ({ pid, name, question: info[0] }));
    return { status, result, detail, next };
  }

  function inspect(room, seq) {
    const history = kernel.history(room);
    const first = history.find(t => t.reason.startsWith("answer_") || t.reason === ":timer");
    const turns = history.slice(first ? first.seq - 1 : -1).map(({ seq, reason }) => ({ seq, reason }));
    if (seq !== undefined && !turns.some(t => t.seq === seq)) throw new Conflict();
    const snapshot = checkpoint(room, undefined, seq);
    // Completed engines have released their calls. Read those from the
    // preceding tape rather than keeping a debugger root in the live heap.
    const past = new Map();
    const render = call => call.form ? dexp.render(call.form) : null;
    for (const turn of turns.toReversed()) {
      if (turn.seq > (seq ?? snapshot.state.head)) continue;
      if (snapshot.jobs.every(j => j.wait || past.has(j.pid))) break;
      if (!turn.reason.startsWith("answer_")) continue;
      const [, wait, key] = turn.reason.split("_").map(Number);
      const before = turn.seq - 1;
      const call = checkpoint(room, undefined, before).jobs.find(j => j.wait === wait);
      const [, label] = call.options.find(([k]) => k === key);
      if (!past.has(call.pid)) past.set(call.pid, { before, key, label, html: render(call), locals: call.locals });
    }
    const jobs = snapshot.jobs.map(job => {
      if (!job.wait) return { ...job, ...past.get(job.pid) };
      const options = job.options.map(([key, label]) => ({ key, label,
        ...rehearse(snapshot, [{ wait: job.wait, key }]) }));
      return { ...job, html: render(job), options };
    });
    const receipts = kernel.effects(room).map(({ id, receipt }) => ({ id, receipt }));
    const { head, due } = snapshot.state;
    const timer = due != null && (seq ?? head) === head ? { at: due / 1000, ...rehearse(snapshot, [], true) } : null;
    return { head, seq: seq ?? head, bytes: snapshot.tape.length, jobs, receipts, turns, timer };
  }

  async function policy(room, head, source) {
    const snapshot = checkpoint(room, head);
    const answers = [];
    const policy = { source };
    for (const { wait, question, options } of snapshot.jobs) {
      if (!wait) continue;
      const keys = options.map(([key]) => key);
      const { index, image, error } = await runPolicy({ question, options: keys, policy });
      if (error) return { error };
      policy.image = image;
      if (index !== undefined) answers.push({ wait, key: keys[index] });
    }
    if (kernel.inspect(room).head !== head) throw new Conflict();
    const allowed = answers.filter(a => !rehearse(snapshot, [a]).blocked);
    const blocked = allowed.length > 1 ? rehearse(snapshot, allowed).blocked : undefined;
    return { answers, blocked };
  }

  async function apply(room, head, answers) {
    const snapshot = checkpoint(room, head);
    if (rehearse(snapshot, answers).blocked) throw new Conflict();
    kernel.postBatch(room, head, answers.map(({ wait, key }) => {
      const question = snapshot.state.questions.find(q => q.id === wait);
      if (!question) throw new Conflict();
      return { event: `answer_${wait}_${key}`, wait, choice: key, topic: question.topic };
    }));
    await settle(room);
    return inspect(room);
  }

  return {
    async create() {
      const room = await kernel.create(`${monitor}\n${app.source}`);
      await settle(room);
      return room;
    },
    async advance(room, head) {
      const snapshot = checkpoint(room, head);
      if (snapshot.state.due == null || rehearse(snapshot, [], true).blocked) throw new Conflict();
      await settle(room, snapshot.state.due);
      return inspect(room);
    },
    inspect, policy, apply,
    print: (room, id) => press?.print(`${room}:${id}`),
    close() { kernel.close(); press?.close(); dexp.close(); },
  };
}
