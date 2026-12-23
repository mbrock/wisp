import { readFileSync } from "node:fs";
import { runPolicy } from "../agent/code.mjs";
import { tapeReader } from "../press/fork.mjs";
import { renderer } from "../render.mjs";
import { printing } from "../town/edition.mjs";
import { Conflict, town } from "../town/kernel.mjs";

const read = name => readFileSync(new URL(name, import.meta.url));
const source = ["../press/press.wisp", "monitor.wisp", "jobs.wisp"].map(read).join("\n");

export async function browser(directory) {
  const module = await WebAssembly.compile(read("../../core/zig-out/bin/wisp.wasm"));
  const evaluate = await tapeReader(module);
  const dexp = await renderer(module);
  const press = printing(directory);
  const kernel = town(directory, new Map([[1, press.adapter]]));
  const active = new Set();

  // The only grant is to issue the original plates. Rehearsals have no
  // adapter at all. A live recovery must not create a new print intent.
  async function settle(room) {
    if (active.has(room)) throw new Conflict();
    active.add(room);
    try {
      while (true) {
        if (await kernel.step(room)) continue;
        const { effects, state } = kernel.inspect(room);
        if (state === "failed") throw Error("A process failed");
        if (!effects.length) break;
        if (effects[0].status !== "ready" || kernel.history(room).some(t => t.reason.startsWith("answer_")))
          throw Error("Recovery cannot issue a print");
        await kernel.dispatch(room, effects[0].id);
      }
    } finally { active.delete(room); }
  }

  // Finish a previously admitted batch even if the browser host died.
  for (const room of kernel.ready()) await settle(room);

  function checkpoint(room, expected, seq) {
    const state = kernel.inspect(room);
    if (!state || active.has(room) || (expected !== undefined && state.head !== expected)) throw new Conflict();
    const tape = kernel.tape(room, seq ?? state.head);
    const jobs = evaluate(tape, "(processes)").map(([pid, name, status, result, wait, info]) => {
      if (!info) return { pid, name, status, result };
      const [question, options, form, locals] = info;
      return { pid, name, status, wait, question, options, form, locals };
    });
    return { state, tape, jobs };
  }

  // Only validated integers from the committed menu enter a proof. Each
  // invocation restores a fresh copy, including for a multi-answer preview.
  function rehearse({ jobs, tape }, answers) {
    if (!answers?.length || answers.length > jobs.length) throw new Conflict();
    const seen = new Set();
    const forms = answers.map(({ wait, key }) => {
      const job = jobs.find(j => j.wait === wait);
      if (seen.has(wait) || !job?.options?.some(([k]) => k === key)) throw new Conflict();
      seen.add(wait);
      return `(room-turn *room-now* ${wait} ${key})`;
    });
    const results = evaluate(tape, `(do ${forms.join(" ")} (processes))`);
    return answers.map(({ wait }) => {
      const owner = jobs.find(j => j.wait === wait);
      const [, , status, result, , info, service] = results.find(([pid]) => pid === owner.pid);
      return { status, result, next: info?.[0], service };
    });
  }

  function inspect(room, seq) {
    const history = kernel.history(room);
    const first = history.find(t => t.reason.startsWith("answer_"));
    const turns = history.slice(first ? first.seq - 1 : -1).map(({ seq, reason }) => ({ seq, reason }));
    if (seq !== undefined && !turns.some(t => t.seq === seq)) throw new Conflict();
    const snapshot = checkpoint(room, undefined, seq);
    // Completed engines have released their calls. Read those from the
    // preceding tape rather than keeping a debugger root in the live heap.
    const past = new Map();
    for (const turn of turns) {
      if (turn.seq > (seq ?? snapshot.state.head)) break;
      if (!turn.reason.startsWith("answer_")) continue;
      const [, wait, key] = turn.reason.split("_").map(Number);
      const before = turn.seq - 1;
      const call = checkpoint(room, undefined, before).jobs.find(j => j.wait === wait);
      const [, label] = call.options.find(([k]) => k === key);
      past.set(call.pid, { before, key, label, html: dexp.render(call.form), locals: call.locals });
    }
    const jobs = snapshot.jobs.map(job => {
      if (!job.wait) return { ...job, ...past.get(job.pid) };
      const options = job.options.map(([key, label]) => ({ key, label,
        ...rehearse(snapshot, [{ wait: job.wait, key }])[0] }));
      return { ...job, html: dexp.render(job.form), options };
    });
    const receipts = kernel.effects(room).map(({ id, receipt }) => ({ id, receipt }));
    const head = snapshot.state.head;
    return { head, seq: seq ?? head, bytes: snapshot.tape.length, jobs, receipts, turns };
  }

  async function policy(room, head, source) {
    const { jobs } = checkpoint(room, head);
    const answers = [];
    const policy = { source };
    for (const { wait, question, options } of jobs) {
      if (!wait) continue;
      const keys = options.map(([key]) => key);
      const { index, image, error } = await runPolicy({ question, options: keys, policy });
      if (error) return { error };
      policy.image = image;
      if (index !== undefined) answers.push({ wait, key: keys[index] });
    }
    if (kernel.inspect(room).head !== head) throw new Conflict();
    return { answers };
  }

  async function apply(room, head, answers) {
    const snapshot = checkpoint(room, head);
    const results = rehearse(snapshot, answers);
    if (results.some(r => r.status !== "DONE")) throw new Conflict();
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
      const room = await kernel.create(source);
      await settle(room);
      return room;
    },
    inspect, policy, apply,
    print: (room, id) => press.print(`${room}:${id}`),
    close() { kernel.close(); press.close(); dexp.close(); },
  };
}
