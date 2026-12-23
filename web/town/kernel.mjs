import { randomUUID } from "node:crypto";
import { mkdirSync, readFileSync } from "node:fs";
import { join } from "node:path";
import { DatabaseSync } from "node:sqlite";
import { drive } from "../drive.mjs";

const driver = readFileSync(new URL("room.wisp", import.meta.url), "utf8");
const word = n => Number.isInteger(n) && n >= 0 && n <= 1073741823;
export class Conflict extends Error {}

// The native driver returns a flat fixnum vector. Each wait has its own
// length, so the kernel doesn't need to know any application vocabulary.
function decode(view) {
  const [code, deadline, tasks, size] = view;
  const state = ["blocked", "runnable", "done", "failed"][code];
  if (!state || !view.every(word) || view.length < 4 || size + 4 > view.length)
    throw new Error("Invalid room checkpoint");
  const waits = new Map();
  for (let i = 4 + size; i < view.length;) {
    const [id, kind, topic, count] = view.slice(i, i + 4);
    i += 4;
    if (!id || waits.has(id) || ![1, 2].includes(kind) || !word(count) || i + count > view.length)
      throw new Error("Invalid room wait");
    const args = view.slice(i, i + count);
    if (kind === 1 && (!count || new Set(args).size !== count)) throw new Error("Invalid choices");
    waits.set(id, { kind, topic, args: JSON.stringify(args) });
    i += count;
  }
  return { state, deadline, tasks, display: view.slice(4, 4 + size), waits };
}

// One authority on one machine. No transaction spans a Wisp turn or an
// adapter call. Losing the exclusive lock means the previous owner exited.
export function town(directory, services = new Map(), clock = Date.now) {
  mkdirSync(directory, { recursive: true, mode: 0o700 });
  const db = new DatabaseSync(join(directory, "town.sqlite"));
  try {
    db.exec(`
      PRAGMA locking_mode = EXCLUSIVE;
      PRAGMA synchronous = FULL;
      CREATE TABLE IF NOT EXISTS rooms (
        room TEXT PRIMARY KEY, born INTEGER, head INTEGER, state TEXT, due INTEGER, admitted INTEGER
      );
      CREATE TABLE IF NOT EXISTS turns (
        room TEXT, seq INTEGER, at INTEGER, reason TEXT, tape BLOB, tasks INTEGER, display TEXT,
        PRIMARY KEY(room, seq)
      );
      CREATE TABLE IF NOT EXISTS waits (
        room TEXT, id INTEGER, topic INTEGER, args TEXT, status TEXT, opened INTEGER, ended INTEGER,
        service TEXT, dedup INTEGER, attempt INTEGER DEFAULT 0, receipt INTEGER,
        PRIMARY KEY(room, id)
      );
      CREATE TABLE IF NOT EXISTS inputs (
        serial INTEGER PRIMARY KEY, room TEXT, event TEXT, at INTEGER, wait INTEGER,
        topic INTEGER, value INTEGER, outcome TEXT, seq INTEGER, UNIQUE(room, event)
      );
      CREATE INDEX IF NOT EXISTS pending ON inputs(room, serial) WHERE outcome IS NULL;
      CREATE INDEX IF NOT EXISTS live ON waits(room, id) WHERE ended IS NULL;
      UPDATE waits SET status=CASE WHEN dedup AND ended IS NULL THEN 'ready' ELSE 'uncertain' END
        WHERE status='calling';
    `);
  } catch (e) { db.close(); throw e; }
  const advancing = new Set();
  const running = new Set();
  const head = db.prepare("SELECT * FROM rooms WHERE room=?");
  const live = db.prepare("SELECT * FROM waits WHERE room=? AND ended IS NULL ORDER BY id");
  const pending = db.prepare("SELECT * FROM inputs WHERE room=? AND outcome IS NULL ORDER BY serial LIMIT 1");
  const lookup = db.prepare("SELECT * FROM inputs WHERE room=? AND event=?");
  const image = db.prepare("SELECT tape FROM turns WHERE room=? AND seq=?");

  function transaction(body) {
    db.exec("BEGIN IMMEDIATE");
    try {
      const result = body();
      db.exec("COMMIT");
      return result;
    } catch (e) { db.exec("ROLLBACK"); throw e; }
  }

  function save(row, at, reason, { tape, view }, input) {
    const { room, born } = row, seq = row.head + 1;
    const { state, deadline, tasks, display, waits } = decode(view);
    transaction(() => {
      if (seq === 0) db.prepare("INSERT INTO rooms(room,born,head,admitted) VALUES (?,?,-1,?)").run(room, born, born);
      const due = deadline ? born + 1000 * deadline : null;
      if (!db.prepare(`UPDATE rooms SET head=?,state=?,due=?,admitted=max(admitted,?)
          WHERE room=? AND head=?`).run(seq, state, due, at, room, row.head).changes) throw new Conflict();
      db.prepare("INSERT INTO turns VALUES (?,?,?,?,?,?,?)").run(room, seq, at, reason, tape, tasks, JSON.stringify(display));
      for (const old of live.all(room)) {
        const next = waits.get(old.id);
        if (next) {
          if (old.topic !== next.topic || old.args !== next.args || next.kind !== (old.service ? 2 : 1))
            throw new Error("Changed an open wait");
          waits.delete(old.id);
        } else {
          db.prepare("UPDATE waits SET ended=? WHERE room=? AND id=?").run(seq, room, old.id);
        }
      }
      for (const [id, { kind, topic, args }] of waits) {
        const adapter = kind === 2 && services.get(topic);
        if (kind === 2 && !adapter?.name) throw new Error(`No grant for service ${topic}`);
        db.prepare(`INSERT INTO waits(room,id,topic,args,status,opened,service,dedup)
          VALUES (?,?,?,?,?,?,?,?)`).run(room, id, topic, args, adapter ? "ready" : "open", seq,
            adapter ? adapter.name : null, Number(!!adapter?.dedup));
      }
      if (input) db.prepare("UPDATE inputs SET outcome='accepted',seq=? WHERE serial=?").run(seq, input.serial);
    });
  }

  async function create(source) {
    const room = randomUUID(), born = clock();
    const boot = `(do (set-symbol-function! 'print (fn (x &optional stream) x))
      ${driver}\n${source}\n(room-start #'room-main))`;
    advancing.add(room);
    try {
      await drive(directory, null, async turn => save({ room, born, head: -1 }, born, ":start", await turn(boot)));
      return room;
    } finally { advancing.delete(room); }
  }

  // Both answers and receipts join the same FIFO. Admission time, not a
  // retry's timestamp or the eventual worker start, orders them with timers.
  function enqueue(room, event, wait, topic, value) {
    const at = Math.max(head.get(room).admitted, clock());
    db.prepare("UPDATE rooms SET admitted=? WHERE room=?").run(at, room);
    db.prepare("INSERT INTO inputs(room,event,at,wait,topic,value) VALUES (?,?,?,?,?,?)")
      .run(room, event, at, wait, topic, value);
  }

  function admit(room, { event, wait, topic, choice }) {
    if (typeof event !== "string" || !/^[a-zA-Z0-9_-]{1,80}$/.test(event) ||
        !word(wait) || !word(topic) || !word(choice)) throw new Conflict();
    const old = lookup.get(room, event);
    if (old) {
      if (old.wait !== wait || old.topic !== topic || old.value !== choice) throw new Conflict();
      return old.outcome ?? "pending";
    }
    const q = db.prepare("SELECT * FROM waits WHERE room=? AND id=? AND ended IS NULL AND status='open'").get(room, wait);
    if (!q || q.topic !== topic || !JSON.parse(q.args).includes(choice)) throw new Conflict();
    enqueue(room, event, wait, topic, choice);
    return "pending";
  }

  // Admit a rehearsed batch together, or none of it. Each continuation
  // still gets its own normal turn and can retire a later wait.
  function postBatch(room, expected, answers) {
    transaction(() => {
      if (head.get(room)?.head !== expected || advancing.has(room) || pending.get(room)) throw new Conflict();
      const seen = new Set();
      for (const answer of answers) {
        if (seen.has(answer.wait) || lookup.get(room, answer.event)) throw new Conflict();
        seen.add(answer.wait);
        admit(room, answer);
      }
    });
  }

  // One committed quantum per step. A failed worker leaves its input queued.
  async function step(room, time) {
    if (advancing.has(room)) throw new Conflict();
    const row = head.get(room);
    if (!row) throw new Conflict();
    let input = pending.get(room);
    const at = input?.at ?? Math.max(row.admitted, time ?? clock());
    const now = Math.floor((at - row.born) / 1000);
    if (!word(now)) throw new Error("Room clock out of range");
    const timer = row.due !== null && row.due <= at;
    if (timer) input = null;
    if (!input && !timer && row.state !== "runnable") return false;
    if (input && !db.prepare("SELECT 1 FROM waits WHERE room=? AND id=? AND ended IS NULL").get(room, input.wait)) {
      db.prepare("UPDATE inputs SET outcome='stale',seq=? WHERE serial=?").run(row.head, input.serial);
      return true;
    }
    const reason = input?.event ?? (timer ? ":timer" : ":slice");
    const form = `(room-turn ${now} ${input?.wait ?? 0} ${input?.value ?? "nil"})`;
    advancing.add(room);
    try {
      await drive(directory, image.get(room, row.head).tape, async turn => save(row, at, reason, await turn(form), input));
      return true;
    } finally { advancing.delete(room); }
  }

  function receive(row, value) {
    const { room, id, topic } = row;
    transaction(() => {
      db.prepare("UPDATE waits SET status='received',receipt=? WHERE room=? AND id=?").run(value, room, id);
      enqueue(room, `:receipt:${id}`, id, topic, value);
    });
  }

  // The adapter owns deduplication by effect ID. A late receipt remains
  // evidence, even when the task was cancelled while the call was in flight.
  async function dispatch(room, id) {
    const row = db.prepare("SELECT * FROM waits WHERE room=? AND id=? AND ended IS NULL AND status='ready'").get(room, id);
    if (!row || advancing.has(room) || pending.get(room)) throw new Conflict();
    const { due } = head.get(room);
    if (due !== null && due <= clock()) throw new Conflict();
    const adapter = services.get(row.topic);
    if (adapter?.name !== row.service || !!adapter.dedup !== !!row.dedup) throw new Error("Service grant changed");
    const key = `${row.room}:${row.id}`;
    db.prepare("UPDATE waits SET status='calling',attempt=attempt+1 WHERE room=? AND id=?").run(room, id);
    running.add(key);
    try {
      let value;
      try { value = await adapter.send(key, JSON.parse(row.args)); }
      catch { /* No usable receipt. Do not infer that nothing happened. */ }
      if (word(value)) receive(row, value);
      else db.prepare("UPDATE waits SET status='uncertain' WHERE room=? AND id=?").run(room, id);
    } finally { running.delete(key); }
  }

  function resolve(room, id, attempt, decision) {
    const row = db.prepare(`SELECT * FROM waits WHERE room=? AND id=? AND attempt=?
      AND ended IS NULL AND status='uncertain'`).get(room, id, attempt);
    if (!row || advancing.has(room)) throw new Conflict();
    if (decision === "retry") db.prepare("UPDATE waits SET status='ready' WHERE room=? AND id=?").run(room, id);
    else if (decision === "stop") receive(row, null);
    else throw new Conflict();
  }

  function inspect(room) {
    const row = head.get(room);
    if (!row) return null;
    const { tasks, display, bytes } = db.prepare("SELECT tasks,display,length(tape) AS bytes FROM turns WHERE room=? AND seq=?").get(room, row.head);
    const questions = [], effects = [];
    for (const w of live.all(room)) {
      if (w.service) effects.push({ id: w.id, service: w.service, status: w.status, attempt: w.attempt });
      else questions.push({ id: w.id, topic: w.topic, choices: JSON.parse(w.args) });
    }
    return { room, head: row.head, state: row.state, due: row.due, tasks, bytes, display: JSON.parse(display), questions, effects };
  }

  return {
    create, inspect, step, dispatch, resolve, postBatch,
    post: (room, answer) => transaction(() => admit(room, answer)),
    tape: (room, seq) => image.get(room, seq)?.tape,
    history: room => db.prepare(`SELECT seq,at,reason,tasks,length(tape) AS bytes,display
      FROM turns WHERE room=? ORDER BY seq`).all(room).map(r => ({ ...r, display: JSON.parse(r.display) })),
    effects: room => db.prepare(`SELECT id,service,status,attempt,receipt,opened,ended
      FROM waits WHERE room=? AND service IS NOT NULL ORDER BY id`).all(room),
    ready: () => db.prepare(`SELECT room FROM rooms WHERE state='runnable' OR due<=?
      UNION SELECT room FROM inputs WHERE outcome IS NULL
      UNION SELECT room FROM waits WHERE ended IS NULL AND status='ready'`).all(clock()).map(r => r.room),
    close() {
      if (advancing.size || running.size) throw new Error("Town is still active");
      db.close();
    },
  };
}
