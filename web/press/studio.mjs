import { spawn } from "node:child_process";
import { randomInt, randomUUID } from "node:crypto";
import { once } from "node:events";
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { createInterface } from "node:readline";
import { DatabaseSync } from "node:sqlite";
import { fileURLToPath } from "node:url";
import { printSVG } from "./print.mjs";

const binary = fileURLToPath(new URL("../../core/zig-out/bin/wisp", import.meta.url));
const program = readFileSync(new URL("press.wisp", import.meta.url), "utf8");

// The child has no database connection. Its output file is scratch space;
// the parent commits a whole checkpoint before acting on an effect.
async function drive(directory, input, body) {
  const dir = mkdtempSync(join(directory, "worker-"));
  try {
    const from = join(dir, "input"), to = join(dir, "output");
    if (input) writeFileSync(from, input);
    const child = spawn(binary, ["drive", input ? from : "-", to], {
      stdio: ["pipe", "pipe", "inherit"], timeout: 10000,
    });
    await once(child, "spawn");
    // A worker can also die while the parent is sending a form. Closing
    // its output makes the waiting turn fail without taking down the host.
    child.stdin.on("error", () => child.stdout.destroy());
    const closed = once(child, "close");
    const lines = createInterface({ input: child.stdout })[Symbol.asyncIterator]();
    const turn = async form => {
      child.stdin.write(form + "\n");
      const { value } = await lines.next();
      if (!/^#<\d+( \d+)*>$/.test(value)) throw new Error("Invalid Wisp reply");
      const view = value.slice(2, -1).split(" ").map(Number);
      return { view, tape: readFileSync(to), pid: child.pid };
    };
    try {
      await body(turn, async () => {
        child.kill("SIGKILL");
        const [, signal] = await closed;
        if (signal !== "SIGKILL") throw new Error("Worker did not receive SIGKILL");
      });
    } finally {
      child.stdin.end();
      await closed;
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

export class Conflict extends Error {}

export function studio(directory) {
  mkdirSync(directory, { recursive: true });
  const db = new DatabaseSync(join(directory, "studio.sqlite"));
  db.exec(`
    PRAGMA journal_mode = WAL;
    PRAGMA synchronous = FULL;
    PRAGMA busy_timeout = 3000;
    CREATE TABLE IF NOT EXISTS turns (
      job TEXT, step INTEGER, pid INTEGER, tape BLOB, view TEXT,
      at INTEGER, killed INTEGER, PRIMARY KEY(job, step)
    );
    CREATE TABLE IF NOT EXISTS prints (
      number INTEGER PRIMARY KEY, job TEXT UNIQUE, svg TEXT, at INTEGER
    );
  `);

  function save(job, step, { view, tape, pid }) {
    if (view[0] !== step) throw new Error("Unexpected Wisp operation");
    const { changes } = db.prepare(`INSERT INTO turns(job, step, pid, tape, view, at)
      VALUES (?, ?, ?, ?, ?, ?) ON CONFLICT(job, step) DO NOTHING`)
      .run(job, step, pid, tape, JSON.stringify(view), Date.now());
    if (!changes) throw new Conflict("Another client already answered this request.");
  }

  // The press owns its own receipt independently of the Wisp checkpoint.
  // One job has exactly one issue operation. Never allocate another number
  // if the press has already accepted that operation.
  function issue(job, plate) {
    db.exec("BEGIN IMMEDIATE");
    try {
      let number = db.prepare("SELECT number FROM prints WHERE job=?").get(job)?.number;
      if (!number) {
        number = db.prepare("SELECT coalesce(max(number), 0)+1 AS n FROM prints").get().n;
        db.prepare("INSERT INTO prints VALUES (?, ?, ?, ?)")
          .run(number, job, printSVG(plate, number), Date.now());
      }
      db.exec("COMMIT");
      return number;
    } catch (e) {
      db.exec("ROLLBACK");
      throw e;
    }
  }

  async function start() {
    const job = randomUUID();
    await drive(directory, null, async turn => {
      save(job, 0, await turn(`(do (set-symbol-function! 'print (fn (x &optional stream) x))
        ${program}\n (start-press ${randomInt(1000, 10000)}))`));
    });
    return job;
  }

  async function advance(job, step, ink, crash) {
    const row = db.prepare("SELECT step, tape, view FROM turns WHERE job=? ORDER BY step DESC LIMIT 1").get(job);
    if (!row || row.step !== step || step === 2) throw new Conflict("This wait has already ended.");
    if (step === 0 && ![0, 1, 2].includes(ink)) throw new Error("Unknown ink");
    await drive(directory, row.tape, async (turn, kill) => {
      let plate;
      if (step === 0) {
        const pending = await turn(`(press-answer :approve ${ink})`);
        save(job, 1, pending);
        plate = pending.view;
      } else {
        plate = JSON.parse(row.view);
      }
      const number = issue(job, plate);
      if (step === 0 && crash) {
        await kill();
        db.prepare("UPDATE turns SET killed=? WHERE job=? AND step=1").run(Date.now(), job);
        return;
      }
      const done = await turn(`(press-answer :issue ${number})`);
      if (done.view[1] !== number) throw new Error("Receipt mismatch");
      save(job, 2, done);
    });
  }

  function inspect(job) {
    const turns = db.prepare(`SELECT step, pid, length(tape) AS bytes, at, killed
      FROM turns WHERE job=? ORDER BY step`).all(job);
    if (!turns.length) return null;
    const step = turns.at(-1).step;
    const { view } = db.prepare("SELECT view FROM turns WHERE job=? AND step=?").get(job, step);
    const receipt = db.prepare("SELECT number, at FROM prints WHERE job=?").get(job);
    return { turns, view: JSON.parse(view), receipt };
  }

  return {
    start, advance, inspect,
    tape: (job, step) => db.prepare("SELECT tape FROM turns WHERE job=? AND step=?").get(job, step)?.tape,
    print: job => db.prepare("SELECT svg FROM prints WHERE job=?").get(job)?.svg,
  };
}
