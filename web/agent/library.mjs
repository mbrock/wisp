import { readFileSync } from "node:fs";

// Only these literal names are resolved. A tool argument is a Map key, never a path.
const library = new Map([
  "README.org", "ENGINES.md", "HOST.md", "CONDITIONS.md", "BYTECODE.md",
  "core/lisp/engine.wisp", "core/lisp/deck.wisp", "core/lisp/game.wisp", "core/lisp/decision.wisp",
  "web/transcript.wisp", "web/press/README.md", "web/press/press.wisp", "web/press/studio.mjs",
  "web/agent/agent.wisp", "web/agent/desk.mjs", "web/agent/code.wisp", "web/agent/library.mjs",
].map(name => [name, readFileSync(new URL(`../../${name}`, import.meta.url), "utf8").split("\n")]));

export const files = [...library.keys()];

export function searchRows(query) {
  const matches = [], needle = query.toLowerCase();
  for (const [name, lines] of library) {
    let hits = 0;
    for (const [i, line] of lines.entries()) {
      if (!line.toLowerCase().includes(needle)) continue;
      matches.push([name, i + 1, line]);
      if (++hits === 4) break;
    }
  }
  return matches;
}

export function readRows(file, line, count) {
  const lines = library.get(file);
  if (!lines) throw Error("File outside the Wisp library.");
  if (!Number.isSafeInteger(line) || line < 1) throw Error("Use a positive line number.");
  return lines.slice(line - 1, line - 1 + count).map((text, i) => [file, line + i, text]);
}

export function lookup({ action, args }) {
  if (action === "search") {
    const matches = searchRows(args.query).map(([file, line, text]) => `${file}:${line}: ${text}`);
    return matches.length ? "First four matches per file:\n" + matches.join("\n") : "No literal matches.";
  }
  const rows = readRows(args.file, args.line, 90);
  if (!rows.length) return `File ends at line ${library.get(args.file).length}.`;
  return rows.map(([, line, text]) => `${line}: ${text}`).join("\n");
}

// Pair each single run with its batch by block, not position in the shuffled archive.
const archive = readFileSync(new URL("../../benchmarks/cross-language/embedded/engines.jsonl", import.meta.url), "utf8")
  .trim().split("\n").map(line => JSON.parse(line));
export const engines = ["vm", "source", "lua", "qjs", "deno"];
export const jobs = [...new Set(archive.filter(r => r.engine === "vm").map(r => r.case))];

export function samples(job, engine) {
  if (!jobs.includes(job) || !engines.includes(engine)) throw Error("Unknown workload or engine. Use the listed names.");
  const rows = archive.filter(r => r.case === job && r.engine === engine);
  return Array.from({ length: 12 }, (_, block) => {
    const pair = rows.filter(r => r.block === block).sort((a, b) => a.count - b.count);
    const [one, batch] = pair;
    if (pair.length !== 2 || one.count !== 1 || batch.count <= 1 || one.result !== batch.result)
      throw Error("Incomplete benchmark pair.");
    return [one.ns, batch.ns, batch.count];
  });
}
