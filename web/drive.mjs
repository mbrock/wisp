import { spawn } from "node:child_process";
import { once } from "node:events";
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { createInterface } from "node:readline";
import { fileURLToPath } from "node:url";

const binary = fileURLToPath(new URL("../core/zig-out/bin/wisp", import.meta.url));

// The child has no database connection. Its output file is scratch space;
// the parent commits a whole checkpoint before acting on an effect.
export async function drive(directory, input, body) {
  const dir = mkdtempSync(join(directory, "worker-"));
  try {
    const from = join(dir, "input"), to = join(dir, "output");
    if (input) writeFileSync(from, input);
    const child = spawn(binary, ["drive", input ? from : "-", to], {
      stdio: ["pipe", "pipe", "inherit"], timeout: 10000, env: {},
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
