// Run the shipped worker bundle, including its embedded Wasm, behind the
// same timeout and termination logic as the browser.
import { Worker } from "node:worker_threads";
import { session } from "./session.mjs";

globalThis.Worker = class extends Worker {
  constructor(name) {
    const url = new URL(`../pages/cassette/${name}`, import.meta.url);
    super(`
      const { parentPort } = require("node:worker_threads");
      globalThis.self = globalThis;
      globalThis.postMessage = value => parentPort.postMessage(value);
      import(${JSON.stringify(url.href)}).then(() => {
        parentPort.on("message", data => self.onmessage({ data }));
      });
    `, { eval: true });
    this.on("message", data => this.onmessage({ data }));
    this.on("error", error => this.onerror(error));
  }
};

export async function open(t, tape) {
  const vm = session();
  t.after(() => vm.stop());
  const { entry } = await vm.run({ kind: "open", tape });
  return { ...vm, entry, eval: form => vm.run({ kind: "eval", form }) };
}
