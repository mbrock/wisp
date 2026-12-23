import { readFileSync } from "node:fs";
import { drive } from "../drive.mjs";
import { printSVG } from "../press/print.mjs";
import { studio } from "../press/studio.mjs";

const art = readFileSync(new URL("../press/press.wisp", import.meta.url), "utf8");
const program = readFileSync(new URL("edition.wisp", import.meta.url), "utf8");
export const edition = `${art}\n${program}\n(defun room-main () (edition 86400))`;

// Proofs come from a separate image with no press and no room claims.
export async function proofs(directory) {
  const images = new Map();
  await drive(directory, null, async turn => {
    await turn(`(do (set-symbol-function! 'print (fn (x &optional stream) x))\n${art}\n(vector 0))`);
    for (const seed of [1493, 3379]) {
      for (const ink of [1, 2, 3]) {
        const { view } = await turn(`(separate-inks ${seed} (survey ${seed}) ${ink - 1})`);
        images.set(`/proof/${seed}/${ink}`, printSVG([0, 0, ...view]));
      }
    }
  });
  return images;
}

// The press has a separate database. A repeated order returns the original
// serial, even if the Town host died before recording the acknowledgement.
export function printing(directory) {
  const press = studio(directory);
  const adapter = {
    name: "wisp-press", dedup: true,
    send: (key, plate) => press.issue(key, [1, 0, ...plate]),
  };
  return { adapter, print: press.print, close: press.close };
}
