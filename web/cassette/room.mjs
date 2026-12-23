import { inks, printSVG } from "../press/print.mjs";

// This exact native Town checkpoint has a waiting editor and ink desk.
// A checksum supplied by a cassette is never permission to execute it.
export const silverValley = "5d5ca8e71838b66abaaba33d7bad76797cf0a5e0e898bf72d7f4a4874025707b";

export async function printShop(evaluate, digest) {
  if (digest !== silverValley) throw Error("Unknown edition");
  async function numbers(form) {
    const { text, condition } = await evaluate(form);
    if (condition || !text || !/^#<\d+(?: \d+)*>$/.test(text)) throw Error("Invalid print data");
    return text.slice(2, -1).split(" ").map(Number);
  }
  const wait = await numbers("(room-turn 0 0 0)");
  return {
    tasks: wait[2],
    async print(ink) {
      if (!inks.includes(ink)) throw Error("Unknown ink");
      // Each proof forks the original tape. Finish CPU slices in Lisp and
      // give the print effect a local receipt without contacting a press.
      const [state, tasks, receipt, ...order] = await numbers(`(do
        (defun settle (turn)
          (if (eq? 1 (vector-get turn 0)) (settle (room-turn 0 0 0)) turn))
        (let* ((order (settle (room-turn 0 ${wait[8]} ${inks.indexOf(ink) + 1})))
               (done (settle (room-turn 0 (vector-get order 8) 42))))
          (vector-append (vector (vector-get done 0) (vector-get done 2) (vector-get done 6)) order)))`);
      if (order[9] !== 2 || order[10] !== 1 || state !== 2 || receipt !== 42) {
        throw Error("The print shop could not finish this proof.");
      }
      return { svg: printSVG([0, 0, ...order.slice(12)]), receipt, tasks };
    },
  };
}
