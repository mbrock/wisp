import { inks, printSVG } from "../press/print.mjs";
import { photo } from "../cassette/pixels.mjs";
import { unpack } from "../cassette/packet.mjs";
import wasm from "../../core/zig-out/bin/sandbox.wasm";

const byId = (id) => document.getElementById(id);
const buttons = [...document.querySelectorAll("#inks button")];
const done = byId("finish");
const bytes = byId("cassette");
const print = byId("print");
const say = (s) => byId("readout").textContent = s;
const log = (s) => byId("ticket").textContent = s;
let vm, tape, module, plate;
function evaluate(form) {
  const src = new TextEncoder().encode(form);
  new Uint8Array(vm.memory.buffer, vm.source(), src.length).set(src);
  if (vm.run_form(src.length) !== 0) throw Error("Cannot resume");
  return new TextDecoder().decode(new Uint8Array(vm.memory.buffer, vm.result(), vm.length())).trim();
}
function turn(form) {
  const value = evaluate(form);
  if (!/^#<\d+( \d+){780}>$/.test(value)) throw Error("Bad plate");
  return value.slice(2, -1).split(" ").map(Number);
}
function render(p, serial) {
  const svg = printSVG(p, serial);
  print.src = "data:image/svg+xml;charset=utf-8," + encodeURIComponent(svg);
  print.alt = `Silver Valley in ${inks[p[4]]}, ${
    serial ? "simulated receipt " + serial : "artist’s proof"
  }`;
  byId("mini").src = print.src;
  byId("mini").hidden = false;
  byId("mini").alt = print.alt;
}
function failed(error) {
  console.error(error);
  buttons.forEach((b) => b.disabled = true);
  done.disabled = true;
  say(
    "Live Wisp unavailable. The illustration is a native proof. Try opening the downloaded essay in a current browser.",
  );
  log("The live example needs WebAssembly and a secure browser context.");
}
function choose(i) {
  try {
    vm = new WebAssembly.Instance(module, {}).exports;
    const ptr = vm.allocate(tape.length);
    if (!ptr) throw Error("Memory unavailable");
    new Uint8Array(vm.memory.buffer, ptr, tape.length).set(tape);
    if (!vm.restore(ptr, tape.length)) throw Error("Restore failed");
    plate = turn(`(press-answer :approve ${i})`);
    if (plate[0] !== 1 || plate[4] !== i) throw Error("Unexpected effect");
    render(plate);
    buttons.forEach((b, j) => b.setAttribute("aria-pressed", String(i === j)));
    const [, , seed, surveys, ink, x, y] = plate;
    say(`${plate.length - 7} heights · ${surveys} survey · light at (${x},\u00a0${y})`);
    byId("caption").textContent = "Waiting for a receipt";
    byId("back").hidden = true;
    log(
      `${
        inks[ink]
      }, landscape ${seed}. The artist is waiting for a number. The registrar is waiting for a message.`,
    );
    done.disabled = byId("number").disabled = false;
  } catch (e) {
    failed(e);
  }
}
byId("receipt").onsubmit = (e) => {
  e.preventDefault();
  const n = Number(byId("number").value);
  if (!Number.isInteger(n) || n < 1 || n > 99999 || done.disabled) return;
  try {
    const result = turn(`(press-answer :issue ${n})`);
    if (result[0] !== 2 || result[1] !== n || !plate.slice(2).every((v, i) => v === result[i + 2])) {
      throw Error("Receipt mismatch");
    }
    const actors = evaluate("(list (engine-state *artist*) (engine-state *registrar*))").toLowerCase();
    if (actors !== "(:done :done)") throw Error("Unfinished");
    render(result, n);
    log(
      `The registrar received № ${result[1]}. Artist and registrar both finished. The survey ran ${
        result[3] === 1 ? "once" : result[3] + " times"
      }.`,
    );
    done.disabled = byId("number").disabled = true;
    byId("caption").textContent = "Both tasks finished";
    byId("back").hidden = false;
    say(`Receipt ${n} returned. Choose any ink to fork the original again.`);
  } catch (e) {
    failed(e);
  }
};
async function start() {
  await bytes.decode();
  const c = document.createElement("canvas");
  c.width = bytes.naturalWidth;
  c.height = bytes.naturalHeight;
  const g = c.getContext("2d");
  g.drawImage(bytes, 0, 0);
  const unpacked = await unpack(photo(g.getImageData(0, 0, c.width, c.height)));
  if (unpacked.digest !== "7336d9e4d94e47d70d28f1093718afdc36b0284cdb69fe3021412295a3181a17") {
    throw Error("Wrong image");
  }
  module = await WebAssembly.compile(wasm);
  if (WebAssembly.Module.imports(module).length) throw Error("Unexpected host import");
  tape = unpacked.tape;
  byId("size").textContent = `${tape.length.toLocaleString("en-US")} bytes verified`;
  buttons.forEach((b, i) => {
    b.disabled = false;
    b.onclick = () => choose(i);
  });
  choose(0);
}
start().catch(failed);
