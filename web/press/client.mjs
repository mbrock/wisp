import { proofReader } from "./fork.mjs";
import { inks, printSVG, title } from "./print.mjs";

const $ = selector => document.querySelector(selector);
let job = location.hash.slice(1);
let state, fork, ink = 0, etag, busy = false;
const previews = new Set();

function notice(text) {
  $("#notice").hidden = !text;
  $("#notice").textContent = text;
}

async function request(path, method = "GET") {
  const headers = { "X-Wisp-Job": job };
  if (method === "POST") headers["X-Wisp-Action"] = "turn";
  if (path === "/job" && etag) headers["If-None-Match"] = etag;
  const response = await fetch(path, { method, headers });
  if (response.status === 304) return null;
  if (response.status === 409) throw new Error("Another window answered first. Checking the saved job…");
  if (response.status === 404) throw new Error("No saved job at this link. Start a new print.");
  if (!response.ok) throw new Error("The studio could not finish this turn. Reload to check the last checkpoint.");
  return response;
}

async function download(path, name) {
  try {
    const link = document.createElement("a");
    link.href = URL.createObjectURL(await (await request(path)).blob());
    link.download = name;
    link.click();
    setTimeout(() => URL.revokeObjectURL(link.href), 30000);
  } catch (e) { notice(e.message); }
}

function log(label, detail, turn, kind = "") {
  const entry = document.createElement("li");
  entry.className = kind;
  const row = document.createElement("div");
  row.className = "row";
  row.textContent = label;
  if (turn) {
    const link = document.createElement("button");
    link.textContent = `${(turn.bytes / 1024).toFixed(1)} KiB ↓`;
    link.title = `Download checkpoint ${turn.step} · ${turn.bytes} bytes`;
    link.onclick = () => download(`/tape/${turn.step}`, `press-${state.view[2]}-${turn.step}.tape`);
    row.append(link);
  }
  const note = document.createElement("small");
  note.textContent = detail;
  entry.append(row, note);
  $("ol").append(entry);
}

function render() {
  const { turns, view, receipt } = state;
  const [proof, pending, done] = turns;
  const [step, , seed, runs] = view;
  const number = receipt && `№ ${String(receipt.number).padStart(5, "0")}`;
  const plate = step === 0 ? fork(ink) : view;
  const name = inks[plate[4]];
  if (step === 0) previews.add(ink);
  document.title = `${title(seed)} · Wisp Press`;
  $("#art").innerHTML = printSVG(plate, receipt?.number);
  $("#caption").textContent = `${title(seed)} / ${seed}`;
  $("#medium").textContent = receipt ? `Print ${number}` : "Local proof · Wasm";
  $("#status").dataset.stage = step;
  $("#status").textContent = ["Awaiting approval", "Awaiting receipt", "Job complete"][step];
  $("h1").textContent = ["Choose an ink.", pending?.killed ? "The worker died." : "Resume the job.",
    pending?.killed ? "One print. Recovered." : "Print complete."][step];
  $("#description").textContent = [
    "Native Wisp drew the landscape and paused. Each ink resumes a private copy in your browser. Approve one to wake the server copy.",
    receipt ? `The press saved ${number}, but Wisp never got the receipt. Start a fresh worker to collect it without printing again.` :
      "Wisp saved the order before the press accepted it. A new worker will check for a receipt and issue the print if needed.",
    `The registrar filed ${number} in ${name}. ${pending?.killed ? "A fresh process resumed both Lisp tasks from the saved heap. The press kept its original number." : "Both Lisp tasks finished. Your numbered SVG is ready."}`,
  ][step];
  $("#options").hidden = step !== 0;
  for (const [i, button] of [...$("#inks").children].entries()) button.setAttribute("aria-pressed", i === ink);
  $("#action").textContent = ["Approve & print", "Start recovery", "Download print · SVG"][step];
  $("#count").textContent = receipt ? "1 print issued" : "0 prints issued";
  $("ol").replaceChildren();
  log("Landscape drawn", `Native PID ${proof.pid} · ${runs} survey · two tasks saved`, proof);
  if (!pending) log(`${name} proof`, `WebAssembly · ${previews.size} of 3 inks tried on this device`, null, "fork");
  if (pending) log(`${name} approved`, `Native PID ${pending.pid} · saved before printing`, pending);
  if (receipt) log(`Press issued ${number}`, "Numbered SVG committed to disk");
  if (pending?.killed) log(`PID ${pending.pid} killed`, "SIGKILL before the receipt reached Wisp", null, "killed");
  if (done) log(`Receipt ${number} filed`, `Native PID ${done.pid} · both tasks finished`, done);
  $("#explain").textContent = "The first tape holds the artist inside perform! and the registrar inside receive!. The second saves the order. On recovery the host looks up the job’s unique receipt and returns its number to the suspended call. The terrain stays in a local variable across both waits.";
  $("main").hidden = false;
  $("#copy").disabled = false;
}

async function sync() {
  if (busy || state?.view[0] === 2) return;
  const response = await request("/job");
  if (!response || busy) return;
  const next = await response.json();
  if (next.view[0] === 0 && !fork) {
    const [module, tape] = await Promise.all([
      WebAssembly.compileStreaming(fetch("/wisp.wasm")),
      request("/tape/0").then(r => r.arrayBuffer()),
    ]);
    fork = await proofReader(module, tape);
  }
  if (busy || next.view[0] < state?.view[0]) return;
  state = next;
  render();
  etag = response.headers.get("ETag");
  notice("");
}

for (const [i, name] of inks.entries()) {
  const button = document.createElement("button");
  button.textContent = name;
  button.style.setProperty("--color", ["#dc512f", "#e5a22b", "#50538e"][i]);
  button.onclick = () => { ink = i; render(); };
  $("#inks").append(button);
}

$("#action").onclick = async () => {
  const [step, number] = state.view;
  if (step === 2) return download("/print", `wisp-press-${number}.svg`);
  busy = true;
  $("article").inert = true;
  $("#action").textContent = step ? "Recovering…" : "Printing…";
  try {
    const mode = $("#crash").checked ? "crash" : "normal";
    const response = await request(step ? "/recover" : `/approve/${ink}/${mode}`, "POST");
    state = await response.json();
    notice("");
  } catch (e) { notice(e.message); }
  finally {
    busy = false;
    $("article").inert = false;
    render();
  }
};

$("#copy").onclick = async () => {
  try {
    await navigator.clipboard.writeText(location.href);
    $("#copy span").textContent = "Copied!";
    setTimeout(() => $("#copy span").textContent = "Copy link", 1800);
  } catch { window.prompt("Copy this job link", location.href); }
};

async function start() {
  $("#new").disabled = true;
  try {
    const next = await (await request("/new", "POST")).json();
    if (job) {
      location.hash = next.job;
      return;
    }
    job = next.job;
    history.replaceState(null, "", `#${job}`);
    poll();
  } catch (e) { notice(e.message); }
  finally { $("#new").disabled = false; }
}

async function poll() {
  try { if (!document.hidden || !state) await sync(); }
  catch (e) { etag = null; notice(e.message); }
  if (state?.view[0] !== 2) setTimeout(poll, 2000);
}
$("#new").onclick = start;
window.onhashchange = () => location.reload();
fetch("/press.wisp").then(r => r.text()).then(s => {
  $("pre").textContent = s.slice(s.indexOf("(defun make-print"), s.indexOf("(defun register-print")).trim();
}).catch(() => { $("pre").hidden = true; });
if (job) poll();
else start();
