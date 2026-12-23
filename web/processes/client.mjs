import { typeset } from "/dexp.js";

const $ = selector => document.querySelector(selector);
const alert = $("[role=alert]");
let room = location.hash.slice(1), view, selected, busy = false;

function el(tag, text, className = "") {
  const node = document.createElement(tag);
  node.className = className;
  node.textContent = text;
  return node;
}

async function request(path, data = {}) {
  const response = await fetch(path, { method: "POST", body: JSON.stringify(data),
    headers: { "X-Wisp-Room": room, "X-Wisp-Action": "turn" } });
  if (response.status === 409) throw Error("The room changed or this answer is no longer available. Refresh to inspect the latest checkpoint.");
  if (!response.ok) throw Error("Cannot reach this room. Refresh or start a new room.");
  return path === "/print" ? response.blob() : response.json();
}

async function run(action) {
  if (busy) return;
  busy = true;
  alert.hidden = true;
  $("main").inert = $("header").inert = true;
  try { await action(); }
  catch (e) {
    alert.textContent = e.message;
    alert.hidden = false;
    alert.scrollIntoView({ block: "nearest" });
  } finally {
    busy = false;
    $("main").inert = $("header").inert = false;
    $("#loading").hidden = true;
  }
}

function apply(answers) {
  run(async () => {
    const next = await request("/apply", { head: view.head, answers });
    show(next);
    $("#feedback").textContent = answers.length === 1 ? "Answer saved in Town." : `${answers.length} answers saved in Town.`;
    $("#feedback").scrollIntoView({ block: "nearest" });
  });
}

function visit(seq) {
  run(async () => show(await request("/view", { seq })));
}

function inspect(job) {
  selected = job.pid;
  const past = view.head !== view.seq;
  for (const button of $("#jobs").children) button.ariaPressed = String(button.value === String(selected));
  $("#feedback").textContent = "";
  $("#state").textContent = past ? "Read-only checkpoint" : job.wait ? "Waiting for an answer" : "Returned";
  $("#state").classList.toggle("done", !job.wait);
  $("#wait").textContent = `Process ${job.pid}` + (job.wait ? ` / Wait ${job.wait}` : "");
  $("#title").textContent = job.name;
  $("#question").textContent = job.question ?? `Key ${job.key} · ${job.label}`;
  $("#call-title").textContent = job.wait ? "Suspended call" : `Call at checkpoint ${job.before}`;
  $("#decision").hidden = !job.wait;
  $("#result").hidden = $("#before").hidden = !!job.wait;
  $("#result").textContent = job.result;
  $("#before").textContent = `Revisit checkpoint ${job.before}`;
  $("#before").onclick = () => visit(job.before);

  const code = el("div");
  code.innerHTML = job.html; // DEXP output from the fixed room source only
  $("#code").replaceChildren(code);
  const locals = new Map(job.locals.map(([name, value]) => {
    const row = el("div");
    row.append(el("dt", name.toLowerCase()), el("dd", value));
    return [name, row];
  }));
  $("#bindings").replaceChildren(...locals.values());
  typeset(code, { bindings: [...locals.keys()], inspect(name) {
    for (const [key, row] of locals) row.toggleAttribute("data-lit", name === key);
  }});
  if (!job.wait) return;

  function select(option) {
    for (const b of $("#branches").children) b.ariaPressed = String(b.value === String(option.key));
    const veto = option.status !== "DONE";
    $("#consequence").textContent = past ? "This is a copy of an earlier checkpoint." : veto
      ? "This would order a second print. The room blocks a new press order."
      : "This branch returns without another external effect.";
    $("#apply").textContent = past ? "Back to live" : veto ? "Blocked" : `Apply key ${option.key}`;
    $("#apply").disabled = veto && !past;
    $("#apply").onclick = past ? refresh : () => apply([{ wait: job.wait, key: option.key }]);
  }
  $("#branches").replaceChildren(...job.options.map(option => {
    const b = el("button", "", option.status === "DONE" ? "" : "veto");
    b.value = option.key;
    b.append(el("kbd", option.key), el("span", option.label),
      el("code", option.service ? "Blocked at press.issue" : `→ ${option.result}`));
    b.onclick = () => select(option);
    return b;
  }));
  select(job.options[0]);
}

function show(state) {
  view = state;
  $("main").hidden = false;
  const waiting = state.jobs.filter(j => j.wait);
  $("#count").textContent = `${waiting.length} open`;
  $("#jobs").replaceChildren(...state.jobs.map(job => {
    const b = el("button");
    b.value = job.pid;
    b.append(el("b", `0${job.pid}`), el("span", job.name), el("small", job.wait
      ? job.form.startsWith("(RESTART-CHOICE") ? "Restart" : "Choice" : "Returned", job.wait ? "" : "done"));
    b.onclick = () => inspect(job);
    return b;
  }));
  $("#turns").replaceChildren(...state.turns.map(({ seq, reason }) => {
    const b = el("button", seq === state.head ? `Live · ${seq}` : seq);
    b.title = reason.replaceAll("_", " ");
    b.ariaPressed = String(seq === state.seq);
    b.onclick = () => visit(seq);
    return b;
  }));
  $("#size").textContent = `${state.bytes.toLocaleString()} bytes · ${state.seq === state.head ? "live heap" : "read-only heap"}`;
  $("#proposals").replaceChildren();
  $("#handler").hidden = state.head !== state.seq || !waiting.length;
  inspect(state.jobs.find(j => j.pid === selected) ?? waiting[0] ?? state.jobs[0]);
}

$("#source").oninput = () => $("#proposals").replaceChildren();
$("#try").onclick = () => run(async () => {
  const output = $("#proposals");
  output.textContent = "Rehearsing…";
  const { answers, error } = await request("/policy", { head: view.head, source: $("#source").value })
    .finally(() => output.replaceChildren());
  if (error) { output.textContent = error; return; }
  const allowed = [];
  for (const job of view.jobs.filter(j => j.wait)) {
    const pick = answers.find(a => a.wait === job.wait);
    const option = job.options.find(o => o.key === pick?.key);
    const row = el("div");
    const veto = option && option.status !== "DONE";
    row.append(el("span", job.name), el("span", !option ? "Pass" : veto ? "Blocked" : option.label, veto ? "veto" : ""));
    output.append(row);
    if (option && !veto) allowed.push(pick);
  }
  if (allowed.length) {
    const b = el("button", `Apply ${allowed.length} ${allowed.length === 1 ? "answer" : "answers"}`, "primary");
    b.onclick = () => apply(allowed);
    output.append(b);
  } else output.append(el("small", "No answers to apply."));
  output.scrollIntoView({ block: "nearest" });
});

function refresh(fresh = false) {
  run(async () => {
    if (fresh === true || !room) {
      room = (await request("/new")).room;
      $("main").hidden = true;
      history.replaceState(null, "", `#${room}`);
      selected = null;
    }
    const state = await request("/view");
    show(state);
    for (const a of $("#receipts").children) URL.revokeObjectURL(a.href);
    $("#receipts").replaceChildren();
    for (const { id, receipt } of state.receipts) {
      const link = el("a"), img = el("img");
      link.download = `print-${receipt}.svg`;
      img.alt = "";
      img.src = link.href = URL.createObjectURL(await request("/print", { id }));
      link.append(img, `№ ${receipt} ↓`);
      $("#receipts").append(link);
    }
  });
}
$("#new").onclick = () => refresh(true);
$("#refresh").onclick = refresh;
window.onhashchange = () => location.reload();
refresh();
