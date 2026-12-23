import { inks, title } from "./print.mjs";

const $ = id => document.getElementById(id);
let token = location.hash.slice(1), current, loading = false;
const role = () => Number(token.split(".")[1]);
function notice(message) {
  $("notice").hidden = !message;
  $("notice").textContent = message;
}

async function request(path, data) {
  const response = await fetch(path, {
    method: data ? "POST" : "GET", headers: { "X-Wisp-Room": token, "X-Wisp-Action": "turn" },
    body: JSON.stringify(data),
  });
  if (response.status === 409) throw new Error("That question has closed. Check the journal for the winning answer.");
  if (!response.ok) throw new Error("Could not open this room. Check the invitation or start another edition.");
  return path === "/print" ? response.blob() : response.json();
}

async function act(path, data) {
  const controls = $(data.topic === 1 ? "plates" : data.topic === 2 ? "inks" : "actions");
  controls.inert = true;
  try {
    notice("");
    if (path === "/answer") {
      // Reuse this submission ID even if a reply goes missing.
      while ((await request(path, data)).outcome === "pending") {
        await new Promise(r => setTimeout(r, 200));
        if ((await request("/room")).paused) break;
      }
    } else await request(path, data);
  } catch (error) { notice(error.message); }
  finally { controls.inert = false; refresh(); }
}

function button(parent, text, click) {
  const b = document.createElement("button");
  b.textContent = text;
  b.onclick = click;
  parent.append(b);
  return b;
}

function preview(plate, ink) {
  const path = `/proof/${plate}/${ink}`;
  if ($("art").getAttribute("src") !== path) $("art").src = path;
  $("caption").textContent = `${title(plate)} / ${inks[ink - 1]}`;
  $("medium").textContent = "Preview";
}

function desk(state, topic, selected, container, link) {
  const q = state.questions.find(q => q.topic === topic);
  const name = choice => topic === 1 ? title(choice) : inks[choice - 1];
  container.replaceChildren();
  link.hidden = !q || !state.links;
  if (!link.hidden) link.onclick = async () => {
    const url = new URL(location.href);
    url.hash = state.links[topic - 1];
    try {
      await navigator.clipboard.writeText(url.href);
      const label = link.textContent;
      link.textContent = "Link copied";
      link.disabled = true;
      setTimeout(() => { link.textContent = label; link.disabled = false; }, 1600);
    } catch { window.prompt("Copy invitation", url.href); }
  };
  if (!q) {
    const label = document.createElement("small");
    label.textContent = selected ? `${name(selected)} · saved` : state.state === "done" ? "Closed" : "Waiting for the other desk";
    container.append(label);
    return;
  }
  for (const choice of q.choices) {
    const data = { topic, wait: q.id, choice, event: crypto.randomUUID() };
    const b = button(container, name(choice), () => act("/answer", data));
    if (topic === 2) b.style.setProperty("--color", ["#dc512f", "#e5a22b", "#50538e"][choice - 1]);
    const [plate, ink] = state.display;
    b.onpointerenter = b.onfocus = () => preview(topic === 1 ? choice : plate || 1493, topic === 2 ? choice : ink || 1);
    b.onpointerleave = b.onblur = () => {
      if (!container.inert && b.isConnected) preview(plate || 1493, ink || 1);
    };
  }
}

async function render(state) {
  const [plate, ink, number, starts] = state.display;
  const order = state.effects[0], done = state.state === "done";
  const print = number && URL.createObjectURL(await request("/print"));
  $("role").textContent = ["Editor", "Picture desk", "Ink desk"][role()];
  $("deadline").textContent = state.due ? `Closes ${new Date(state.due).toLocaleString(undefined, { dateStyle: "medium", timeStyle: "short" })}` : "";
  $("status").textContent = state.paused ? "Worker paused" : state.state === "failed" ? "Room failed" :
    number ? `Print № ${number}` : done ? "Edition closed" : order ? "At the press" :
    plate && ink ? "Drawing plate" : plate ? "Awaiting ink" : ink ? "Awaiting picture" : "Two desks open";
  $("status").dataset.stage = done ? 2 : 0;
  $("description").textContent = number ? "Both answers are in. The editor filed the press receipt and all three processes finished." :
    done ? (plate && ink ? "The editor stopped without a receipt." : "The deadline passed before both desks answered.") :
    order?.status === "uncertain" ? "No receipt came back. The editor can check with the press again or stop." :
    order ? "Both answers are saved. Waiting for the press receipt." :
    state.links ? "Choose below or send a desk link to a collaborator. Each decision is final. The press runs when both desks answer." :
    state.questions.length ? "Your link lets you answer for this desk. Choose once. The editor will print when both desks have answered." :
    "Your answer is saved. You can close this page and come back for the print.";
  desk(state, 1, plate, $("plates"), $("picture"));
  desk(state, 2, ink, $("inks"), $("ink"));
  preview(plate || 1493, ink || 1);
  $("action").hidden = !number;
  if (number) {
    $("action").href = $("art").src = print;
    $("action").download = `night-edition-${number}.svg`;
    $("medium").textContent = `Print № ${number}`;
  }
  $("actions").replaceChildren();
  if (state.links && state.paused) button($("actions"), "Resume worker", () => act("/resume", {}));
  if (state.links && order?.status === "uncertain") {
    for (const [decision, label] of [["retry", "Check press again"], ["stop", "Stop"]])
      button($("actions"), label, () => act("/resolve", { ...order, decision }));
  }
  $("count").textContent = `${starts} editor start${starts === 1 ? "" : "s"}`;
  const log = document.querySelector("ol");
  log.replaceChildren();
  for (const { seq, display: [p, i, n], tasks, bytes, ordered } of state.history) {
    const row = document.createElement("li"), note = document.createElement("small");
    row.textContent = !seq ? "Two questions opened" : n ? `Receipt № ${n} filed` : !tasks ? "Edition closed" :
      ordered ? `${title(p)} in ${inks[i - 1]} queued for printing` : p && i ? "Drawing plate" : `${p ? title(p) : inks[i - 1]} chosen`;
    note.textContent = `Tape ${seq} · ${(bytes / 1024).toFixed(1)} KiB · ${tasks} live ${tasks === 1 ? "process" : "processes"}`;
    row.append(note);
    log.append(row);
  }
  document.querySelector("main").hidden = false;
}

async function refresh() {
  if (loading || !token || current?.state === "done") return;
  loading = true;
  try {
    const state = await request("/room");
    if (JSON.stringify(state) !== JSON.stringify(current)) await render(state);
    current = state;
  } catch (error) { notice(error.message); }
  finally { loading = false; }
}

async function start() {
  $("new").disabled = true;
  try {
    const next = await request("/new", {});
    if (token) location.hash = next.token;
    else {
      token = next.token;
      history.replaceState(null, "", `#${token}`);
      await refresh();
    }
  } catch (e) { notice(e.message); }
  finally { $("new").disabled = false; }
}

$("new").onclick = start;
window.onhashchange = () => location.reload();
if (token) refresh(); else start();
setInterval(() => { if (!document.hidden) refresh(); }, 1200);
