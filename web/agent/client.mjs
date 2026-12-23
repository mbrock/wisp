import { tapeReader } from "./press/fork.mjs";

const $ = id => document.getElementById(id);
const job = location.hash.slice(1);
const recent = JSON.parse(localStorage.getItem("fieldwork") || "[]");
const pad = n => String(n).padStart(2, "0");
const node = (tag, text = "", className = "") => Object.assign(document.createElement(tag), { textContent: text, className });
const message = text => { $("error").textContent = text; $("error").hidden = !text; };
const button = (label, action, style = "small") => {
  const b = node("button", label, style);
  b.type = "button";
  b.onclick = () => submit(b, action);
  return b;
};
async function submit(button, action) {
  button.disabled = true;
  message("");
  try { await action(); }
  catch (error) { message(error.message); }
  finally { button.disabled = false; }
}

async function api(path, data, id = job) {
  const headers = { "X-Wisp-Job": id };
  if (path === "job" && version) headers["If-None-Match"] = version;
  const response = await fetch(`/${path}`, { headers, method: data ? "POST" : "GET", body: JSON.stringify(data) });
  if (response.status === 304) return response;
  if (response.status === 409) throw new Error("This wait has already changed. Check the latest transcript.");
  if (response.status === 404) throw new Error("This inquiry isn’t on this server.");
  if (!response.ok) throw new Error(`The desk returned ${response.status}. Reload to check its state.`);
  return response;
}

function download(name, blob) {
  const link = node("a");
  link.href = URL.createObjectURL(blob);
  link.download = name;
  link.click();
  setTimeout(() => URL.revokeObjectURL(link.href), 10000);
}

function home() {
  $("home").hidden = false;
  const svg = $("map");
  for (let i = 0; i < 22; i++) {
    const ring = document.createElementNS(svg.namespaceURI, "polygon");
    const points = [];
    for (let j = 0; j < 150; j++) {
      const t = 2 * Math.PI * j / 150;
      const r = (i + 3) * (1 + .18 * Math.sin(3*t + i*.09) + .07 * Math.cos(6*t));
      points.push(`${205 + 5.6*r*Math.cos(t) + 1.5*r*Math.sin(t)},${109 + 3.3*r*Math.sin(t)}`);
    }
    ring.setAttribute("points", points.join(" "));
    ring.setAttribute("fill", "none");
    ring.setAttribute("stroke", i === 7 ? "#b4421f" : "currentColor");
    ring.setAttribute("stroke-width", i === 7 ? "3" : "1");
    svg.append(ring);
  }
  for (const item of $("examples").children) item.onclick = () => {
    $("goal").value = item.textContent;
    if (item.hasAttribute("data-code")) $("code-mode").checked = true;
    $("goal").focus();
  };
  const id = crypto.randomUUID();
  $("start").onsubmit = event => {
    event.preventDefault();
    const goal = $("goal").value.trim();
    if (!goal) return;
    submit($("start").querySelector("button"), async () => {
      try { await api("start", { goal, codeMode: $("code-mode").checked }, id); }
      catch (error) {
        // A lost HTTP response must not start another paid investigation.
        if (!await api("job", undefined, id).catch(() => null)) throw error;
      }
      location.hash = id;
    });
  };
  for (const item of recent) {
    $("recent").hidden = false;
    const a = node("a", `${item.id.slice(0, 6)} · ${item.goal}`);
    a.href = `#${item.id}`;
    $("recent").append(a);
  }
}

function forkButtons({ step }) {
  return [button("Fork here", async () => {
    // Never send an answer to the original while navigation is pending.
    $("work").inert = true;
    try {
      const fork = await (await api("fork", { step })).json();
      location.hash = fork.job;
    } catch (error) {
      $("work").inert = false;
      throw error;
    }
  }), button("Download agent", async () => {
    const bundle = await api(`bundle/${step}`);
    download(`fieldwork-${step}.wisp.gz`, await bundle.blob());
  })];
}

let reader;
async function inspect(row, output) {
  reader ??= WebAssembly.compileStreaming(fetch("/wisp.wasm")).then(tapeReader);
  const tape = await (await api(`tape/${row.step}`)).arrayBuffer();
  const evaluate = await reader;
  const count = evaluate(tape, "(length (parked-tasks *desk*))");
  const lines = [`Wasm · ${count} parked ${count === 1 ? "task" : "tasks"}`];
  if (count) lines.push(evaluate(tape, "(print-to-string (map #'task-view (deck-tasks *desk*)))"));
  if (row.kind === "review") {
    const save = evaluate(tape, `(resume-desk :approve ${row.step})`);
    lines.push(`Approve → save draft ${save[1]}`);
    if (row.remaining) {
      const next = evaluate(tape, `(resume-desk :revise ${row.step})`);
      lines.push(`Revise → model, ${next[2]} calls left`);
    }
    lines.push("Local previews only. No I/O.");
  }
  output.textContent = lines.join("\n");
  output.hidden = false;
  output.scrollIntoView({ block: "nearest" });
}

function entry(row, rows) {
  const { step, kind, receipt, ref } = row;
  const scout = kind === "model" ? ref : rows[ref - 1]?.ref && ["read", "search", "code"].includes(kind);
  const details = node("details", "", scout ? "entry scout" : "entry");
  const title = node("summary");
  const args = receipt?.args || {};
  const count = receipt?.calls?.length;
  const label = { code: "Wisp program", read: `Read ${args.file}:${args.line}`, search: `Search “${args.query}”`,
    ask: "Question for you", delegate: "Consult a scout", finish: scout ? "Scout report" : "Draft brief",
    approve: "You approved", answer: "Your answer", revise: "Your revision request", saved: "Saved brief" }[receipt?.action]
    || { read: "Source excerpt", search: "Search results", model: "Model request", ask: "Awaiting answer",
      code: !receipt ? "Run in sandbox" : `${receipt.failed ? "Error" : "Result"} · ${count} read${count === 1 ? "" : "s"}`,
      review: "Review", save: "Save brief", done: "Completed" }[kind];
  title.append(node("span", pad(step), "meta"), node("span", (scout ? "Scout · " : "") + label));
  details.append(title);
  const text = receipt?.text || args.source || args.question || args.text;
  if (text) details.append(node(receipt?.action === "result" || args.source ? "pre" : "p", text));
  if (count) {
    const reads = node("details", "", "reads");
    reads.append(node("summary", "Library reads"));
    for (const call of receipt.calls) {
      reads.append(node("div", call.request.join(" · ")), node("div", `${call.rows} rows · ${call.bytes} bytes`, "meta"));
    }
    details.append(reads);
  }
  details.append(node("p", `PID ${row.pid} · ${row.bytes.toLocaleString()} bytes` +
    (row.attempt ? ` · attempt ${row.attempt}` : ""), "meta info"));
  const controls = node("div", "", "buttons");
  const output = node("pre");
  output.hidden = true;
  controls.append(button("Inspect in Wasm", () => inspect(row, output)),
    button("Get tape", async () => download(`step-${step}.tape`, await (await api(`tape/${step}`)).blob())));
  if (["review", "ask"].includes(kind) && row.state !== kind) controls.append(...forkButtons(row));
  details.append(controls, output);
  return details;
}

function showPaper(rows) {
  const current = rows.at(-1), { step, state, attempt, ref } = current;
  const answer = async (action, text) => {
    await api("answer", { step, attempt, action, text });
    await refresh();
  };
  const article = node("article"), label = node("div", "", "label"), copy = node("div", "", "copy");
  const controls = node("div", "", "buttons"), tools = node("div", "", "utilities");
  article.append(label, copy, controls);
  $("paper").replaceChildren(article, tools);
  const showForm = revision => {
    const form = node("form"), input = node("textarea");
    input.placeholder = revision ? "What should change?" : "Your answer…";
    input.setAttribute("aria-label", input.placeholder);
    input.maxLength = 2000;
    input.required = true;
    const send = node("button", revision ? "Send feedback" : "Send answer", "primary");
    form.onsubmit = event => {
      event.preventDefault();
      if (input.value.trim()) submit(send, () => answer(revision ? "revise" : "answer", input.value.trim()));
    };
    form.append(input, send);
    if (revision) form.append(button("Back", () => { form.remove(); controls.hidden = false; }, ""));
    article.append(form);
    controls.hidden = true;
    if (revision) input.focus();
  };
  const status = { review: "Ready for review", ask: "Waiting for you", uncertain: "Unconfirmed call",
    cancelled: "Stopped", done: "Saved", paused: "Worker paused" }[state];
  const saving = current.kind === "save" || current.receipt?.action === "approve";
  $("status").textContent = status ?? (saving ? "Saving" : "Researching");
  const source = rows[ref - 1]?.receipt;
  if (state === "review" || state === "done" || (saving && !status)) {
    label.textContent = state === "done" ? "Saved to this desk" : saving ? "Saving your brief" :
      `Draft ${rows.filter(r => r.kind === "review").length} · For your review`;
    const text = state === "done" ? source.text : source.args.text;
    for (const [i, part] of text.split("`").entries()) copy.append(i % 2 ? node("code", part) : part);
    if (state === "review") {
      controls.append(button("Approve & save", () => answer("approve"), "primary"));
      if (current.remaining) controls.append(button("Request revision", () => showForm(true), ""));
    } else if (state === "done") controls.append(button("Download brief", () => download("brief.txt", new Blob([text])), "primary"));
  } else if (state === "ask") {
    label.textContent = "A question from the agent";
    copy.textContent = source.args.question;
    showForm(false);
  } else if (state === "uncertain") {
    label.textContent = "No usable model receipt";
    copy.textContent = "The provider may have processed this request. Retrying sends the same input and may incur another charge.";
    controls.append(button("Retry model call", () => answer("retry"), "primary"));
  } else if (state === "paused") {
    label.textContent = "Checkpoint preserved";
    copy.textContent = "The worker could not advance. Check the server log, then resume from the last checkpoint.";
    controls.append(button("Resume", () => answer("resume"), "primary"));
  } else if (state === "cancelled") {
    label.textContent = "Inquiry stopped";
    copy.textContent = "The transcript is still available. No brief was saved.";
  } else {
    label.textContent = `Checkpoint ${pad(step)} · ${current.kind === "model" && ref ? "Scout" : "Researcher"}`;
    copy.textContent = (current.kind === "model" && source?.args.question)
      || "Checking the library. You can close this tab and come back to the same link.";
  }
  if (["ask", "review"].includes(state)) tools.append(...forkButtons(current));
  if (["ask", "review", "calling", "uncertain"].includes(state) || (current.kind === "code" && state === "ready"))
    tools.append(button("Stop inquiry", () => answer("cancel")));
  const program = rows.findLast(r => r.receipt?.action === "code");
  if (program) {
    const result = rows[program.step]?.receipt;
    const section = node("section", "", "program");
    section.append(node("div", `Wisp program · Step ${pad(program.step)}`, "label"), node("pre", program.receipt.args.source));
    if (result) section.append(node("div", result.failed ? "Sandbox error" : "Returned to the model", "label"), node("pre", result.text));
    $("paper").append(section);
  }
}

let version, timer, epoch = 0, delay = 3000;
async function refresh() {
  clearTimeout(timer);
  const generation = ++epoch;
  try {
    const response = await api("job");
    if (generation !== epoch) return;
    message("");
    if (response.status === 304) {
      timer = setTimeout(refresh, delay);
      return;
    }
    const { goal, rows, codeMode } = await response.json();
    if (generation !== epoch) return;
    const last = rows.at(-1);
    delay = ["ready", "calling", "received"].includes(last.state) ? 700 : 3000;
    if (!version) {
      $("work").hidden = $("new").hidden = false;
      $("question").textContent = goal;
      $("identity").textContent = `${codeMode ? "Code Mode" : "Inquiry"} / ${job.slice(0, 6)}`;
      localStorage.setItem("fieldwork", JSON.stringify([{ id: job, goal }, ...recent.filter(r => r.id !== job)].slice(0, 16)));
    }
    const log = $("log");
    const follow = !log.querySelector("[open]") && log.scrollHeight - log.scrollTop - log.clientHeight < 70;
    log.lastElementChild?.remove();
    for (const row of rows.slice(log.childElementCount)) log.append(entry(row, rows));
    if (follow) log.scrollTop = log.scrollHeight;
    const calls = rows.reduce((n, r) => n + r.attempt, 0);
    const reads = rows.reduce((n, r) => n + (r.receipt?.calls?.length ?? 0), 0);
    $("metrics").textContent = `${rows.length} checkpoint${rows.length === 1 ? "" : "s"} · ${calls} model call${calls === 1 ? "" : "s"}` +
      (codeMode ? ` · ${reads} read${reads === 1 ? "" : "s"}` : "");
    showPaper(rows);
    version = response.headers.get("ETag");
    if (["done", "cancelled"].includes(last.state)) return;
  } catch (error) { message(error.message); }
  if (generation === epoch) timer = setTimeout(refresh, delay);
}

window.onhashchange = () => location.reload();
if (job) refresh(); else home();
