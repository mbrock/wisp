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

function judgmentNote({ jev, options }) {
  const box = node("div", "", "judgment");
  if (!jev.probabilities) {
    box.textContent = "No usable reply from Jev. The desk won’t retry automatically.";
    return box;
  }
  const percent = p => `${Math.round(p * 100)}%`;
  box.append(node("strong", jev.accepted ? `Jev chose “${options[jev.index]}”` : "Jev deferred to you"),
    node("div", jev.guidance || "Based on the original inquiry"));
  for (const [i, option] of options.entries()) {
    const line = node("div", "", "score");
    const bar = node("span");
    bar.style.width = percent(jev.probabilities[i]);
    line.append(bar, node("span", option), node("span", percent(jev.probabilities[i])));
    box.append(line);
  }
  box.append(node("div", `Evidence for a preference: ${percent(jev.support)} · ${jev.ms} ms`, "meta"));
  return box;
}

function handlerEditor(form, input, { options, policy }) {
  const examples = {
    "Every other": `(let ((turn 0))
  (fn (question options)
    (set! turn (+ turn 1))
    (when (eq? (mod turn 2) 1)
      (head options))))`,
    "Match text": `(fn (question options)
  (let ((hits (filter options
                (fn (s) (string-search s "Extra" 0)))))
    (when (eq? (length hits) 1) (head hits))))`,
    "Always second": `(fn (question options)
  (second options))`,
  };
  form.className = "handler";
  input.spellcheck = false;
  input.autocapitalize = "off";
  input.value = policy?.source ?? examples["Every other"];
  const list = node("ol"), presets = node("div", "", "presets");
  for (const option of options) list.append(node("li", option));
  for (const [name, source] of Object.entries(examples)) {
    presets.append(button(name, () => { input.value = source; input.oninput(); input.focus(); }, ""));
  }
  input.oninput = () => {
    for (const preset of presets.children) preset.setAttribute("aria-pressed", input.value === examples[preset.textContent]);
  };
  input.oninput();
  form.append(node("strong", "Wisp decision handler"), list, presets, input,
    node("div", "Return an option to resume, or nil to pass the choice back to you. The handler remembers its state until this program ends or you replace it.", "fine"));
}

function entry(row, rows) {
  const { step, kind, receipt, ref } = row;
  const scout = kind === "model" ? ref : rows[ref - 1]?.ref && ["read", "search", "code"].includes(kind);
  const details = node("details", "", scout ? "entry scout" : "entry");
  const title = node("summary");
  const args = receipt?.args || {};
  const calls = row.choice?.calls ?? receipt?.calls;
  const count = calls?.length;
  const label = { code: "Wisp program", read: `Read ${args.file}:${args.line}`, search: `Search “${args.query}”`,
    ask: "Question for you", delegate: "Consult a scout", finish: scout ? "Scout report" : "Draft brief",
    choose: `${{ jev: "Jev", wisp: "Wisp handler" }[receipt?.by] ?? "You"} chose “${receipt?.text}”`,
    approve: "You approved", answer: "Your answer", revise: "Your revision request", saved: "Saved brief" }[receipt?.action]
    || { read: "Source excerpt", search: "Search results", model: "Model request", ask: "Awaiting answer",
      code: !receipt ? "Run in sandbox" : `${receipt.failed ? "Error" : "Result"} · ${count} ${rows[step - 2]?.choice ? "new " : ""}read${count === 1 ? "" : "s"}`,
      choice: "Program suspended", review: "Review", save: "Save brief", done: "Completed" }[kind];
  title.append(node("span", pad(step), "meta"), node("span", (scout ? "Scout · " : "") + label));
  details.append(title);
  const text = row.choice?.question || receipt?.text || args.source || args.question || args.text;
  if (text) details.append(node(receipt?.action === "result" || args.source ? "pre" : "p", text));
  const policy = row.choice?.policy;
  if (policy) {
    const result = row.state === "handling" ? "Running" : policy.error ??
      `${receipt?.by === "wisp" ? "Answered" : "Passed"} · ${policy.bytes.toLocaleString()} bytes saved`;
    details.append(node("p", `Wisp handler · ${result}`, "meta"), node("pre", policy.source));
  }
  if (row.choice?.jev && row.state !== "judging") details.append(judgmentNote(row.choice));
  if (row.choice?.locals) details.append(node("pre", row.choice.locals.trimEnd()));
  if (count) {
    const reads = node("details", "", "reads");
    reads.append(node("summary", "Library reads"));
    for (const call of calls) {
      reads.append(node("div", call.request.join(" · ")), node("div", `${call.rows} rows · ${call.bytes} bytes`, "meta"));
    }
    details.append(reads);
  }
  details.append(node("p", `PID ${row.pid} · ${row.bytes.toLocaleString()} bytes` +
    (row.attempt ? ` · attempt ${row.attempt}` : ""), "meta info"));
  const controls = node("div", "", "buttons");
  const output = node("pre");
  output.hidden = true;
  controls.append(button(row.choice ? "Inspect agent in Wasm" : "Inspect in Wasm", () => inspect(row, output)),
    button(row.choice ? "Get agent tape" : "Get tape", async () => download(`step-${step}.tape`, await (await api(`tape/${step}`)).blob())));
  if (["review", "ask", "choice"].includes(kind) && row.state !== kind) controls.append(...forkButtons(row));
  details.append(controls, output);
  return details;
}

// Sol often compares measurements in tables. Keep all model text inert.
function brief(copy, text) {
  function inline(parent, line) {
    for (const part of line.split(/(`[^`\n]+`|\*\*[^*\n]+\*\*)/)) {
      if (/^`.+`$/.test(part)) parent.append(node("code", part.slice(1, -1)));
      else if (/^\*\*.+\*\*$/.test(part)) parent.append(node("strong", part.slice(2, -2)));
      else parent.append(part);
    }
  }
  for (const paragraph of text.split(/\n\n+/)) {
    const lines = paragraph.split("\n");
    if (lines.every(line => /^\|.*\|$/.test(line)) && /^\|(?: *:?-+:? *\|)+$/.test(lines[1])) {
      const table = node("table");
      for (const [i, line] of lines.entries()) {
        if (i === 1) continue;
        const row = table.insertRow();
        for (const field of line.slice(1, -1).split("|")) {
          const cell = node(i === 0 ? "th" : "td");
          inline(cell, field.trim());
          row.append(cell);
        }
      }
      copy.append(table);
    } else {
      const p = node("p");
      inline(p, paragraph);
      copy.append(p);
    }
  }
}

function showPaper(rows) {
  const current = rows.at(-1), { step, state, attempt, ref } = current;
  const answer = async (action, text, index) => {
    await api("answer", { step, attempt, action, text, index });
    await refresh();
  };
  const article = node("article"), label = node("div", "", "label"), copy = node("div", "", "copy");
  const controls = node("div", "", "buttons"), tools = node("div", "", "utilities");
  article.append(label, copy, controls);
  $("paper").replaceChildren(article, tools);
  const showForm = action => {
    const form = node("form"), input = node("textarea");
    const jev = action === "jev", handler = action === "handler";
    input.placeholder = { revise: "What should change?", answer: "Your answer…", handler: "Wisp decision handler",
      jev: "What matters here? Leave blank to use the original inquiry." }[action];
    input.setAttribute("aria-label", jev ? "Guidance for Jev" : input.placeholder);
    input.maxLength = jev ? 500 : handler ? 3000 : 2000;
    input.required = !jev;
    const send = node("button", { revise: "Send feedback", answer: "Send answer", jev: "Let Jev decide", handler: "Run handler" }[action], "primary");
    form.onsubmit = event => {
      event.preventDefault();
      if (handler && new TextEncoder().encode(input.value).length > 3000) return message("The handler must fit in 3,000 UTF-8 bytes.");
      if (jev || input.value.trim()) submit(send, () => answer(action, input.value.trim()));
    };
    if (jev) form.append(node("div", "TypeSafe gets the question, options and your guidance or original inquiry. A clear match resumes the program. Otherwise you decide.", "fine"));
    if (handler) handlerEditor(form, input, current.choice);
    else form.append(input);
    form.append(send);
    if (action !== "answer") form.append(button("Back", () => { form.remove(); controls.hidden = false; }, ""));
    controls.after(form);
    controls.hidden = true;
    if (action !== "answer") input.focus();
  };
  const status = { review: "Ready for review", ask: "Waiting for you", choice: "Program suspended", uncertain: "Unconfirmed call",
    judging: "Asking Jev", handling: "Running Wisp handler", cancelled: "Stopped", done: "Saved", paused: "Worker paused" }[state];
  const saving = current.kind === "save" || current.receipt?.action === "approve";
  $("status").textContent = status ?? (saving ? "Saving" : "Researching");
  const source = rows[ref - 1]?.receipt;
  if (state === "review" || state === "done" || (saving && !status)) {
    label.textContent = state === "done" ? "Saved to this desk" : saving ? "Saving your brief" :
      `Draft ${rows.filter(r => r.kind === "review").length} · For your review`;
    const text = state === "done" ? source.text : source.args.text;
    brief(copy, text);
    if (state === "review") {
      controls.append(button("Approve & save", () => answer("approve"), "primary"));
      if (current.remaining) controls.append(button("Request revision", () => showForm("revise"), ""));
    } else if (state === "done") controls.append(button("Download brief", () => download("brief.txt", new Blob([text])), "primary"));
  } else if (["choice", "judging", "handling"].includes(state)) {
    const { question, options, locals, bytes, canAskJev, jev, policy } = current.choice;
    label.textContent = `Inside the Wisp program · ${bytes.toLocaleString()} bytes saved`;
    copy.textContent = question;
    if (state !== "choice") {
      controls.append(node("span", `${state === "judging" ? "Waiting for Jev" : "Running your handler"}. Your program is still suspended.`, "fine"));
    } else {
      if (policy) {
        const note = node("div", "", "policy-note");
        note.append(node("strong", policy.error ? "The handler stopped" : "Your handler passed this choice to you"),
          node("div", policy.error ?? "It will run again on the next choice in this program."),
          button("Remove handler", () => answer("detach")));
        controls.before(note);
      }
      if (jev) controls.before(judgmentNote(current.choice));
      const choices = node("div", "", "buttons choices");
      for (const [index, option] of options.entries())
        choices.append(button(option, () => answer("choose", undefined, index), "primary"));
      controls.append(choices);
      if (canAskJev) controls.append(button("Ask Jev…", () => showForm("jev"), ""));
      controls.append(button(policy ? "Edit handler…" : "Wisp handler…", () => showForm("handler"), ""));
      controls.append(node("p", "Pick a value to resume, or fork here to try another path.", "fine"));
    }
    if (locals) article.append(node("div", "Local bindings at choose", "label"), node("pre", locals.trimEnd()));
  } else if (state === "ask") {
    label.textContent = "A question from the agent";
    copy.textContent = source.args.question;
    showForm("answer");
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
  if (["ask", "review", "choice"].includes(state)) tools.append(...forkButtons(current));
  if (["ask", "review", "choice", "handling", "judging", "calling", "uncertain"].includes(state) || (current.kind === "code" && state === "ready"))
    tools.append(button("Stop inquiry", () => answer("cancel")));
  const program = rows.findLast(r => r.receipt?.action === "code");
  if (program) {
    const result = rows.find(r => r.kind === "code" && r.ref === program.step)?.receipt;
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
    delay = ["ready", "calling", "handling", "judging", "received"].includes(last.state) ? 700 : 3000;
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
    const calls = rows.reduce((n, r) => n + (r.choice ? Number(!!r.choice.jev) : r.attempt), 0);
    const reads = rows.reduce((n, r) => n + (r.choice?.calls.length ?? r.receipt?.calls?.length ?? 0), 0);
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
