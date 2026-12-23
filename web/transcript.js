import { typeset } from "./dexp.js";

// Pass data through the host's value bridge. Never splice an answer into code
// or keep a pointer into the moving heap between turns.
export function turn({ ctx, wasd }, action, id = null, value = null, now = Math.floor(performance.now())) {
  const pkg = ctx.allocString("WISP");
  const name = "TRANSCRIPT-TURN";
  const fn = ctx.allocString(name);
  try {
    const event = wasd.convert([now, action, id, value]);
    const word = ctx.api.wisp_call_package_function(ctx.heap, pkg, 4, fn, name.length, event) >>> 0;
    if (word === ctx.sys.zap) throw new Error("Transcript driver failed");
    return wasd.convertFromWisp(word);
  } finally {
    ctx.free_0(pkg, fn);
  }
}

const examples = [
  ["Ask a question", `(let ((name (read-string "What's your name?")))
  (text (string-append "Hello, " name "!"))
  (wait-for-button "Continue")
  (string-length name))`],
  ["Nested debugger", `;; Supply (+ 10 (error :second)), then 31.
(+ 1 (error :first))`],
  ["Offer restarts", `(let ((receipt 41))
  (try (+ 1 (error :missing-ack))
    (catch (problem resume)
      (restart-choice "The reply went missing."
        (17 "Use receipt" (call resume receipt))
        (42 "Abandon sum" :stopped)))))`],
  ["Pass an object", `(let ((receipt (vector 41)))
  (present receipt 'receipt)
  (let ((picked (accept 'receipt "Choose a receipt")))
    (list (eq? receipt picked) (+ 1 (vector-get picked 0)))))`],
  ["Two processes", `(spawn-view! "Counter"
  (fn ()
    (let ((n 0))
      (loop (fn ()
        (live! "Ticks" n)
        (pause-ms 500)
        (set! n (+ n 1)))))))
(with-section "Meanwhile"
  (wait-for-button "Finish here")
  :done)`],
];

const primitives = [
  ['(text "Hello")', 'Append a line here. PRINT and WRITE work too.'],
  ['(with-section "Title" …)', 'Nest output for the duration of the body.'],
  ['(live! "Total" n)', 'Update a named value in this place.'],
  ['(present x \'receipt)', 'Keep a selectable object. Omit the type to use TYPE-OF.'],
  ['(accept \'integer "Pick")', 'Wait for a matching object or evaluate a Lisp answer.'],
  ['(offer "Pick" (option 7 "This" x))', 'Show a label and return the original object.'],
  ['(read-string "Name")', 'Wait for plain text.'],
  ['(wait-for-button "Next")', 'Return T on click.'],
  ['(spawn-view! "Job" (fn () …))', 'Start a child process.'],
  ['(pause-ms 500)', 'Sleep without blocking other processes.'],
];

function element(tag, className, text) {
  const node = document.createElement(tag);
  if (className) node.className = className;
  if (text != null) node.textContent = text;
  return node;
}

function button(text, click, className) {
  const node = element("button", className, text);
  node.type = "button";
  node.onclick = () => { if (node.isConnected) click(); };
  return node;
}

export function startTranscript(frame, host, cm, language, printer) {
  document.title = "Transcript · Wisp";
  const style = element("link");
  style.rel = "stylesheet";
  style.href = "./transcript.css";
  document.head.append(style);
  frame.className = "transcript";
  frame.append(document.getElementById("transcript").content.cloneNode(true));
  const $ = selector => frame.querySelector(selector);
  const history = $(".history");
  const images = $("select");
  const nodes = new Map();
  let active, timer, picker;

  const editor = new cm.view.EditorView({
    parent: $("#editor"),
    state: cm.state.EditorState.create({
      extensions: [language, cm.highlight.classHighlightStyle.extension,
        cm.view.EditorView.contentAttributes.of({ "aria-label": "Lisp expression" }),
        cm.view.EditorView.lineWrapping, cm.matchbrackets.bracketMatching(),
        cm.view.placeholder("Write a Lisp expression…"),
        cm.view.keymap.of([{ key: "Mod-Enter", run: submit }, ...cm.commands.defaultKeymap])],
    }),
  });
  if (/Mac|iPhone|iPad/.test(navigator.platform)) $("kbd").textContent = "⌘ ↵";

  function edit(source) {
    editor.dispatch({ changes: { from: 0, to: editor.state.doc.length, insert: source },
      selection: { anchor: source.length } });
    editor.focus();
  }

  function submit() {
    const source = editor.state.doc.toString();
    if (source.trim() && dispatch("run", null, source)) {
      edit("");
      $("#records").lastElementChild.scrollIntoView({ block: "nearest" });
    }
    return true;
  }

  function original(source) {
    const pre = element("pre");
    let cursor = 0;
    cm.highlight.highlightTree(language.language.parser.parse(source),
      cm.highlight.classHighlightStyle.match, (from, to, cls) => {
        pre.append(source.slice(cursor, from), element("span", cls, source.slice(from, to)));
        cursor = to;
      });
    pre.append(source.slice(cursor));
    return pre;
  }

  function code(source, bar) {
    const view = element("div", "listing");
    view.innerHTML = printer.render(source);
    if (!view.firstElementChild?.matches(".wisp")) return [original(source)];
    const raw = original(source);
    raw.hidden = true;
    const toggle = button("Source", () => {
      view.hidden = !view.hidden;
      raw.hidden = !view.hidden;
      toggle.textContent = view.hidden ? "DEXP" : "Source";
    }, "source");
    bar.append(toggle);
    const comment = source.match(/^(?:\s*;[^\n]*\n)+/)?.[0];
    if (comment) view.prepend(element("pre", "cmt-comment", comment.trimEnd()));
    return [view, raw];
  }

  function question(id, kind, label, type) {
    const form = element("form", "question");
    const input = element("input");
    const plain = kind === "input";
    input.placeholder = plain ? "Your answer" : "Lisp expression";
    input.id = `answer-${id}`;
    input.value = active.answers?.get(input.id) ?? "";
    input.autocomplete = "off";
    input.spellcheck = false;
    input.required = !plain;
    const title = element("label", null, label);
    title.htmlFor = input.id;
    if (type) title.append(element("small", null, type));
    const row = element("div", "fields");
    row.append(input, element("button", "send", kind === "restart" ? "Resume" : "Answer"));
    if (kind === "restart") {
      row.append(button("Retry", () => dispatch("retry", id)),
        button("Use nil", () => dispatch("source", id, "nil")));
    }
    form.append(title, row);
    form.onsubmit = event => {
      event.preventDefault();
      if (form.isConnected) dispatch(plain ? "input" : "source", id, input.value);
    };
    if (!plain) {
      const choose = () => { picker = id; targets(); };
      input.onfocus = choose;
      form.append(button("Choose from history", choose, "choose"));
    }
    return form;
  }

  // Each element belongs to one record. Updating a sibling must not recreate
  // a form, move the caret, or close an expanded continuation.
  function create([id, parent, kind, label, detail]) {
    const node = element("div", kind === "restart" ? "restart-prompt" : kind);
    if (kind === "process") {
      const bar = element("header");
      bar.append(element("b", null, `#${id}`), element("span", "status"));
      node.append(bar);
      if (parent) node.append(element("strong", null, label));
      else {
        node.append(...code(label, bar));
        bar.append(button("Edit", () => edit(label)));
      }
      bar.append(button("Stop", () => dispatch("stop", id), "stop"));
    } else if (kind === "condition") {
      const details = element("details");
      const summary = element("summary", null, "Continuation");
      details.append(summary, ...code(detail, summary));
      node.append(element("strong", null, label), details);
    } else if (kind === "section") {
      node.append(element("strong", null, label));
    } else if (kind === "button") {
      node.append(button(label, () => dispatch("click", id), "send"));
    } else if (kind === "decision") {
      node.className = "question";
      const row = element("div", "fields");
      for (const [key, title] of detail) {
        row.append(button(title, () => dispatch("decide", id, key), "send"));
      }
      node.append(element("label", null, label), row);
    } else if (["accept", "input", "restart"].includes(kind)) {
      node.append(question(id, kind, label, detail));
    } else if (kind === "result" || kind === "value") {
      const pick = button(label, () => dispatch("pick", picker, id), "object");
      // Printed strings and opaque objects needn't round-trip. Only group
      // plain collections; the whole presentation is still one pick by ID.
      if (/^[([]/.test(label) && !/["#\\<]/.test(label)) {
        const html = printer.render(label);
        if (!html.startsWith("<pre>")) {
          pick.classList.add("dexp");
          pick.setAttribute("aria-label", label);
          pick.innerHTML = html;
        }
      }
      node.append(pick, element("small", null, detail));
    } else if (kind === "answer" || kind === "live") {
      node.append(element("span", null, label), element("code", null, detail));
    } else node.textContent = label;
    return node;
  }

  function targets() {
    const questions = [...nodes.values()].filter(({ choose }) => choose);
    if (!nodes.get(picker)?.choose) picker = questions.length === 1 ? questions[0].record[0] : null;
    const target = nodes.get(picker)?.record;
    const matches = type => target && (target[4] === null || target[4] === type);
    const available = [...nodes.values()].some(item => item.object && matches(item.record[4]));
    for (const { record: [id, , , , type], choose, object } of nodes.values()) {
      if (choose) {
        choose.textContent = id !== picker ? "Choose from history" : available
          ? "Select a highlighted value or enter an expression."
          : "No matching values yet. Run a form below to produce one.";
        choose.disabled = id === picker;
      }
      if (object) {
        object.disabled = !matches(type);
        object.title = object.disabled ? "" : `Answer “${target[3]}” with this object`;
      }
    }
  }

  function render(records) {
    const seen = new Set();
    for (const record of records) {
      const [id, parent, kind, , detail] = record;
      seen.add(id);
      const old = nodes.get(id);
      if (old?.record[2] === kind) {
        if (kind === "live" && old.record[4] !== detail) old.node.lastChild.textContent = detail;
        old.record = record;
        continue;
      }
      const node = create(record);
      if (old) old.node.replaceWith(node);
      else (parent ? nodes.get(parent).node : $("#records")).append(node);
      const listing = node.querySelector(".listing");
      if (listing) typeset(listing);
      const item = { record, node, choose: node.querySelector(".choose"), object: node.querySelector(".object") };
      if (kind === "process") {
        item.link = button(`#${id}`, () => {
          node.scrollIntoView({ block: "nearest" });
          [...node.querySelectorAll("input, .send")].find(n => n.closest(".process") === node)?.focus();
        });
        $("#processes").append(item.link);
      }
      nodes.set(id, item);
    }
    for (const [id, item] of nodes) {
      if (!seen.has(id)) {
        item.node.remove();
        item.link?.remove();
        nodes.delete(id);
      }
    }
    let waiting = 0, running = 0, finished = 0;
    for (const { node, link, record: [id, , , label, state] } of nodes.values()) {
      if (!link) continue;
      const blocked = [...node.querySelectorAll("form, .send")].some(n => n.closest(".process") === node);
      const status = blocked ? "waiting" : state;
      if (blocked) waiting++;
      else if (state === "running") running++;
      else finished++;
      if (link.dataset.state !== status) {
        node.dataset.state = link.dataset.state = status;
        node.querySelector(".status").textContent = status;
        node.querySelector(".stop").hidden = state !== "running";
        const first = label.trim().split("\n").find(x => x.trim() && !x.trimStart().startsWith(";"));
        link.replaceChildren(element("b", null, `#${id}`), element("span", null, first ?? label), element("small", null, status));
      }
    }
    $("#counts").textContent = `${waiting} waiting   /   ${running} running   /   ${finished} finished`;
    $("#clear").disabled = !finished;
    $("#empty").hidden = nodes.size > 0;
    $("#hint").textContent = waiting ? "Run another form while you wait." : "New process";
    targets();
  }

  function dispatch(action, id, value) {
    clearTimeout(timer);
    const error = $("[role=alert]");
    try {
      const atEnd = history.scrollHeight - history.scrollTop - history.clientHeight < 8;
      const [delay, records] = turn(active, action, id, value);
      if (records) render(records);
      if (records && atEnd) history.scrollTop = history.scrollHeight;
      if (delay !== null) timer = setTimeout(() => dispatch("tick"), delay);
      error.hidden = true;
      return true;
    } catch (e) {
      error.textContent = e.message;
      error.hidden = false;
      console.error(e);
      return false;
    }
  }

  function select(id) {
    if (active) {
      active.draft = editor.state.doc.toString();
      active.answers = new Map([...history.querySelectorAll("input")].map(n => [n.id, n.value]));
      active.picker = picker;
    }
    host.activeSystemId = id;
    active = host.systems.get(id);
    images.value = String(id);
    render([]);
    picker = active.picker;
    edit(active.draft || "");
    dispatch("view");
    active.answers = null;
  }

  for (const [name, source] of examples) $("#examples").append(button(name, () => edit(source)));
  for (const [form, doc] of primitives) $("dl").append(element("dt", null, form), element("dd", null, doc));
  images.add(new Option("Image 1", host.activeSystemId));
  images.onchange = () => select(Number(images.value));
  $("#fork").onclick = async () => {
    images.disabled = $("#fork").disabled = true;
    try {
      const { id, parentId } = await host.fork();
      images.add(new Option(`Image ${id} ← ${parentId}`, id));
      select(id);
    } catch (error) {
      $("[role=alert]").textContent = `Cannot fork this image: ${error.message}`;
      $("[role=alert]").hidden = false;
    } finally {
      images.disabled = $("#fork").disabled = false;
    }
  };
  $("#run").onclick = submit;
  $("#clear").onclick = () => dispatch("clear");
  select(host.activeSystemId);
  dispatch("run", null, `(let ((scores '(8 13 20)))
  (apply #'+ scores))`);
  dispatch("run", null, `(+ 1 (accept 'integer "Which number should I increment?"))`);
}
