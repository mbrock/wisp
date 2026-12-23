// DEXP's DOM is the editor's program. Never wrap, move or replace its forms.
// A selection is transparent to scope, even when it spans several operands.
function forms(node) {
  return Array.from(node.children).flatMap(child =>
    child.matches(".cursor") ? forms(child) : child.matches(".value") ? [child] : []);
}

function name(node) {
  return node?.dataset.packageName === "WISP" ? node.dataset.symbolName : undefined;
}

function describe(root, bindings) {
  const groups = new WeakMap();
  function bind(node, env) {
    const id = name(node);
    if (!id || id.startsWith("&")) return;
    node.dataset.role = "binding";
    const group = [node];
    groups.set(node, group);
    env.set(id, group);
  }
  function visit(node, env) {
    const group = env.get(name(node));
    if (group) {
      group.push(node);
      groups.set(node, group);
      node.dataset.role = "use";
    }
    if (!node.matches(".list")) return;
    const [op, arg, ...body] = forms(node);
    const callee = name(op);
    if (!op || callee === "QUOTE" || callee === "BACKQUOTE") return;
    if (callee) op.dataset.role = ["PERFORM!", "ACCEPT", "OFFER", "RESTART-CHOICE", "CHOOSE"].includes(callee) ? "effect" : "call";
    else visit(op, env);
    if (!arg) return;
    if (callee === "LET" || callee === "LET*") {
      const local = new Map(env);
      arg.dataset.role = "bindings";
      for (const pair of forms(arg)) {
        const [key, value] = forms(pair);
        if (value) visit(value, callee === "LET" ? env : local);
        bind(key, local);
      }
      env = local;
    } else if (callee === "FN" || callee === "CATCH" || callee === "DEFUN" || callee === "DEFMACRO") {
      env = new Map(env);
      const named = callee === "DEFUN" || callee === "DEFMACRO";
      if (named) arg.dataset.role = "definition";
      const params = named ? body.shift() : arg;
      if (params) for (const param of forms(params)) bind(param, env);
    } else if (callee === "COND") {
      for (const clause of [arg, ...body]) for (const expr of forms(clause)) visit(expr, env);
      return;
    } else {
      visit(arg, env);
    }
    for (const expr of body) visit(expr, env);
  }
  for (const node of root.querySelectorAll("[data-role]")) {
    delete node.dataset.role;
    node.removeAttribute("data-lit");
  }
  for (const expr of forms(root)) visit(expr, new Map(bindings.map(id => [id, []])));
  return groups;
}

// Zoot's choice of layouts, adapted to rectangular boxes. A parent only
// needs a child's width and height, never the end column of its last line.
function frontier(plans) {
  plans.sort((a, b) => a.height - b.height || a.width - b.width);
  const keep = [];
  for (const plan of plans) {
    if (!keep.length || plan.width < keep.at(-1).width) keep.push(plan);
  }
  // Bound combinations on deeply nested calls, keeping both extremes.
  if (keep.length <= 12) return keep;
  const stride = Math.ceil(keep.length / 11);
  return keep.filter((_, i) => i % stride === 0 || i === keep.length - 1);
}

function layout(root) {
  const style = getComputedStyle(root);
  const width = root.clientWidth - parseFloat(style.paddingLeft) - parseFloat(style.paddingRight);
  if (width <= 0) return;
  const em = parseFloat(style.fontSize);
  const gap = em * .46, sides = 2 + em * .76;
  const measure = node => node.getBoundingClientRect().width;

  function choices(node, label = 0) {
    if (node.matches(".cursor") && node.firstElementChild?.matches(".value:only-child")) {
      return choices(node.firstElementChild, label);
    }
    if (!node.matches(".list, .vector") || !node.children.length) {
      return [{ width: measure(node), height: 1 }];
    }
    const children = [...node.children];
    const role = node.dataset.role;
    let column = 0;
    if (role === "bindings") {
      for (const pair of forms(node)) {
        const key = forms(pair)[0];
        if (key?.dataset.role === "binding") column = Math.max(column, measure(key));
      }
    }
    const parts = children.map(child => choices(child, column));
    const n = parts.length;
    // Each alternative keeps a prefix together, then gives each remaining
    // child its own line. Definitions and binding tables always show rows.
    const op = node.matches(".list") && name(forms(node)[0]);
    let headers = [n, 2, 1];
    if (role === "bindings" || op === "DO" || op === "COND") headers = [1];
    else if (op === "DEFUN" || op === "DEFMACRO") headers = [3, 2, 1];
    else if (["LET", "LET*", "WHEN", "UNLESS", "CATCH", "RESTART-CHOICE", "OFFER"].includes(op)) headers = [2, 1];
    else if (op === "QUOTE" || op === "BACKQUOTE") headers = [n];
    const plans = [];
    // Keep a run of short operands together below a long function name.
    if (n > 2 && children[0].dataset.role === "call" && headers[0] === n &&
        children.every(child => child.matches(".symbol, .number"))) {
      const args = parts.slice(1).reduce((w, [arg]) => w + gap + arg.width, -gap);
      plans.push({ node, head: "args", height: 2, width: sides + Math.max(parts[0][0].width, args) });
    }
    for (const head of new Set(headers)) {
      if (head > n) continue;
      let rows = [{ width: 0, height: 0 }];
      for (const [i, part] of parts.entries()) {
        rows = frontier(rows.flatMap(row => part.map(item => {
          const w = i === 0 && head > 1 ? Math.max(label, item.width) : item.width;
          return {
            width: i < head ? row.width + (i ? gap : 0) + w : Math.max(row.width, w),
            height: i < head ? Math.max(row.height, item.height) : row.height + item.height,
            previous: row, item,
          };
        })));
      }
      for (const row of rows) plans.push({ ...row, node, head, label, width: row.width + sides });
    }
    return frontier(plans);
  }

  function apply(plan) {
    if (!plan.node) return;
    const { node, head, label } = plan;
    node.dataset.layout = head === node.children.length ? "row" : head;
    if (head === "args") node.style.setProperty("--args", node.children.length - 1);
    node.style.setProperty("--label", label && head > 1 ? `${label}px` : "max-content");
    for (let row = plan; row.item; row = row.previous) apply(row.item);
  }
  // Finish all font measurements before changing any grids.
  const plans = forms(root).map(node => choices(node));
  for (const options of plans) apply(options.find(p => p.width <= width) ?? options.at(-1));
}

export function typeset(root, { editable = false, inspect, bindings = [] } = {}) {
  root.classList.add("dexp");
  let groups, active;
  function highlight(target) {
    const group = groups.get(target?.closest(".symbol"));
    if (group === active) return;
    for (const node of active ?? []) node.removeAttribute("data-lit");
    active = group;
    for (const node of group ?? []) node.setAttribute("data-lit", "");
    inspect?.(name(group?.[0]));
  }
  function refresh() {
    if (groups) highlight(null);
    groups = describe(root, bindings);
    layout(root);
    const selected = root.querySelector(".cursor > .symbol:only-child");
    if (selected) highlight(selected);
  }
  refresh();
  if (editable) {
    new MutationObserver(refresh).observe(root, { childList: true, subtree: true });
  } else {
    for (const node of root.querySelectorAll('[data-role="binding"], [data-role="use"]')) {
      if (groups.get(node)?.[0] === node) node.tabIndex = 0;
    }
    root.addEventListener("focusin", event => highlight(event.target));
    root.addEventListener("focusout", () => highlight(null));
  }
  root.addEventListener("pointerover", event => highlight(event.target));
  root.addEventListener("pointerleave", event => {
    if (event.pointerType === "mouse") highlight(null);
  });
  root.addEventListener("click", event => highlight(event.target));
  let width;
  new ResizeObserver(([entry]) => {
    if (entry.contentRect.width === width) return;
    width = entry.contentRect.width;
    requestAnimationFrame(() => layout(root));
  }).observe(root);
  document.fonts.ready.then(() => layout(root));
}
