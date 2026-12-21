// The eight patterns in core/lisp/repo-benchmarks.wisp. Null binds a part.
const routes = [
  ["GET", ""], ["GET", "index.js"], ["POST", "eval"],
  ["GET", "git", null, null], ["POST", "git", null, "git-upload-pack"],
  ["OPTIONS", "git", null, null], ["GET", "api", "health"],
  ["GET", "git", null, "info", "refs"],
];

function match(pattern, parts) {
  if (pattern.length !== parts.length) return null;
  const bindings = [];
  for (let i = 0; i < parts.length; i++) {
    if (pattern[i] === null) bindings.push(parts[i]);
    else if (pattern[i] !== parts[i]) return null;
  }
  return bindings;
}

function route(parts) {
  for (const pattern of routes) {
    const bindings = match(pattern, parts);
    if (bindings) return bindings;
  }
  return "not-found";
}
