// Deno control for the three successful GETs measured in web/dev-server.wisp.
// Wisp prepends each route, so demo.wisp is first and / is the last file.
const files = [
  ["demo.wisp", "application/wisp"], ["dexp.wisp", "application/wisp"],
  ["js.wisp", "application/wisp"], ["wasi.js", "text/javascript"],
  ["wisp.js", "text/javascript"], ["lib/wisplang.js", "text/javascript"],
  ["lib/git.js", "text/javascript"], ["lib/codemirror.js", "text/javascript"],
  ["lib/idom.js", "text/javascript"], ["dist/wisp.wasm", "application/wasm"],
  ["service-worker.js", "text/javascript"], ["index.css", "text/css"],
  ["index.js", "text/javascript"], ["", "text/html"],
];

Deno.serve({ hostname: "127.0.0.1", port: 8766 }, async request => {
  const path = new URL(request.url).pathname.slice(1);
  for (const [name, type] of files) {
    if (request.method === "GET" && name === path) {
      const body = await Deno.readFile(name || "index.html");
      return new Response(body, {
        headers: { "content-type": type, "cache-control": "no-store" },
      });
    }
  }
  return new Response("no route", { status: 404 });
});
