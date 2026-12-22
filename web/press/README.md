# Wisp Press

Run `make press` from the repository root with Zig 0.17.1 and Node 24.
Open the loopback port it prints (default 8789). No npm install, model key
or external service is required. The artist and registrar are ordinary
[Wisp tasks](press.wisp), not language models.

1. Copy the job link to a second window. Pick different inks in each.
   Each proof runs on a private WebAssembly copy of the same native tape.
   Nothing is printed. You can close both windows and return later.
2. Leave **Crash test** checked and approve one proof. The host saves a
   numbered SVG to disk, then sends SIGKILL to the native worker before
   returning the number to Lisp. The other window follows the winning decision.
3. Even the Node server can now be stopped and restarted with the same
   data directory. Open the saved link, start recovery and download the SVG.
   Check the two worker PIDs and the single print number in the execution log.

## The two waits are ordinary calls

`make-print` generates 774 heights once. It asks for approval with `perform!`,
then uses the answer and the local terrain to prepare a plate. The next
`perform!` asks the host to issue it. When that call returns, the artist
sends the receipt to the registrar, which has been waiting in `receive!`.
The deck, both continuations, the mailbox and the outstanding operation
claim travel together in the [heap image](../../ENGINES.md).

The first native process exits before approval. The [browser](fork.mjs)
restores its tape for every preview, answers the first wait and stops at
the second. The browser sends only an ink choice and crash preference to
the host. The host never accepts a client tape, Lisp form or SVG.

The [driver](studio.mjs) stores immutable checkpoints and the press stores
the issued SVG in separate SQLite transactions. Each job permits one order.
The unique `(job, step)` key rejects competing decisions. The press checks
the unique job key under a write lock before allocating a number.

| Last committed fact | What a fresh worker does |
| --- | --- |
| Approval requested | Wait for an ink. No process needs to stay alive. |
| Order saved, no print | Issue the saved plate and return the new receipt. |
| Print saved, no acknowledgement | Return the existing number to the pending call. |
| Registrar finished | Serve the existing print. Reject further answers. |

This is a checkpoint per wait, not a per-instruction journal. Only the press
can guarantee one issue per job. A tape by itself cannot tell whether an
external write succeeded. A real printer without receipt lookup or deduplication
would need an operator to resolve that uncertainty.

## Try a saved continuation without the server

Click the size of the **first** checkpoint to save it as `proof.tape`.
Use the same build. In a shell at the repository root:

```sh
echo '(press-answer :approve 2)' | core/zig-out/bin/wisp drive proof.tape order.tape
echo '(press-answer :issue 42)' | core/zig-out/bin/wisp drive order.tape finished.tape
```

The second command supplies a hypothetical receipt. The vector starts with
`2 42`, followed by seed, survey count, ink, sun coordinates and the ridges.
It cannot issue anything at the studio.

`wisp drive INPUT OUTPUT` reads one Lisp form at a time from stdin. Use `-`
for the embedded core. Each successful turn compacts the roots and replaces
the **staging** file before printing the result. Wait for that reply before
copying the file or sending another form. Use separate input and staging
paths and keep program output off stdout. The caller owns atomic publication.
Only use trusted forms and images: this is a local evaluator, not a sandbox.

`node --test web/press/test.mjs` exercises the two hosts, competing answers,
worker and server death, recovery and the normal path with a temporary database.
The demo itself keeps jobs in `wisp-tapes/press` (override `PRESS_DIR`).
Anyone with the link and access to the server can act on that job. Keep it
on a trusted network: there's no account system, rate limit or automatic expiry.
