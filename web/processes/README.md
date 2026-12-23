# Wisp Town process browser

Run `make processes` with Zig 0.17.1 and Node 24. Open the server on port
8792. Keep the link after the room opens: the fragment identifies the room
and **anyone with that link can inspect and answer it**. Restart the server
and use the same link. `PROCESS_DIR` defaults to `wisp-tapes/processes`.
This is a local demonstration with a fixed program, not a public hosting service.

## Recover two registrations

1. Open **Silver Valley**. The press has issued two real, numbered SVGs.
   [The artists](jobs.wisp) simulate losing the acknowledgement *after*
   their registrar has recorded the number. Hover over `receipt` in the
   suspended call, then compare the number with **Alder Pass**.
2. Select **Send again**. A copy of this artist calls `send-plate` and
   reaches the press boundary. It cannot print. **Use receipt** instead
   resumes the failed expression and returns `(:REGISTERED n)`.
3. Click **Rehearse on all**. The default handler picks key 10 for both
   artists and passes on the reader and bookbinder. **Apply 2 answers**
   resumes both originals. The two prints keep their numbers.
4. Revisit the earlier checkpoint. You can inspect another outcome there,
   but only the live checkpoint accepts answers. Try **Use default** on the
   edition reader: the suspended addition returns `42`.

Try this handler in a fresh room. It answers the first and third questions.
Even a pass carries its new counter to the next call.

```lisp
(let ((n 0))
  (fn (question keys)
    (set! n (+ 1 n))
    (when (eq? (mod n 2) 1) (head keys))))
```

## Three computations have different powers

- [Town](../town/README.md) runs the live room in native Wisp. `watch!`
  starts an engine under `with-room-decisions`. Its wait keeps the call,
  environment and [restart closures](../../ENGINES.md) in the heap. Only
  integer keys and wait metadata enter Town's queue protocol.
- The server restores that checkpoint in Wasm for each rehearsal. There
  is no press adapter or working DOM in a copy. [The inspector](monitor.wisp)
  describes the stopped calls. The essay's DEXP renderer typesets them.
  A returned process shows its previous call from the preceding checkpoint.
- Visitor Lisp runs only in Fieldwork's import-free worker. It sees a
  question and keys, cannot use library tools, and returns a proposal or
  `nil`. One closure lives across a single rehearsal. Rehearsing again
  starts fresh. Only a person clicking **Apply** sends proposals for delivery.

The server validates the head, wait and key, rehearses the submitted batch
in order on a fresh copy and rejects the entire batch if a selected job
doesn't finish. Town admits all inputs together in one SQLite transaction.
Each still gets a normal FIFO turn and a separate checkpoint. On restart
the host drains unfinished work. The press grant is for the initial prints
only. This example has no timers or outside inputs during rehearsal. A
simulation alone cannot authorize real I/O or predict a changing world.

Run `node --test web/processes/test.mjs web/town/test.mjs` after building.
