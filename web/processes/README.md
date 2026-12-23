# Wisp Town process browser

Run `make processes` with Zig 0.17.1 and Node 24. Open the server on port
8792. Keep the link after the room opens: the fragment identifies the room
and **anyone with that link can inspect and answer it**. Restart the server
and use the same link. `PROCESS_DIR` defaults to `wisp-tapes/processes`.
Keep this local. Every visitor can start a fresh instance of any installed
program, and the debugger shows lexical values.

## Watch a message travel between processes

Select **Last ferry**, then **New room** (or open `/?app=ferry`). Inspect the
harbour master: it's waiting for either a message or the tide. Select the
signal tower. Both choices wake the harbour master, but the question you see
in each preview already knows the depth at that pier.

1. Apply **West pier**. The [tower](ferry.wisp) sends the berth vector through
   a mailbox. Hover over `depth` in the harbour master's call. It's 3.
2. Send the **Night ferry**. Its draft is 4. The same process stops again,
   this time with two restarts. Transfer to the taxi or stay in port.
3. In a new room, try **Advance to 12 s** instead. The timer wins, the harbour
   closes and Town cancels the tower. The debugger's clock stays still until
   you advance it, even across a server restart. Ordinary Town uses wall time.

## Bring your own Town program

Save this as `parcel.wisp`:

```lisp
(defun room-main ()
  (let ((parcel (choose "Deliver what?" :letter :book)))
    (offer "Where?"
      (option 7 "Home" (list parcel :home))
      (option 0 "Office" (list parcel :office)))))
```

After building, restart with `node web/processes/server.mjs parcel.wisp`.
Select **parcel** and start a room. You can pass several trusted local files;
each defines one program. Use unique filenames containing letters, digits,
hyphens or underscores before `.wisp`. `press` and `ferry` are reserved.
Each program gets a separate Town database. Existing links restore the saved
program; editing a file and restarting affects new rooms only.

The monitor observes `room-main` and `room-spawn!` automatically. Pass an
optional name after the thunk, or set `*room-main-name*` to name the root.
The monitor retains finished tasks for inspection, so use finite task sets.
Only install programs you trust to run natively. The server accepts no
program paths, native source or tapes over HTTP. Extra programs have no
Town service grants. A request for a service during startup fails to open.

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

- [Town](../town/README.md) runs the live room in native Wisp. The monitor
  wraps each engine in `with-room-decisions`. Its wait keeps the call,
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

The server validates the head, wait and key and [rehearses](rehearse.wisp)
up to 48 answers in order on a fresh copy. Another question, mailbox wait
or timer is a valid outcome. If any process fails, asks for external I/O,
retires a later wait in the batch or needs more than eight extra CPU slices,
the server rejects the whole proposal. Two individually harmless answers
can together wake a third process that asks for I/O.

Town admits the answers together in one SQLite transaction. Each still gets
a normal FIFO turn and its own checkpoint. On restart the host drains pending
inputs. Only the print shop can issue prints, and only during setup.

Run `node --test web/processes/test.mjs web/town/test.mjs` after building.
