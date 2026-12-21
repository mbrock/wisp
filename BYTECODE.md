# Bytecode Wisp: keep the machine you can stop

**Compile hot Wisp functions to flat register instructions. Whenever anything can observe execution, hand the existing evaluator an ordinary Wisp computation at exactly that point.** A saved computation should still work if we delete the compiler, throw away every instruction and load the image in another build of the source interpreter.

This is a design, with a [running experiment](core/bytecode-bench.zig) and a [semantic test](core/step.zig) for the hardest part of a call. The CLI, browser, boot image and tape format have not changed.

## The dispatch loop is worth building

One [Git summary](benchmarks/cross-language/embedded/changes.wisp) over 1,000 actual file changes took **77,813 evaluator steps and allocated 24,202 continuation frames** in a separate instrumented run. Zero captures. Zero collections. Changing the cost of copying a frame cannot remove the work of building it.

I hand-assembled just `summarize` into 20 four-byte instructions. It still walks Wisp cons cells on the stock columnar heap, checks types and signed 31-bit addition, increments the real `summarize` and inlined `nil?` call counters, and returns a Wisp list. The generated x86-64 code fetches four bytes and dispatches through an indirect jump. It also saves nine Wisp words per row for the debugger. Here's what that buys us:

| Median time per summary | Source evaluator | Hand-assembled loop | Loop range |
|---|---:|---:|---:|
| 20 rows | 73.0 µs | 0.675 µs | 0.623–2.46 µs |
| 1,000 rows | 3,399 µs | 40.8 µs | 31.1–69.0 µs |

[Raw samples](benchmarks/cross-language/embedded/dispatch.jsonl) · [Reproduce](benchmarks/cross-language/embedded/REPRODUCE.md#isolate-the-bytecode-loop). Linux Xeon, Zig 0.16.0 ReleaseFast, LLVM, libc. Twelve processes per size, 800 or 16 jobs per batch. Each loads and runs the script once, then times source `refresh` first and the loop second on the same heap. The kernel checks every answer against source inside its timer; the harness checks its call counts and saved list cursors afterward. The source timer includes the guest driver and collections. The kernel uses a native driver and preallocated history; no GC, compilation, invalidation, suspension, error recovery or frame reconstruction. The ordering can favor the kernel. Ignore the separate profile row for timing.

**This measures the cost of dispatch and data work under favorable assumptions.** In the [earlier whole-script study](benchmarks/cross-language/embedded/README.md), Lua took 27 µs and QuickJS 83 µs for another 1,000-row job. Different clocks, drivers and representations. We have room to implement the semantics. We haven't measured a general VM against either language.

## One call tells us what must survive

The test “a suspended call keeps its callee and values but reads live code and remaining forms” pauses here, inside a prompt:

```lisp
(emit (do (set! n (+ n 1)) n)
      (send-with-default! 'stop 'pause nil)
      n)
```

At the stop, `n` is 1. The ordinary argument frame has `fun = old-emit`, `acc = [1 1 NIL NIL]` (position, then slots), `arg = (N)` and the caller's environment. The handler saves it as `k`.

| Action | What Zig Wisp actually returns | What the compiler must remember |
|---|---|---|
| Redefine `emit`, then `(call k 7)` | `(OLD 1 7 1)` | The selected function object and completed first argument |
| `set-code!` on that old object, `set-head!` on `(ktx-arg k)` to install `(+ n 40)`, then `(call k 8)` | `(PATCHED 1 8 41)` | The remaining source tail by identity; read the selected object's body on entry |
| Make a fresh call; read `n` | `NEW`; `1` | Resolve again for new calls; never replay the first argument |

A symbol alone is too little state. A frozen executable with all future calls and forms fixed is too much. The reference is [Step.intoPair, Ktx.funargs and callValues](core/step.zig). Once a body has started, replacing its root doesn't restart it. Earlier frames retain precisely the subforms they already selected.

## A function call costs a register window

Keep [32-bit Wisp words](core/word.zig). Run a single iterative Zig `switch` on native and Wasm. An activation has a code handle, PC, base, return destination, caller exit-map index and closure environment. Values live in a contiguous register arena addressed by offsets. No host recursion, per-step allocator, per-argument list scan or heap `ktx` on a successful ordinary compiled call. The published `way` below the arena and the existing `meta` remain valid heap control.

Compile on demand from the actual function's parameters and expression after Wisp's existing pre-expansion. First compile fixed-arity functions with lexical parameters, parallel `let`, `do`, `if`, literals, named calls and a few guarded jets. Resolve lexical names once, assign slots, emit straight-line blocks with branches and build exit maps alongside them. Don't expand anything again. Leave residual macros, unsupported forms and awkward parameter lists to source. Start with explicit installation for measurement; choose a hotness threshold only after measuring compilation break-even.

Key a plan by parameter list, body identity and heap generation. The closure supplies its own environment and counter at entry. This lets fresh callbacks share a plan without sharing their captures. On an ordinary named call, load the live function cell and compare it to the last target at that site. A miss can still enter a different compiled function. Only specialize a particular callee's behavior under an identity and generation check. Keep the selected object live across argument calls, and recheck the plan at entry without re-resolving the name.

| Instruction family | Contract |
|---|---|
| `K dst literal`, `MOVE dst src`, `FREE dst sym` | Reuse quoted object identity. Read locals directly. For free names search captured lexical storage first, then live dynamic declaration/binding, then global. Assignment uses the same order. |
| `RESOLVE dst sym`, `GUARD dep` | Select the function **before operands**, including recursive calls. For an absent cell, unexpected macro, control operator or failed specialization, exit at the untouched form. Guard even `if`, `quote`, `let`, implicit `do` and `+`. |
| `CALL dst base n`, `TAIL base n`, `RET src` | Window begins with the selected function, followed by `n` evaluated words, left to right. Check entry shape after operands. Bind parameters directly, count the successful call exactly once and set the next PC. Use a parallel move when windows overlap. |
| `HEAD`, `TAILPAIR`, `ADD2`, `LT`, `BRNIL`, `JMP` | Match the [jets](core/jets-fun.zig), including `head nil`, signed comparison and overflow. Branch only on Wisp `nil`. On a failed primitive check, hand evaluated operands to the original jet path. |
| `EXIT map` | Finish publishing local state, return to the outer evaluator loop and discard native control. The next action belongs to source. |

For example, in the experiment, `r0..4` hold the parameters, `r5..8` the four `let` bindings and `r11..15` the outgoing arguments. PC 9 adds `added` and `a` into `r12`. If the next addition overflows, a handler can still inspect **both original totals** and both completed arguments. Only PC 18 commits the window. The benchmark assumes stable definitions. A compiler may hoist checks across this loop only if no intervening operation can mutate the dependencies or call out, and every poll that yields relinquishes the compiled path.

Use private immutable instruction storage, one opcode byte and three operand bytes, with an alternate two-byte index or signed displacement. Fall back for unencodable functions initially. Keep raw opcodes out of traced `v32` vectors. Generate operand decoding, verification and disassembly from one Zig comptime table. Verify instruction boundaries, targets, constant kinds, initialized registers on every incoming edge, window extents and exit-map coverage once before installation. Bound code size and compiler traversal, including cyclic input. Compilation must never signal a guest error for an unreachable malformed branch. No bytecode loader or new capability.

## Make every exit a source continuation

An exit map describes **the next source action**, not just a source line. Build it while lowering with a stack of unfinished expressions. Intern common parent recipes. Keep values needed by reflection live through the exit, even if the fast path will never read them again. For each exit record:

1. The current `exp` or `val` phase, `err`, and active lexical scope. Each scope names a parent and ordered symbol/value locations, or an already published environment.
2. Pending source frames from outermost to innermost, including the caller's map at each suspended `CALL`. A call recipe holds the saved function word, original arity when its accumulator was created, completed argument slots, and the exact unconsumed list pointer. Preserve `acc = nil` before the first value. Recreate `IF`'s selected pair of alternatives, `DO`'s remaining tail and `LET`'s reversed partial accumulator and synthetic body according to [the control jets](core/jets-ctl.zig).
3. The existing heap segment beneath those frames, and the existing meta spine. Build scopes once per activation and scope identity. Link freshly reconstructed frames onto the segment, then install the run. Don't recreate an already exposed frame or copy a lexical cell.

For `emit`, the compiler could produce the following sequence. `M` describes the outer call while evaluating argument two:

```text
RESOLVE r4 EMIT
... increment n once; put its value in r5 ...
EXIT M    exp = original (SEND-WITH-DEFAULT! ...), val = nah
          way = Call(fun=r4, env=E, done=[r5], arity=3, rest=original (N)) :: way
```

Source executes the send exactly once. [Continuation.capture](core/continuation.zig) excludes the matching prompt, freezes the segment and copies just the intervening meta spine. A second invocation uses the same frozen argument prefix, private progress on write, shared lexical assignments and independent captured dynamic values. `compose`, invisible `RESUME` boundaries, tail resumption, `send-to`, `get/cc` and deep handler reinstallation stay in one implementation. Resuming starts in source and can take a compiled call again. No reverse compiler required.

There are three distinct transfers. Before an unsupported form, publish its expression. After argument effects, publish the last value with the original pending call frame just before `Ktx.funargs` consumes it, so the reference path invokes the saved target once. For zero operands, exit before dispatch. After a committed operation, publish its result and **only the remaining continuation**. Never retry an effectful jet on error. Leave potentially effectful jets, `call`/`apply`, rest binding, conditions, restarts and nonlocal transfer entirely to source initially. Refuse immediate re-entry at the same failed site.

## Tail position has a debugger-visible cost

The source `let*` in `summarize` expands to four nested `let`s. Each creates a one-form `do`. Today [DO](core/jets-ctl.zig) installs a frame even for one expression. Replacing the base case with a prompt send and walking `ktx-hop` showed **zero, four and eight `DO`s** for zero, one and two rows. Erasing those frames silently changes `ktx-env`, `step-out` and captured runs.

Reuse the activation outright only when the source machine has no pending work in it. For a run of return-only frames like these, use one repeated recipe and a dense log of each iteration's five parameters and four bindings. Each entry costs 36 bytes; 1,000 rows need 36,000 bytes. Build four linked environments over that iteration's parameter scope on publication. On a normal unobserved return, skip the chain in bulk, retaining the final environment that source would restore and charging its steps. Don't conflate an observable return chain with a true constant-space tail call.

Bound both unpublished words and the number of frames they can produce. On overflow, publish before entering the next call and continue with a fresh window above that heap suffix. Tuning those bounds trades allocation against worst-case pause. Publishing costs time proportional to the deferred state; **capture is no longer just a meta-spine walk when publication is due**. The experiment measures writing the log, not expanding it. Measure tail latency at the cap before choosing it. For code that captures constantly, use the source path until the compiled path wins including publication.

## Draw a hard line around observable state

| Boundary | First implementation |
|---|---|
| Lexical escape | Keep private locals in slots. Before creating a closure, exposing `env`, `run`, a debugger frame or a continuation, publish the **full** chain of ordinary scope vectors and conses, preserving names, order and aliases. Execute the escape in source. Use ordinary heap lookup on exposed outer scopes; `vector-set!` can change them. Capturing only free variables would change reflection. |
| Macros and `eval` | Reuse the existing expansion budget and runtime macro fallback. Macro-result evaluation restores caller lexicals; public `eval` clears them but keeps dynamic context and effects. Never treat a quoted list as code during compilation. |
| Mutable source | Start with a per-heap invalidation generation. Exit **before** writes to code, pairs, vectors, function cells or other dependencies, then invalidate cached plans on those writes, including writes from source. Keep call counts out of this generation. Flush before handing writable memory to a host and discard assumptions on reentry. No concurrent untracked writers. If broad invalidation thrashes, narrow it using measured dependencies. |
| GC and tapes | Start by publishing on collection and dropping all plans before moving anything. Cache keys, literals and map references are valid only within that unmoved heap. Bound cache memory; never pin old code or closures to keep a cache alive. Poll on calls, backwards branches and bounded straight-line intervals. Reserve space for publication or root intermediate words; keep no borrowed table slices across growth. Respect GC inhibition. Tape writing and loading see only existing `run`, `ktx` and environment objects. |
| Stepping and fuel | First run `once`, step-over/out, specific breakpoints and finite `limit` in source, including bounded Wasm calls. To accelerate those, attach path-specific counts of `attemptOneStep` transitions to blocks. If the budget or a mandatory GC poll falls inside a block, publish at its start and finish in source. Preserve `EXHAUSTED` ordering, including the last step. No unmetered path around a browser limit. |
| Host and effects | Publish before prompt/binding installation, callbacks, waits, JS reentry, save, or any jet that can inspect the run. Keep the run and host handles rooted while outstanding. Never persist a native stack address or reissue a host request on resume. Existing callback lifetime problems remain separate. |

**Collection is the first likely performance cliff.** Unlimited evaluation currently polls for a periodic collection every 100,000 source steps. That's barely more than one summary. Charging the same steps and expanding thousands of frames at a poll could lose most of the speedup. Measure that conservative version first. Then give [Tidy](core/tidy.zig) a root visitor for live window slots, history, closure references and the literal and recipe words of active plans. Forward them in place, discard inactive cache entries and rekey surviving plans after the flip. A collection alone can then leave the computation in registers. Test this under identical GC schedules before considering a different trigger policy.

## What to take from nxtui

Keep the distinction between a function and its executable, checked construction, and batching from nxtui [0020](https://github.com/mbrock/nxtui/blob/b93a237/rfc/new/rfc-0020-wisp-semantic-code-and-bytecode.md), [0021](https://github.com/mbrock/nxtui/blob/b93a237/rfc/new/rfc-0021-wisp-lowered-code.md) and [0022](https://github.com/mbrock/nxtui/blob/b93a237/rfc/new/rfc-0022-wisp-control-stack-cache.md). Skip a second tree interpreter. In the [direct runs](benchmarks/cross-language/embedded/README.md#the-c-port-narrows-the-gap-but-does-not-close-it), even Clang's lowered evaluator took 23.9 ms on TAK and 50.3 µs on a route hit. A frame cache still executes the transitions. Flat code can eliminate argument stepping, repeated lookup and parameter scanning together. Preserve Zig's live source semantics and image format independently of the port.

## Build the exit before the optimizer

1. **Prove one exit.** Try compiled entry before binding in `Step.callValues` and in the zero-argument `Step.call` path used by prompt thunks. Leave source `way/meta` below it. Hand-emit `emit`'s caller, force the stop, inspect the frame and resume twice. Collect and round-trip through the existing tape between resumes, discard all compiled code and repeat. Then force publication at each possible exit and compare source values, condition payloads, side-effect order, counts, scope aliases and debugger walks. Include a non-tail caller and shared mutable lexical storage.
2. **Compile the summary from source.** No recognition of benchmark names. Exercise empty input, sizes 99/100/101, signed values, overflow late in a row, redefinition in an operand, modified pending arguments and a collection at every exit. Confirm zero heap frame and scope allocations on the ordinary inner path within the window. Verify the four frames per row on forced capture. Time with guards, polling, counters and log enabled; report compile time, cache size, misses, bytes published and cold break-even separately.
3. **Make it earn default status.** Add ordinary non-tail calls for TAK and the real continuation router, including both prompt levels. A single late hit took 3,002 source steps and eight captures (`wisp-bench router-hit 1` with counters). Measure that path unchanged. Run the existing continuation, debugger and image tests in both modes, compare native and Wasm, force tiny windows and collect between resumes. Track the [known suspended-error failure](benchmarks/heap/README.md) separately; agreement on a trap is not acceptance.

Proposed gates, **not predictions**: in the [same incremental script harness](benchmarks/cross-language/embedded/measure.py), first get the guarded 1,000-row case under 270 µs and TAK under 12 ms (roughly ten times the earlier Lua costs). Require a late route hit below 20 µs with the original effects, no regression on deep repeated capture, and report p95/p99 publication pauses and retained bytes at fixed live sizes. Run paired builds with identical heap, backend and GC policy. If the loop wins but the router doesn't, measure crossings and frame expansion before adding more opcodes. If the semantic comparisons fail, stay on source.
