# Bytecode Wisp: keep the machine you can stop

**Separate host calls now approach the speed of a single Wisp loop.** A late route hit took 7.40 µs instead of 33.66 µs when each match started a new evaluation. Inside one evaluation it took 6.98 µs instead of 7.01 µs. The [HTTP server](benchmarks/cross-language/embedded/README.md) compiled 748 plans instead of 162,006 in 3,000 GETs.

Try `zig build -Dbytecode -Doptimize=ReleaseFast` in `core`. The [VM](core/bytecode.zig) is experimental and off by default. The CLI and Wasm can use it for unlimited evaluation. Stepping, breakpoints, finite fuel and boot generation stay in source. The tape format and browser ABI are unchanged.

## One compiled body handles different argument counts

The VM fills omitted `&optional` slots with `nil` and builds a fresh list for `&rest` or `&body` before a closure, collector or continuation can observe the bindings. All accepted argument counts share one register layout. The call counter still sees the supplied count. `apply` unpacks its list in source and can now enter a compiled function directly with those values. An arity mismatch goes through the source error path.

The [library comparison](benchmarks/cross-language/embedded/README.md#less-copying-in-lisp-1920-lower-median-http-latency) combines this with less copying in Lisp. Mapping, mirroring, filtering and counting 64 items now takes 29.6 µs instead of 80.7 µs and exits bytecode zero times instead of 65. TAK slowed by 2.6%. On the file server, indexing literal routes and reducing JS conversions accounted for most of the 19–20% median improvement.

## Keep code between calls without keeping requests alive

Each heap lazily owns one arena. A plan matches by parameter and body identity with an arity check. A static call can attach one fixed target to that plan. Host entry and indirect calls always supply the actual closure's environment and count the actual function. A full cache still serves hits. On an entry miss it can discard the whole graph and retry. It never evicts a suspended caller. Reset retains at most 512 KiB of scratch capacity, not a limit on active code size.

The [heap write path](core/heap.zig) invalidates code on pair edits, function body, parameter or environment changes, and symbol function or package changes. This covers source execution, debugger edits and synchronous JS reentry. Changing a global value or incrementing a counter leaves code intact. Ordinary JS imports no longer flush it. Bulk column replacement discards it. Holding a raw writable column or cell across evaluation and mutating it behind the runtime's back is unsupported.

The VM borrows the arena during execution, returning it before any host call. An idle collection frees it, including a minor that recycles indices without changing the era. During execution the collector follows active callers, static dependencies and dynamic templates used since this entry. It erases unrelated keys and the VM resets on return to source. A tape loads cold.

The [exit test](core/step.zig) stops during argument two, frees the compiler arena, collects, reloads a tape into a new heap and resumes twice in source. The first resume returns `(OLD 1 7 2)`. After editing the old callee and the pending third argument, the second returns `(PATCHED 1 8 42)`. The original caller ran once.

## A prompt can stay private until a handler needs its continuation

The [application comparison](benchmarks/cross-language/embedded/README.md) separates three cases. A router hit still makes eight logical captures but now completes in one entry with zero exits. A handler that resumes through 64 additions needs real frames and takes 10.6 µs per request, down from 41.7 µs. The original Wasm server comparison improved the median but missed the tail. Releasing settled callbacks, compacting string bytes and fixing output brought p99 down 26–33% in a separate paired comparison. Only seven of the final trace's 120 slowest GETs overlapped Wisp GC.

`CALL-WITH-PROMPT` links a suspended caller to the previous delimiter. `SEND-WITH-DEFAULT!` searches only that chain. On a match the VM publishes the crossed segments, excluding the matching delimiter, into a normal [snapshot](core/continuation.zig). The handler runs outside the delimiter. Only a complete two-instruction handler returning a literal or its first positional argument can omit the snapshot. A handler like `(fn (&rest args) args)` also returns register zero, but its list contains the continuation. An unused parameter name alone proves nothing: `env` or another closure could expose it. On a miss, an unsupported target or an actual resume, the VM hands the evaluated operands back to source.

When both prompt operands are anonymous `%fn` forms with compilable parameter lists, `direct_prompt` evaluates the tag and enters the thunk plan with the current environment. The delimiter identifies the handler plan. Only publishing the delimiter to source or a crossing snapshot creates the handler object. Other calls still use the actual closure's environment and counter, even when sibling closures share a plan by parameter and body identity.

## A closure can capture a `let` without leaving bytecode

The compiler marks the lexical scopes around each closure. For a captured `let`, it inserts a binding after the parallel initializers. It resolves assignments **after** compiling the body so even a write before the first closure updates the shared vector. Uncaptured locals stay in registers. Publishing a continuation reuses the same vectors for all frames in a scope. Assignments through a free variable still exit before the write, so execution cannot continue with stale registers.

Trimming to syntactic free variables would break `env` and later code edits. A [test](core/step.zig) edits a closure after GC to read a previously unused `hidden` binding. The [closure comparison](benchmarks/cross-language/embedded/README.md#the-router-allocates-one-closure-instead-of-27) includes a separate escaping closure workload that keeps all its bindings and runs twice as fast.

Scalar jets can read locals directly, except that `(+ x (set! x 4))` must save the old `x`. A failed guard publishes the saved prefix and the actual last operand even when those registers aren't adjacent.

**[Allocation pressure](benchmarks/gc/README.md) replaces the step clock.** Both native and Wasm use a 1 MiB nursery unless built with `-Dnursery=0`. The measurements immediately below predate these changes and the effect instructions.

## The first compiler won most on ordinary calls

Median wall time per additional job, including the guest loop and collections. Twelve randomized blocks on a Linux x86-64 Xeon, Zig 0.16.0 ReleaseFast with LLVM, stock columns, one frozen boot image. Both Wisp builds run the same programs. Lua 5.5.1 and QuickJS 2026-06-04 use arrays and ordinary returns; Wisp uses lists and the original two-prompt route search. The router clock excludes HTTP and JS. [480 samples](benchmarks/cross-language/embedded/bytecode.jsonl) · [Method and reproduction](benchmarks/cross-language/embedded/REPRODUCE.md#compare-the-register-vm)

| Job | Source | Automatic VM | Speedup | Lua | QuickJS |
|---|---:|---:|---:|---:|---:|
| Last of eight routes | 96.3 µs | 33.5 µs | 2.9× | 0.60 µs | 1.07 µs |
| Reject all routes | 59.4 µs | 26.7 µs | 2.2× | 0.44 µs | 0.85 µs |
| 20 changes | 64.3 µs | 6.44 µs | 10.0× | 0.63 µs | 1.89 µs |
| 1,000 changes | 3,261 µs | 383 µs | 8.5× | 27.5 µs | 87.8 µs |
| TAK | 47.3 ms | 5.94 ms | 8.0× | 1.20 ms | 1.92 ms |

The harness subtracts one process running one job from another running a batch, then divides by the extra jobs. The 1,000-row VM estimates range from 185 to 776 µs. A fresh process running just that script took 3.43 ms with bytecode versus 7.09 ms with source. Startup matters, and this experiment doesn't show a win for every small function.

The [source](benchmarks/cross-language/embedded/bytecode-source.jsonl) and [VM](benchmarks/cross-language/embedded/bytecode-vm.jsonl) profiles agree on function calls, continuation calls and captures across 21 checked benchmarks. With the step clock, TAK made 127,219 function calls and collected 14 times in both. Heap continuation allocations fell from 365,922 to **one**. The late route hit still captured eight times. It dropped from 884 to 139 heap frames, but all 27 VM entries returned to source to finish work. The profile's `evaluator_steps` counts actual source transitions. Inlined jets don't count as source jet dispatches.

## The step clock spent most of a summary batch collecting

On the same heap in the [dispatch harness](benchmarks/cross-language/embedded/bytecode-dispatch.jsonl), a single 1,000-row `refresh` took **136 µs** including compilation, versus **49 µs** for the hand loop. Across 16 jobs the medians were **370 µs** and **36 µs** per job. These clocks start after loading the script. The hand loop runs second, uses a native driver and never collects.

Separate instrumented runs found one VM entry, no exits and one heap continuation for the entire 16-job batch. Twelve collections took a median **61%** of the batch time (59–62% across runs). Lowering three functions took about 5 µs per batch, excluding initial arena setup and entry lookup. The arena reserved 216,210 bytes including register and frame storage. Don't subtract profiled times from uninstrumented medians.

The current VM clears the 12 ms TAK, 270 µs Git and 20 µs late-hit targets. **Keep the VM opt-in** until publication latency and the remaining host boundaries are better understood.

## What the prototype implements

The compiler walks existing function forms, including pre-expanded macros. It emits private Zig instructions and parallel exit paths, without a bytecode file, loader or independent verifier. It caches up to 64 plans per heap. Free reads use the source lookup rules. Unsupported operations return to source before execution. Failed primitive guards publish the last operand as a value with the original call pending.

The compiler limits inline argument lists to 16 operands, expressions to 32 levels, and functions to 512 instructions and 128 slots. An `apply` from source can supply more than 16 values to a variadic function. A full window (2,048 callers or 32,768 words) publishes the suspended callers and starts the already-counted callee body in source. Singleton `DO` uses the ordinary window, preserving the four visible frames per row without a specialized history log. At callee entry the VM checks the heap allocation budget. The collector forwards live registers, prompt tags and handlers, activation environments, dynamic templates and reachable code dependencies. It invalidates stale keys and the VM discards the cache on returning to source after collection.

The [tests](core/step.zig) cover crossed prompts under moving GC, shared mutable bindings across resumes, indirect call counters, overflow without replay, edited code, deep recursion and fuel. They also warm a caller, edit its callee under a finite budget, reload an independent tape, share one plan across 80 closures and exceed the cache capacity. The [Wasm test](core/wasm-gc.mjs) reenters Wisp during a JS import, changes a warmed callee and checks both the nested and outer calls.

The rest of this document records the initial experiment and target design. Compact encoding and the specialized history log are proposals.

## What the hand-assembled loop measured

One [Git summary](benchmarks/cross-language/embedded/changes.wisp) over 1,000 actual file changes took **77,813 evaluator steps and allocated 24,202 continuation frames** in a separate instrumented run. Zero captures. Zero collections. Changing the cost of copying a frame cannot remove the work of building it.

I hand-assembled just `summarize` into 20 four-byte instructions. It still walks Wisp cons cells on the stock columnar heap, checks types and signed 31-bit addition, increments the real `summarize` and inlined `nil?` call counters, and returns a Wisp list. The generated x86-64 code fetches four bytes and dispatches through an indirect jump. It also saves nine Wisp words per row for the debugger. Here's what that buys us:

| Median time per summary | Source evaluator | Hand-assembled loop | Loop range |
|---|---:|---:|---:|
| 20 rows | 73.0 µs | 0.675 µs | 0.623–2.46 µs |
| 1,000 rows | 3,399 µs | 40.8 µs | 31.1–69.0 µs |

[Raw samples](benchmarks/cross-language/embedded/dispatch.jsonl) · [Reproduce](benchmarks/cross-language/embedded/REPRODUCE.md#isolate-the-bytecode-loop). Linux Xeon, Zig 0.16.0 ReleaseFast, LLVM, libc. Twelve processes per size, 800 or 16 jobs per batch. Each loads and runs the script once, then times source `refresh` first and the loop second on the same heap. The kernel checks every answer against source inside its timer; the harness checks its call counts and saved list cursors afterward. The source timer includes the guest driver and collections. The kernel uses a native driver and preallocated history; no GC, compilation, invalidation, suspension, error recovery or frame reconstruction. The ordering can favor the kernel. Ignore the separate profile row for timing.

**This measures the cost of dispatch and data work under favorable assumptions.** Compare languages using the paired whole-script results above.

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

The original 100,000-step interval was barely more than one summary. Unlimited evaluation now shares a byte budget across calls and evaluations. [Tidy](core/tidy.zig) moves the live words directly rather than expanding thousands of frames on each collection.

## What to take from nxtui

Keep the distinction between a function and its executable, checked construction, and batching from nxtui [0020](https://github.com/mbrock/nxtui/blob/b93a237/rfc/new/rfc-0020-wisp-semantic-code-and-bytecode.md), [0021](https://github.com/mbrock/nxtui/blob/b93a237/rfc/new/rfc-0021-wisp-lowered-code.md) and [0022](https://github.com/mbrock/nxtui/blob/b93a237/rfc/new/rfc-0022-wisp-control-stack-cache.md). Skip a second tree interpreter. In the [direct runs](benchmarks/cross-language/embedded/README.md#the-c-port-narrows-the-gap-but-does-not-close-it), even Clang's lowered evaluator took 23.9 ms on TAK and 50.3 µs on a route hit. A frame cache still executes the transitions. Flat code can eliminate argument stepping, repeated lookup and parameter scanning together. Preserve Zig's live source semantics and image format independently of the port.

## Build the exit before the optimizer

1. **Prove one exit.** Try compiled entry before binding in `Step.callValues` and in the zero-argument `Step.call` path used by prompt thunks. Leave source `way/meta` below it. Hand-emit `emit`'s caller, force the stop, inspect the frame and resume twice. Collect and round-trip through the existing tape between resumes, discard all compiled code and repeat. Then force publication at each possible exit and compare source values, condition payloads, side-effect order, counts, scope aliases and debugger walks. Include a non-tail caller and shared mutable lexical storage.
2. **Compile the summary from source.** No recognition of benchmark names. Exercise empty input, sizes 99/100/101, signed values, overflow late in a row, redefinition in an operand, modified pending arguments and a collection at every exit. Confirm zero heap frame and scope allocations on the ordinary inner path within the window. Verify the four frames per row on forced capture. Time with guards, polling, counters and log enabled; report compile time, cache size, misses, bytes published and cold break-even separately.
3. **Make it earn default status.** Add ordinary non-tail calls for TAK and the real continuation router, including both prompt levels. A single late hit took 3,002 source steps and eight captures (`wisp-bench router-hit 1` with counters). Measure that path unchanged. Run the existing continuation, debugger and image tests in both modes, compare native and Wasm, force tiny windows and collect between resumes. Track the [known suspended-error failure](benchmarks/heap/README.md) separately; agreement on a trap is not acceptance.

Proposed gates, **not predictions**: in the [same incremental script harness](benchmarks/cross-language/embedded/measure.py), first get the guarded 1,000-row case under 270 µs and TAK under 12 ms (roughly ten times the earlier Lua costs). Require a late route hit below 20 µs with the original effects, no regression on deep repeated capture, and report p95/p99 publication pauses and retained bytes at fixed live sizes. Run paired builds with identical heap, backend and GC policy. If the loop wins but the router doesn't, measure crossings and frame expansion before adding more opcodes. If the semantic comparisons fail, stay on source.
