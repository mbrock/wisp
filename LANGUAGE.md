# Writing Wisp

Paste this into the [interactive transcript](https://mbrock.github.io/wisp/?transcript).
Click **Run**. When the loop asks “Count 3?”, click **Fork image** and
answer **Yes**. Switch back to **Image 1** and answer **No**. The two results are
`(:START 15 :END)` and `(:START 12 :END)`.

```lisp
(collecting
  (emit! :start)
  (iterate next ((i 5) (sum 0))
    (if (eq? i 0) (emit! sum)
      (let ((count (or (not (eq? i 3))
                       (equal? "Yes" (choose "Count 3?" "Yes" "No")))))
        (call next (- i 1) (if count (+ sum i) sum)))))
  (emit! :end))
```

## What survives the next turn?

`iterate` evaluates the initial values in the surrounding scope. Inside
the body, `next` is a local function. Calling it abandons the current
turn and starts another with the supplied values, even from inside a
nested function. A normal return ends the loop. You choose the name:
[Starwake](web/cassette/starwake.wisp) calls it `sail`.

The loop installs a private prompt. Only `next` targets it. An unrelated
effect such as `choose` can still suspend the whole computation. An
ordinary recursive call inside a one-expression `let` can leave a return
frame visible to the debugger. Use `iterate` when a long-lived process
must drop those frames. This bounds the loop's control history. A list
you keep extending, or a closure that captures old inputs, still grows.

`collecting` handles `emit!` from any depth, in emission order, including
`nil`. The innermost collector wins. A saved image includes the collected
prefix. Use `map` when every input produces one output.

`with-handlers` installs deep effect handlers, **outermost first**. Each
receives the request, a function to resume with a value, and a function to
raise an error at the send site. The handler runs outside its own prompt,
so it can send outward. Resuming reinstalls the handler.

```lisp
(with-handlers ((:price (fn (x resume raise) (call resume (* 2 x))))
                (:price (fn (x resume raise) (call resume (send! :price (+ x 1))))))
  (list (send! :price 20) (send! :price 3)))  ; (42 8)
```

## Give ordinary vectors field names

```lisp
(deflayout basket count fruit)
(let ((b (make-basket 0 nil)))
  (dolist (x '(pear apple))
    (push! x (basket-fruit b))
    (inc! (basket-count b)))
  (list-from-vector b))                     ; (2 (APPLE PEAR))
```

`deflayout` defines macros: a positional constructor, readers and writers
such as `set-basket-count!`. A reader expands to `vector-get`. There is no
type tag, runtime registry or change to the saved vector. Field order is
part of any protocol that stores it. The [engine](core/lisp/engine.wisp)
keeps its public functions so existing callers can still pass `#'engine-state`.

`setf` accepts variables, `head`, `tail`, `vector-get` and layout fields.
`inc!` and `dec!` take an optional amount. `push!` takes the item first.
They evaluate computed addresses once and return the new value.

```lisp
(destructuring-bind (name (x y) &rest tags) '(boat (3 4) red fast)
  (list name (+ x y) tags))                 ; (BOAT 7 (RED FAST))
```

List patterns check the whole shape, including nested lists. `&rest`
shares the remaining proper list. `with-vector-elements` binds vector
slots. `letrec` creates all local bindings before evaluating their values
from left to right. Use `call` for a function stored in a variable:

```lisp
(letrec ((fact (fn (n) (if (<= n 1) 1 (* n (call fact (- n 1)))))))
  (call fact 5))                            ; 120
```

## Lists, absence and traversal

| Form | Result or convention |
| --- | --- |
| `(take n xs)`, `(drop n xs)` | Copy a prefix or share the suffix. Clamp `n` to the list bounds. |
| `(nth i xs)` | Zero-based. Signal `index-out-of-range` on a miss, so `nil` can be an element. |
| `(assoc key pairs)` | First original pair with an `equal?` key, or `nil`. |
| `(sort xs #'<)` | Stable list sort. Supply a strict ordering. Leaves the input intact. |
| `(append-map f xs)` | Concatenate the lists returned by `f` in input order. |
| `(for-each-indexed xs f)` | Call `f` with index and element, starting at zero, for a list or vector. |
| `(dolist (x xs) ...)`, `(dotimes (i n) ...)` | Visit a list or the integers from zero up to but excluding `n`. Return `nil`. |
| `(some? f xs)` | Return the first truthy result of `f`, or `nil`. |
| `(find xs f)`, `(take! inbox)` | Return `(value)` on success and `nil` on absence. |
| `(for-each-binding (env) f)` | Visit visible lexical names and values, innermost first, skipping shadowed bindings. |

`(when-present (x (take! inbox)) (handle x))` runs even for a message
containing `nil`. `cond` runs every expression in the selected clause and
returns the last result. A test-only clause returns its test value without
evaluating it again. `equal?` compares dotted pairs, but does not compare
cyclic structures.

## Numbers, text and inspection

Integers range from −1,073,741,824 to 1,073,741,823. `-3` and `+3` are
numbers; `-`, `+` and `-1st` remain symbols. Unary `-` negates. `/` rounds
down. `min`, `max`, `<=` and `>=` each take two arguments.

Strings can contain binary data. `string-length`, `string-nth`,
`string-slice` and `string-search` use **bytes**. `utf8-next` returns the
next byte offset or `nil` at the end. `utf8-length` counts Unicode scalar
values. `utf8-for-each` passes each scalar as a string. Invalid UTF-8
signals a condition. A scalar need not occupy one screen column.

```lisp
(collecting (utf8-for-each "aλ🚢" #'emit!)) ; ("a" "λ" "🚢")
(format nil "~a: ~d~~" "Change" -3)         ; "Change: -3~"
```

`format` returns a string for `nil`, writes to standard output for `t`,
or writes to a stream tag. It checks arguments before writing. `~a` emits
strings without quotes, `~s` uses `print-to-string`, `~d` requires an
integer, `~~` emits a tilde and `~%` a newline.

Use `describe-value` to show an unknown object. It marks cycles and shared
subtrees separately, limits depth to 16, visits at most 128 values and
writes at most 1,024 bytes. A preview is not a serialization. The transcript
keeps the original object for a later pick.

Use `gensym` for private macro bindings. Two symbols can both print as
`#:G` and still be distinct. They can be collected when no longer reachable.
Use `fresh-symbol!` when you want a key interned in the `KEY` package.

A tape includes its own Lisp definitions. Existing v0.9.0 images still run
with their saved library. Start with a fresh image to use the new vocabulary.
