# atomic-protocol

Portable atomic operations for [cl-stack](https://github.com/egao1980/cl-stack): references, 64-bit counters, flags, a lock-free stack, and CAS on places where the Lisp has it. Lock-free on SBCL, CCL, ECL and ABCL; a lock-based fallback keeps it loading and correct anywhere else.

```lisp
(asdf:load-system "atomic-protocol")

;; a queue any thread can push to (finalizers too); the drain takes everything
(defvar *pending* (stack-atomic:make-atomic-reference :value '()))
(stack-atomic:atomic-push item *pending*)
(dolist (x (stack-atomic:atomic-pop-all *pending*)) (handle x))   ; newest first

;; counters
(defvar *hits* (stack-atomic:make-atomic-integer))
(stack-atomic:atomic-integer-incf *hits*)        ; → 1

;; any value, update retried on contention
(defvar *config* (stack-atomic:make-atomic-reference :value '()))
(stack-atomic:atomic-reference-update *config* (lambda (old) (acons :k 1 old)))

;; one-shot
(defvar *started* (stack-atomic:make-atomic-flag))
(unless (stack-atomic:atomic-flag-test-and-set *started*) (start))

;; CAS on a place, where this Lisp supports it
(when (stack-atomic:atomic-place-supported-p :car)
  (stack-atomic:cas (car cell) old new))

(stack-atomic:atomic-implementation)            ; → :sbcl :ccl :ecl :abcl or :locks
```

## API

Package `atomic-protocol`, nickname `stack-atomic`.

| | |
|--|--|
| `(atomic-implementation)` | `:sbcl` `:ccl` `:ecl` `:abcl` (lock-free) or `:locks` |
| `(memory-barrier &optional (kind :full))` | order memory accesses on the calling thread → one value, `nil` |
| `(make-atomic-reference &key value)` · `atomic-reference-p` | a cell holding any object |
| `(atomic-reference-value r)` · `(setf (atomic-reference-value r) v)` | read · write |
| `(atomic-reference-compare-and-set r old new)` | store if the value is `eq` to `old` → T / NIL |
| `(atomic-reference-swap r new)` | store → previous value |
| `(atomic-reference-update r function)` | store `(funcall function old)`, retried on contention → new value |
| `(atomic-push item r)` · `(atomic-pop r)` · `(atomic-pop-all r)` | lock-free stack on a reference holding a list → new list · `(values item present-p)` · the whole list |
| `(make-atomic-integer &key (value 0))` · `atomic-integer-p` | signed 64-bit integer |
| `(atomic-integer-value i)` · `setf` | read · write |
| `(atomic-integer-incf i &optional (delta 1))` · `atomic-integer-decf` | → new value, wraps at 64 bits |
| `(atomic-integer-compare-and-set i old new)` | store if the value is `=` to `old` → T / NIL |
| `(atomic-integer-swap i new)` | store → previous value |
| `(make-atomic-flag &key value)` · `atomic-flag-p` · `atomic-flag-value` | a boolean |
| `(atomic-flag-test-and-set f)` · `(atomic-flag-clear f)` | set → T if it was set already · clear → NIL |
| `(cas place old new)` | macro: store if `eq` → T / NIL; places below |
| `(atomic-place-supported-p kind)` | `:car` `:cdr` `:svref` `:symbol-value` `:struct-slot` |
| `atomic-error` · `unsupported-place` (`form` `kind` `implementation`) | conditions |

Integer arguments are `(signed-byte 64)`; anything else signals `type-error` (with `store-value` from `check-type`). Update functions may run more than once: keep them free of side effects.

### Memory barriers

`stack-atomic:memory-barrier` is a function. You can compute `kind` at runtime.

| Kind | Ordering across the call |
|---|---|
| `:read` | Earlier reads precede later reads. |
| `:write` | Earlier writes precede later writes. |
| `:full` (default) | All earlier reads and writes precede all later reads and writes. |

Every backend currently uses a full fence for all three kinds. Any other argument, including explicit `nil`, signals `type-error` with the original datum and offers no additional restarts.

For example, a writer can store a payload, call `(stack-atomic:memory-barrier :write)` and set an atomic flag. After seeing the flag, a reader calls `(stack-atomic:memory-barrier :read)` before reading the payload. A barrier alone cannot make a compound update atomic or wait for another thread.

## Implementations

| | reference / flag | integer | lock-free | `cas` places |
|--|--|--|--|--|
| SBCL (64-bit) | `sb-ext:compare-and-swap` on a struct slot | `sb-ext:atomic-incf` on a word slot (fetch-add); CAS on the word | yes | car, cdr, svref, symbol-value / special variables, struct slots |
| CCL | `ccl::conditional-store` on a struct slot | CAS loop on a boxed integer | yes | same; car / cdr through `ccl::%rplaca-conditional` / `%rplacd-conditional`, `(symbol-value s)` through `%symbol-binding-address` + `%store-node-conditional` (all in CCL 1.14's `lib/macros.lisp` / `level-0/l0-misc.lisp`) |
| ECL (≥ 16.1) | `mp:compare-and-swap` on a struct slot, with fences | CAS loop on a boxed integer | yes | same, through `mp:compare-and-swap` |
| ABCL | `java.util.concurrent.atomic.AtomicReference` | `AtomicLong` | yes | none |
| any other | one bordeaux-threads lock per object | same | no | none |

- Integers are signed 64-bit with two's-complement wrap on every Lisp, so `(1- (expt 2 63))` + 1 is `(- (expt 2 63))` everywhere. SBCL keeps a raw word, ABCL a Java `long`, CCL and ECL a fixnum or bignum kept in range. Fixnum width differs (ABCL 32-bit, CCL 61, SBCL / ECL 62), so a fixnum contract would not agree.
- ABCL: method objects are looked up once at load. `jcall` turns numbers, characters and strings into fresh Java values, so those go in through `java:ensure-java-object`, which hands Java the Lisp object itself. A Java object (`java:java-object-p`) would come back in a fresh wrapper, so it is stored in a small box and compared by `eq` on the wrapper. Every value comes back `eq` and compares by `eq`. Slots are read with `sys:structure-ref`: a defstruct reader costs ~30 ns on ABCL.
- ABCL cost (1.9.2, JDK 27, Apple M-series, one thread): read ~35 ns, CAS ~90 ns, CAS of a Java object ~135 ns, `atomic-integer-incf` ~85 ns, update ~165 ns, push + pop-all ~185 ns. Most of it is reflective `jcall` (~20 ns a call). SBCL for comparison: read ~2 ns, incf ~2 ns, push + pop-all ~6 ns.
- Writes (`setf`) go through a CAS on SBCL, CCL and ECL, so the store is ordered after earlier writes (safe publication on ARM64). Until 0.1.3 the SBCL `atomic-integer` write was a plain store, and a store-buffering test saw both threads read the old value (#6).
- ECL's `mp:compare-and-swap` is a relaxed CAS (a plain `cas` on arm64, no barrier). On ARM another core could see a pushed cons before its car and cdr: garbage, lost or doubled items. Every ECL CAS here has a full fence on each side, and a read an acquire fence (`__atomic_thread_fence`; a mutex lock and unlock in bytecodes). Fixed in 0.1.2.
- The `cas` place layer is optional. Anything other than the five kinds (`aref`, `gethash`, `slot-value`, …) signals `unsupported-place` while the macro expands, with the Lisp named. A one-argument form counts as `:struct-slot` only when the Lisp's own CAS expander takes it as a structure slot; `(cadr x)` or `(my-reader x)` signal with kind `:other` (#7, 0.1.3). A lexical variable gets the Lisp's own compile error. Place arguments, `old` and `new` are evaluated once, left to right.
- `:atomic-protocol-locks` on `*features*` before loading selects the lock fallback on any Lisp (the tests run that way too).

## Limits

- The standalone barrier leaves the ordering of existing atomic operations unchanged. They have no memory-order options.
- No `atomic-integer` wider than 64 bits; use an `atomic-reference` with `atomic-reference-update` for unbounded integers.
- No CAS on `slot-value`, `aref` or hash tables, even where a Lisp has it: they are not portable.
- 32-bit SBCL uses the lock fallback.

## Tests

`cl-repo test` (SBCL). CI also runs ECL, CCL and ABCL on Ubuntu, and ECL on an arm64 Mac (memory ordering only shows on ARM). Contention tests run N threads × M operations (exact counter totals, nothing lost or duplicated by push / pop-all / pop / swap), and the same harness first shows a racy counter losing updates.

## License

MIT
