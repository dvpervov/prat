# Design notes

Personal, exploratory language project. Implemented in OCaml.

## Core idea

Separate **decisions** from **implementation**.

- A decision declares a function's signature, effects, contracts and intent.
- Its body is a hole (`?`) filled by hand, by meta code, or by an LLM.
- Bodies are checked against their decisions.

```lisp
(decide load-config
  :type      (fn (str) config ! {io (fail {not-found denied})})
  :allocates once
  :intent    "parse JSON at startup; config is immutable afterwards"
  :body      ?)
```

## Architecture

- Two levels, Terra-style:
  - **meta**: dynamic language, runs at compile time, generates static code
  - **static**: C-like language that bodies are written in
- Separate meta/static forms with explicit quote/splice.
- Syntax: plain s-expressions (no indentation sensitivity). Comments: `--` to end of line.
- Target: C, compiled with `cc -O2`. Generated C uses GNU statement expressions.
- Memory: Boehm GC (`GC_malloc`, linked with `-lgc`).
- Runtime errors (out-of-range index, negative `make` length) print a message and exit with code 2, like Go panics.
- C calls: anyone may declare `extern` functions.
- Single-threaded.
- Static language is designed first.

## Static language

### Types

- Scalars: `i8`–`i64`, `u8`–`u64`, `f32`, `f64`, `bool`, `unit`
- `(ptr T)`, structs, sum types (tagged unions)
- Fixed arrays `(array T N)`, slices `(slice T)`
- Slices are `{ptr, len}` views over GC-allocated elements; copying a slice shares its elements.
- Function types: `(fn (A B) R ! {effects})`
- `never`: bottom type of `break`, `continue` and `return`; fits any expected type. Not writable in source yet.
- Strings: Go-style. `str` is an immutable `{ptr, len}`, UTF-8 by convention; conversions copy.
- `buf`: growable byte buffer for building strings; a reference, so copies share it.
- `(map K V)`: built-in hash map (like Go); a reference, so copies share it. Keys: integers, `bool`, `str` (no floats). Iteration order is unspecified.
- Equality: nominal for named types, structural for unnamed (like Go).
- Monomorphic code. Generic enums are built in: `(defenum (option T) ...)`, used as `(option i64)`, monomorphized per instantiation. Other generics are meant to be meta functions (e.g. `(vec i64)`), memoized.
- Integer literals take their type from context (default `i64`) and are range-checked; where a float is expected they become floats.
- Float literals default to `f64`, `f32` where expected. `%` is integer-only; `=` on floats follows IEEE (NaN ≠ NaN).
- Conversions are explicit only: `(as T e)` between numeric types; the operand's type is inferred. Integer narrowing truncates; float → int saturates (NaN → 0), like Rust.
- `(str x)` on floats prints the shortest round-trip decimal; whole numbers end in `.0`.
- Integer arithmetic wraps for every width.
- `unit` is a one-byte dummy value in C.

### Core forms

Expression-based. Illustrative syntax:

```lisp
(defn name ((x T) ...) R ! {effects} body)
(extern name ((x T) ...) R ! {effects})
(let ((x e) (y T e) ...) body)
(var x e)  (var x T e)  (set x e)
(if c a b)
(match e ((some x) ...) ((none) ...))
(while c body)  (break)  (continue)
(for (i lo hi) body)  (for (x xs) body)
(do e1 ... en)
(return e)  (return)
(new T e)  (make (slice T) n)  (make buf)  (make (map K V))  (slice T e ...)  (map K V (k v) ...)
(get m k)  (put m k v)  (del m k)  (for (k v m) body)
(. s field)  (at xs i)  (set (at xs i) v)  (set (. s field) v)
(defstruct point (x i64) (y i64))
(point 1 2)  (point :y 2 :x 1)
(defenum shape (circle (r i64)) (rect (w i64) (h i64)) (empty))
(shape.circle 5)  (shape.rect :w 1 :h 2)  shape.empty
(match s ((circle r) ...) ((rect _ h) ...) (_ ...))
```

- Structs are named, nominal value types: passing or assigning copies them.
- Construction is positional or named with keywords (all fields required, any order, evaluated as written). Symbols starting with `:` are keywords and cannot be names.
- Field writes need a path rooted at a `var`: `(set (. (. r max) x) 5)`. They are local writes, not `mut`.
- `defstruct` defines a named struct; `(struct ...)` is reserved for anonymous struct types.
- Enums (`defenum`) are tagged unions and value types. Variants have named fields and are constructed qualified (`enum.variant`), positionally or with keywords. Names cannot contain `.`.
- Type arguments of a generic enum constructor come from the expected type (Zig-style result type), otherwise from the field values. `option.none` without an expected type needs an annotation: `(x (option i64) option.none)`.
- `match` must be exhaustive (every variant, or a final `_`). Patterns bind fields positionally; `_` ignores a field. Arms are top-level only (no nested patterns).

- One namespace for functions and variables: a parameter, `let`, `var` or `for` name may not be a function or built-in name.

- `let` is sequential; types are inferred, annotations optional.
- No shadowing: rebinding a name in scope is an error.
- `do` discards the values of all but the last expression (Go-style).
- Evaluation order is left to right: call arguments, operator operands, `for` bounds. `and`/`or` short-circuit.
- `var` appears directly inside `do`; it is visible in the rest of that `do`. Annotation optional.
- `set` works on `var`s only (not parameters or `let` bindings) and has type `unit`.
- `while` and `for` have type `unit`; bodies are single expressions.
- `for (i lo hi)` is half-open (`lo <= i < hi`), step 1. Bounds are evaluated once and share one integer type, which is `i`'s type. `i` is immutable.
- `for (x xs)` iterates over a slice; `x` is an immutable copy of each element. The slice is evaluated once.
- `(slice T e ...)` allocates a new slice; `(slice T)` is empty. `(make (slice T) n)` allocates `n` zeroed elements.
- `at` takes any integer index and is bounds-checked. Indexing uses `at` rather than `(xs i)`, keeping one meaning for call syntax.
- `len` works on strings, slices and `buf`. `=` and `!=` work on integers, `bool`, `unit` and `str` only.
- `(str x)` converts integers, `bool` (`true`/`false`) and `buf` to a new string.
- `(concat s ...)` joins strings with a single allocation.
- `(append b s)` appends a string to a `buf`.
- Strings, Go-style: `(at s i)` is a byte (`u8`), `(sub s lo hi)` a substring by byte offsets (shares bytes, bounds-checked). `(for (c s) ...)` iterates code points (`i32`), decoding UTF-8; invalid bytes yield U+FFFD. `(append-rune b c)` appends a code point as UTF-8.
- `(get m k)` returns `(option V)`. `put`/`del` write and carry `mut` (unless the map is fresh). `(for (k v m) ...)` is told apart from a range `for` by the type of `m`. Changing a map while iterating over it is unspecified.
- `(return)` is allowed only in functions returning `unit`.
- Operators are calls to built-ins, all binary except `not`: `+ - * / %`, `< <= > >=`, `= !=`, `and or not`.
- String built-ins: `print`, `println`, `len`. `=` on strings compares bytes.
- Entry point: `(defn main () i64 ...)`; its result is the exit code.

### Effects

- Labels only; handlers may come later if needed.
- Built-in: `io`, `fail`, `mut`. User-definable labels allowed.
- `mut`: writes through pointers/slices/buffers, e.g. `(set (at xs i) v)`, `(append b s)`. Writes to `var` locals are free.
- Writes into a value allocated by a `let` binding in the same function (`make`, slice literal) are not `mut`: nobody else can observe them. `var` bindings and aliases do not qualify.
- `fail` carries a Zig-style set of tags, no payload: `(fail {not-found denied})`. Sets merge.
- Rich errors (e.g. parser positions): return a `result` sum type as data.
- Written at decisions, inferred inside bodies. Until `decide` exists, every `defn` declares its effects.
- A body may only call functions whose declared effects it declares too. `fail` tags are compared one by one.
- `defn` without `!` is pure. `extern` without `!` may have any effect, so only `main` can call it.
- `main` may use any effect without declaring it.
- Declared but unused effects produce a warning.
- Allocation is not an effect: `:allocates` is a decision attribute, checked syntactically (allocation is always explicit).

## Implemented so far

Pipeline: reader (ocamllex) → AST → type and effect checker → typed AST → C → `cc`.

- Types: integers, `f32`, `f64`, `bool`, `unit`, `str`, `buf`, slices, maps, structs, enums, `never` (internal).
- Forms: `defn`, `extern`, `defstruct`, `defenum`, `match`, `let`, `var`, `set`, `do`, `if`, `while`, `for` over ranges and slices, `break`, `continue`, `return`, `as`, `slice`, `make`, `at`, calls.
- String built-ins: `print`, `println`, `len`, `str`, `concat`, `append`, `at`, `sub`, `append-rune`.
- Effect checking as described above.
- Prelude (embedded in the compiler, `lib/prelude.ml`): `option`.
- Tests: dune cram tests in `test/`. Examples in `examples/`.

## Open questions

- `typeof`: can meta code ask the static checker for types?
- Shape of `decide`; where filled bodies live (inline, separate file, lockfile); hole lifecycle and staleness.
- Spec ladder scope: types, effects, examples, properties, reference implementations.
- Minimal meta API; meta code purity and capabilities (e.g. restricted file reads).
- Static ↔ meta value mapping (for testing bodies against specs).
- Dependencies (Go-style).
- Exponent syntax for float literals (`1e20`).
- Generic structs; whether `result` should join `option` in the prelude.
- Zero `map` values (e.g. inside `(make (slice (map K V)) n)`) are null references, like `buf`.
- Nested patterns and equality on enums.
- Structs: recursive structs (need pointers), equality, default field values, writing a field of a slice element.
- Zero `buf` values (e.g. inside `(make (slice buf) n)`) are null references.
