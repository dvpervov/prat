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
- Memory: Boehm GC for now.
- C calls: anyone may declare `extern` functions.
- Single-threaded.
- Static language is designed first.

## Static language

### Types

- Scalars: `i8`–`i64`, `u8`–`u64`, `f32`, `f64`, `bool`, `unit`
- `(ptr T)`, structs, sum types (tagged unions)
- Fixed arrays `(array T N)`, slices `(slice T)`
- Function types: `(fn (A B) R ! {effects})`
- `never` (bottom type, for `return` in expressions)
- Strings: Go-style. `str` is an immutable `{ptr, len}`, UTF-8 by convention; separate mutable byte buffer; conversions copy.
- Equality: nominal for named types, structural for unnamed (like Go).
- Monomorphic. Generics are meta functions (e.g. `(vec i64)`), memoized.
- Integer literals take their type from context (default `i64`) and are range-checked.
- Conversions are explicit only: `(as T e)` between integer types; the operand's type is inferred, and the value truncates.
- Integer arithmetic wraps for every width.
- `unit` is a one-byte dummy value in C.

### Core forms

Expression-based. Illustrative syntax:

```lisp
(defn name ((x T) ...) R ! {effects} body)
(extern name ((x T) ...) R ! {effects})
(let ((x e) (y T e) ...) body)
(var x T e)  (set x e)
(if c a b)
(match e ((some x) ...) ((none) ...))
(while c body)
(for (i 0 n) body)  (for (x xs) body)
(do e1 ... en)
(return e)
(new T e)  (make (slice T) n)
(. s field)  (at xs i)
```

- `let` is sequential; types are inferred, annotations optional.
- No shadowing: rebinding a name in scope is an error.
- `do` discards the values of all but the last expression (Go-style).
- Operators are calls to built-ins, all binary except `not`: `+ - * / %`, `< <= > >=`, `= !=`, `and or not`.
- String built-ins: `print`, `println`, `len`. `=` on strings compares bytes.
- Entry point: `(defn main () i64 ...)`; its result is the exit code.

### Effects

- Labels only; handlers may come later if needed.
- Built-in: `io`, `fail`, `mut`. User-definable labels allowed.
- `mut`: writes through pointers/slices. Writes to `var` locals are free.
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

- Types: integers, `bool`, `unit`, `str`.
- Forms: `defn`, `extern`, `let`, `do`, `if`, `as`, calls.
- Effect checking as described above.
- Tests: dune cram tests in `test/`. Examples in `examples/`.

## Open questions

- `typeof`: can meta code ask the static checker for types?
- Shape of `decide`; where filled bodies live (inline, separate file, lockfile); hole lifecycle and staleness.
- Spec ladder scope: types, effects, examples, properties, reference implementations.
- Minimal meta API; meta code purity and capabilities (e.g. restricted file reads).
- Static ↔ meta value mapping (for testing bodies against specs).
- Dependencies (Go-style).
- Concrete syntax details (`for`, `match`, struct and sum type declarations).
- Possible refinement: writes into memory allocated in the same function don't count as `mut`.
