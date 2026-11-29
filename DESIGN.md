# Design notes

Personal, exploratory language project. Implemented in OCaml.

## Core idea

Separate **decisions** from **implementation**.

- A decision declares a function's signature, effects, contracts and intent.
- Its body is a hole (`?`) filled by hand, by meta code, or by an LLM.
- Bodies are checked against their decisions.

```lisp
(decide load-config
  :type      (fn (str) (result config error) ! {io})
  :allocates once
  :intent    "parse JSON at startup; config is immutable afterwards"
  :body      ?)
```

## Architecture

- Two levels, Terra-style:
  - **meta**: dynamic language, runs at compile time, generates core code
  - **core**: C-like language that bodies are written in
- Separate meta/core forms with explicit quote/splice.
- Syntax: plain s-expressions (no indentation sensitivity). Comments: `--` to end of line.
- Quote syntax (reader): `` `x `` → `(quasiquote x)`, `,x` → `(unquote x)`, `,@x` → `(unquote-splicing x)`. Only meta code may use it; `` ` `` and `,` are not symbol characters.
- Target: C, compiled with `cc -O2 -fno-builtin`. Generated C uses GNU statement expressions.
- The runtime is a separate C file (`prat_rt.h`, `prat_rt.c`), so generated programs see no libc declarations and `extern` can reuse libc names. Projects keep intermediates (generated C, runtime, `prat_rt.o`) in `build/`; a single file is built in a temporary directory that is removed (`prat -k` keeps it).
- Memory: Boehm GC (`GC_malloc`, linked with `-lgc`).
- Runtime errors (out-of-range index, negative `make` length) print a message and exit with code 2, like Go panics.
- C calls: anyone may declare `extern` functions.
- Single-threaded.
- The core language is designed first.

## Core language

### Types

- Scalars: `i8`–`i64`, `u8`–`u64`, `f32`, `f64`, `bool`, `unit`
- `(ptr T)`, structs, sum types (tagged unions)
- Fixed arrays `(array T N)`, slices `(slice T)`
- Slices are `{ptr, len}` views over GC-allocated elements; copying a slice shares its elements.
- Function types: `(fn (A B) R ! {effects})`
- `never`: bottom type of `break`, `continue` and `return`; fits any expected type. Not writable in source yet.
- Strings: Go-style. `str` is an immutable `{ptr, len}`, UTF-8 by convention; conversions copy.
- `buf`: growable byte buffer for building strings; a reference, so copies share it.
- `(vec T)`: growable vector; a reference, so copies share it. `len`, `at`, `set at` and `for` work as on slices; `std/vec` has `push`, `pop` (returns `option`) and `to-slice` (copies).
- `(map K V)`: built-in hash map (like Go); a reference, so copies share it. Keys: integers, `bool`, `str` (no floats). Iteration order is unspecified.
- Equality: nominal for named types, structural for unnamed (like Go).
- Monomorphic code. Generic enums are built in: `(defenum (option T) ...)`, used as `(option i64)`, monomorphized per instantiation. Other generics are meant to be meta functions (e.g. `(vec i64)`), memoized.
- Integer literals take their type from context (default `i64`) and are range-checked; where a float is expected they become floats.
- Hex integer literals: `0x1F`, `-0x10`; above `i64` range they are unsigned like large decimals.
- String escapes: `\n \t \r \0 \" \\`, `\xNN` (one byte), `\u{...}` (a code point, 1–6 hex digits, encoded as UTF-8). Inside strings `\0` is NUL; the character literal `\0` is the digit.
- Character literals: `\a`, `\(`, `\é`, `\newline`, `\space`, `\tab`, `\return`, `\u` + four hex digits. A character literal is an integer literal holding the code point (default `i32`); where an 8-bit type is expected it must be ASCII.
- Float literals default to `f64`, `f32` where expected. `%` is integer-only; `=` on floats follows IEEE (NaN ≠ NaN).
- Conversions are explicit only: `(as T e)` between numeric types; the operand's type is inferred. Integer narrowing truncates; float → int saturates (NaN → 0), like Rust.
- `(str x)` on floats prints the shortest round-trip decimal: fixed notation when the decimal exponent is in `-5 ≤ exp < 17` (whole numbers end in `.0`), exponent notation otherwise (`1e+20`, `1e-06`).
- `(str/parse-f64 s)` / `(str/parse-i64 s)` return `option`, via C `strtod`/`strtoll`; the whole string must be consumed. Core builtins and the future std rely on C where it makes sense.
- Integer arithmetic wraps for every width. Integer division or remainder by zero is a runtime error (exit 2); signed `MIN / -1` wraps.
- Integer literals above `i64` range (up to `2^64-1`) are unsigned and fit only `u64` (or floats).
- `unit` is a one-byte dummy value in C.

### Core forms

Expression-based. Illustrative syntax:

```lisp
(defn name ((x T) ...) R ! {effects} body)
(extern name ((x T) ...) R ! {effects})
(let ((x e) (y T e) ...) body)
(var x e)  (var x T e)  (set x e)
(if c a b)  (cond (c e ...) ... (else e ...))  (when c e ...)  (unless c e ...)
(match e ((some x) ...) ((none) ...))
(while c body)  (break)  (continue)
(for (i lo hi) body)  (for (x xs) body)
(do e1 ... en)
(return e)  (return)
(new T e)  (make (slice T) n)  (make buf)  (make (map K V))  (slice T e ...)  (map K V (k v) ...)
(map/get m k)  (map/put m k v)  (map/del m k)  (for ((k v) m) body)    ; from std/map
(. s field)  (at xs i)  (set (at xs i) v)  (set (. s field) v)
(defstruct point (x i64) (y i64))
(point 1 2)  (point :y 2 :x 1)
(defenum shape (circle (r i64)) (rect (w i64) (h i64)) (empty))
(shape.circle 5)  (shape.rect :w 1 :h 2)  shape.empty
(match s ((circle r) ...) ((rect _ h) ...) (_ ...))
```

- Structs are named, nominal value types: passing or assigning copies them.
- Construction is positional or named with keywords (all fields required, any order, evaluated as written). Symbols starting with `:` are keywords and cannot be names.
- Field writes need a path rooted at a `var`: `(set (. (. r max) x) 5)`.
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
- `while` and `for` have type `unit`.
- Bodies of `defn`, `let`, `while`, `for`, `match` arms, `cond` branches and `when`/`unless` are implicit `do` blocks. `if` branches are single expressions.
- `cond` with `else` has a value (branches must agree); without `else`, and `when`/`unless`, have type `unit`. They desugar to `if`, so errors mention `if` branches.
- `for (i lo hi)` is half-open (`lo <= i < hi`), step 1. Bounds are evaluated once and share one integer type, which is `i`'s type. `i` is immutable.
- `for (x xs)` iterates over a slice; `x` is an immutable copy of each element. The slice is evaluated once.
- `(slice T e ...)` allocates a new slice; `(slice T)` is empty. `(make (slice T) n)` allocates `n` zero elements, and is allowed only when `T` has a natural zero: numbers, `bool`, `unit`, `str` (empty), slices (empty), `option` (`none`), and structs whose fields all have one. Other slices are built with a `vec` (`push`, then `to-slice`) or written as literals. Reference types (`buf`, `map`, `vec`, `error`) and other enums have no zero, so null references never exist.
- `at` takes any integer index and is bounds-checked. Indexing uses `at` rather than `(xs i)`, keeping one meaning for call syntax.
- `len` works on strings, slices and `buf`. `=` and `!=` work on integers, `bool`, `unit` and `str` only.
- `(str x)` converts integers, `bool` (`true`/`false`) and `buf` to a new string.
- `(str/concat s ...)` joins strings with a single allocation.
- `(str/append b s)` appends a string to a `buf`.
- Global built-ins are kept to the universal ones: `len`, `at`, `str`, the `error` constructor, `error-as` (syntax: takes a type), operators. Everything else lives in built-in `std` packages, so it doesn't take names from users:
  - `std/io`: `print`, `println`
  - `std/str`: `concat`, `sub`, `append`, `append-rune`, `parse-f64`, `parse-i64` (home of `str` and `buf`)
  - `std/map`: `get`, `put`, `del`
  - `std/vec`: `push`, `pop`, `to-slice`
  - `std/error`: `msg`, `cause`
- Method sugar: `(x.f args...)`, where `x` is a variable of type `T`, calls `f` from `T`'s home package with `x` first: `(s.sub 0 3)`, `(b.append "x")`, `(m.get k)`, `(e.msg)`, `(p.norm)`. Home packages: `str`/`buf` → `std/str`, maps → `std/map`, vecs → `std/vec`, `error` → `std/error`, structs and enums → their own package. The function's first parameter must have type `T`; exports apply; no import is needed. The receiver must be a variable. One package can have only one function per name, so two types in one package cannot share a method name.
- Strings, Go-style: `(at s i)` is a byte (`u8`), `(str/sub s lo hi)` a substring by byte offsets (shares bytes, bounds-checked). `(for (c s) ...)` iterates code points (`i32`), decoding UTF-8; invalid bytes yield U+FFFD. `(str/append-rune b c)` appends a code point as UTF-8.
- `(map/get m k)` returns `(option V)`. `put`/`del` write. `(for ((k v) m) ...)` iterates a map. Changing a map while iterating over it is unspecified.
- `(return)` is allowed only in functions returning `unit`.
- Operators are calls to built-ins, all binary except `not`: `+ - * / %`, `< <= > >=`, `= !=`, `and or not`.
- `=` on strings compares bytes.
- Entry point: `(defn main () i64 ...)`; its result is the exit code.

### Effects

- Labels only; handlers may come later if needed.
- Built-in: `io`. User-definable labels allowed.
- Mutation is not an effect (like Go): a check that can always be worked around was not worth its complexity.
- Errors are values, not effects: a function that can fail returns a `result` (like Go's `(T, error)`); see Errors.
- Written at decisions, inferred inside bodies. Until `decide` exists, every `defn` declares its effects.
- A body may only call functions whose declared effects it declares too.
- `defn` without `!` is pure. `extern` without `!` may have any effect, so only `main` can call it.
- `main` may use any effect without declaring it.
- Declared but unused effects produce a warning.
- Allocation is not an effect: `:allocates` is a decision attribute, checked syntactically (allocation is always explicit).

## Modules, projects and dependencies

Implemented: single-file rule (single files may import built-in `std` packages), `project.prat` with targets and defaults, packages, root-relative qualified imports, cycle detection, `prat build [target]` into `build/<target>`, aliases and selected imports, exports and abstract types. Not yet: hiding, `vendor/`, `std`.

### Single files and projects

- `prat file.prat` compiles one file only if it imports nothing but `std` and defines `main`. Anything else is an error that points to the project.
- A project is marked by `project.prat` at its root. The compiler finds it by searching upward from the file or directory being compiled, never from the working directory.
- `project.prat` is data, never evaluated: a `(project ...)` value built from tool-defined struct types.

```lisp
(project
  :targets (slice target
             (target :name "app" :main "main.prat")
             (target :name "tool" :main "cmd/tool/main.prat"))
  :deps (slice dep
          (dep :name "json" :source "https://git.example.com/json"
               :rev "v1.4.2" :hash "sha256-9f3a...")))
```

- Defaults: `(project)` alone is valid; without `:targets` there is one target, `main.prat`, named after the project directory; `:deps` is empty.
- A target has a name and a main file. Output directory and C libraries to link may come later as optional fields.

### Packages and imports

- A directory is a package; all its `.prat` files share one namespace.
- Imports are root-relative, Haskell-style: `(import "utils/json")` resolves from the project root. No relative paths.
- The first path segment decides what an import means:
  - `std/...` is the standard library shipped with the compiler (`std` is reserved);
  - a dependency name from `:deps` resolves into `vendor/<name>/...`;
  - anything else is a directory under the project root.
  A top-level directory named `std` or like a declared dependency is an error.
- Other packages' names are qualified with the last path segment: `json/parse`. (`.` is taken by enum variants.)
- Import forms: qualified by default, aliases `(import "utils/json" :as j)`, selected unqualified names `(import "utils/json" (parse render))`; both can be combined. A selected name may not clash with the package's own definitions, another import or a local binder. Hiding is deferred.
- Import cycles are forbidden.

### Exports

- `(export parse render value (shape ..))`, Haskell-style.
- A plain type name exports the type abstractly: other packages can name it and pass values, but not construct, access fields, set fields or `match`.
- `(shape ..)` exports the type with its fields or variants.
- An exported signature, and the fields or variants of a `(type ..)` export, may only mention exported types.
- In a package with `export` forms, every type not exported with `(..)` is abstract outside the package: no construction, field access, field writes or `match` there.
- A package without `export` exports everything. `export` forms in several files of a package are combined.

### Dependencies

- No central registry. A dependency is identified by its content hash; `:source` says where it comes from and `:rev` is an informational label (tag or date).
- Vendored: dependencies are copied into `vendor/` and committed. Builds never touch the network; fetching, updating and verifying are explicit commands, and the build can verify vendored code against the hashes.
- Flat: one copy per dependency name, including transitive dependencies. Conflicts (two packages wanting different hashes of one dependency) are resolved by hand, with labels shown to help.
- No code runs when dependencies are fetched.

## Errors

Implemented.

- Errors are values carried in `result`, like Go's `(T, error)`. There is no failure effect.
- `?` propagates errors, like Go's `if err != nil { return err }` in one form:
  - `(? f args...)` calls `f` and unwraps the `ok` value, or returns the error from the enclosing function;
  - `(? x)` unwraps a variable, `(? (expr ...))` an arbitrary expression (a symbol head naming a function means a call; one naming a variable means that value).
  - Allowed only in functions returning a `result` (or an `option`, for `option` values).
- `error`: built-in common error type, so different errors can flow through one signature (like Go's `error` interface).
  - An `error` value holds a message, an optional cause (the error it wraps), and optionally the original typed value.
  - `(error "msg")` creates one; `(error "context" cause)` wraps one: the message becomes `"context: <cause message>"`.
  - `(error/msg e)` returns the full message; `(error/cause e)` returns `(option error)` (from `std/error`).
  - `(error-as e parse-error)` returns `(option parse-error)`, searching the cause chain (Go's `errors.As`). Enums serve as sentinels.
  - `?` converts an error to `error` when the enclosing function returns `error`; otherwise error types must match.
  - A type converts to `error` only if declared: `(deferror parse-error render-parse-error)` names its message function, which must be pure, of type `(T) -> str`, and in the same package as the type. The message is computed when converting.
- Handle errors where they are still typed; convert to `error` when propagating upward for reporting.

## Implemented so far

Pipeline: reader (ocamllex) → AST → type and effect checker → typed AST → C → `cc`.

- Types: integers, `f32`, `f64`, `bool`, `unit`, `str`, `buf`, slices, vecs, maps, structs, enums, `never` (internal).
- Forms: `defn`, `extern`, `defstruct`, `defenum`, `match`, `cond`, `when`, `unless`, `let`, `var`, `set`, `do`, `if`, `while`, `for` over ranges and slices, `break`, `continue`, `return`, `as`, `slice`, `make`, `at`, calls.
- Built-in std packages (`lib/std.ml`): `std/io`, `std/str`, `std/map`, `std/vec`, `std/error`.
- Effect checking as described above.
- Prelude (embedded in the compiler, `lib/prelude.ml`): `option`, `result`.
- Projects and packages (see above): `lib/project.ml`, `lib/resolve.ml`, `lib/build.ml`.
- C interop: `extern` signatures use C-compatible types only: integers, floats, `bool`, `(ptr T)`, and `unit` as a return type (C `void`). `(ptr T)` is opaque (C `void *`): prat code can store, pass and compare pointers, but never dereference them. `null` takes its pointer type from context. `(data x)` gives the data pointer of a slice, vec, str or buf; `str/to-c` makes a NUL-terminated copy; `str/from-c` copies a C string (null is a runtime error). Memory passed to C belongs to prat's GC: if C keeps a pointer after the call, prat must keep the value alive. Anyone may declare `extern`.
- Errors and warnings carry source positions: `file:line:col: message` (reader, parser, checker and resolver). Errors inside a body point at the innermost form; declaration-level errors point at the declaration.
- Tests: dune cram tests in `test/`. Examples in `examples/`.

## Open questions

- `typeof`: can meta code ask the core checker for types?
- Shape of `decide`; where filled bodies live (inline, separate file, lockfile); hole lifecycle and staleness.
- Spec ladder scope: types, effects, examples, properties, reference implementations.
- Minimal meta API; meta code purity and capabilities (e.g. restricted file reads).
- Core ↔ meta value mapping (for testing bodies against specs).
- Exact `import`/`export` syntax (hiding, aliases); how files of a package are compiled together.
- Exponent syntax for float literals (`1e20`).
- Generic structs.
- Nested patterns and equality on enums.
- Structs: recursive structs (need pointers), equality, default field values, writing a field of a slice element.
