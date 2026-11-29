Well-typed program compiles:

  $ cat > ok.prat <<'X'
  > (defn is-even ((n i64)) bool (if (= n 0) true (is-odd (- n 1))))
  > (defn is-odd ((n i64)) bool (if (= n 0) false (is-even (- n 1))))
  > (defn logic ((a bool) (b bool)) bool (and (or a b) (not (= a b))))
  > (defn main () i64 (if (logic true false) 1 0))
  > X
  $ prat ok.prat

Errors:

  $ printf '(defn f ((x i64)) i64 y)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: in f: unknown variable y
  [1]

  $ printf '(defn f ((x i64)) i64 (if x 1 2))' > a.prat
  $ prat a.prat
  error: a.prat:1:23: in f: if condition has type i64, expected bool
  [1]

  $ printf '(defn f ((x i64)) i64 (if true 1 false))' > a.prat
  $ prat a.prat
  error: a.prat:1:23: in f: if branches have types i64 and bool
  [1]

  $ printf '(defn f ((x i64)) i64 (+ x true))' > a.prat
  $ prat a.prat
  error: a.prat:1:23: in f: + cannot be applied to (i64 bool)
  [1]

  $ printf '(defn f ((x i64)) i64 (+ x 1 2))' > a.prat
  $ prat a.prat
  error: a.prat:1:23: in f: + cannot be applied to (i64 i64 i64)
  [1]

  $ printf '(defn f () bool (= 1 true))' > a.prat
  $ prat a.prat
  error: a.prat:1:17: in f: = cannot be applied to (i64 bool)
  [1]

  $ printf '(defn f ((x i64)) i64 (g x))' > a.prat
  $ prat a.prat
  error: a.prat:1:23: in f: unknown function g
  [1]

  $ printf '(defn f ((x i64)) i64 x) (defn g () i64 (f true))' > a.prat
  $ prat a.prat
  error: a.prat:1:41: in g: f expects (i64), got (bool)
  [1]

  $ printf '(defn f ((x i64)) bool x)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: in f: body has type i64, declared bool
  [1]

  $ printf '(defn f () i64 1) (defn f () i64 2)' > a.prat
  $ prat a.prat
  error: a.prat:1:19: duplicate function f
  [1]

  $ printf '(defn + ((x i64)) i64 x)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: cannot redefine built-in +
  [1]

  $ printf '(defn f ((x i64) (x i64)) i64 x)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: duplicate parameter in f: x
  [1]

  $ printf '(defn f ((x i64)) i64 (let ((x 1)) x))' > a.prat
  $ prat a.prat
  error: a.prat:1:23: in f: x is already defined
  [1]

  $ printf '(defn f () i64 (let ((y 1) (y 2)) y))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: in f: y is already defined
  [1]

  $ printf '(defn f () i64 (let ((y bool 1)) y))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: in f: y is declared bool, but has type i64
  [1]

  $ printf '(defn f () i64 (do 1 true))' > a.prat
  $ prat a.prat
  error: a.prat:1:1: in f: body has type bool, declared i64
  [1]

  $ printf '(defn f () i64 (do))' > a.prat
  $ prat a.prat
  error: a.prat:1:1: in f: body has type unit, declared i64
  [1]

Integer types:

  $ printf '(defn f () u8 300)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: in f: 300 does not fit u8
  [1]

  $ printf '(defn f () u8 -1)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: in f: -1 does not fit u8
  [1]

  $ printf '(defn f () i8 (+ 1 200))' > a.prat
  $ prat a.prat
  error: a.prat:1:15: in f: 200 does not fit i8
  [1]

  $ printf '(defn f ((a i32) (b i64)) i32 (+ a b))' > a.prat
  $ prat a.prat
  error: a.prat:1:31: in f: + cannot be applied to (i32 i64)
  [1]

  $ printf '(defn f () i32 (as i32 true))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: in f: cannot convert bool to i32
  [1]

  $ printf '(defn g ((x i32)) i32 x) (defn f () i32 (let ((y 5)) (g y)))' > a.prat
  $ prat a.prat
  error: a.prat:1:54: in f: g expects (i32), got (i64)
  [1]

Strings:

  $ printf '(import "std/io" (print)) (defn f () unit (print 1))' > a.prat
  $ prat a.prat
  error: a.prat:1:43: in f: io/print cannot be applied to (i64)
  [1]

  $ printf '(defn f () bool (= "a" 1))' > a.prat
  $ prat a.prat
  error: a.prat:1:17: in f: = cannot be applied to (str i64)
  [1]

  $ printf '(defn f () str (+ "a" "b"))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: in f: + cannot be applied to (str str)
  [1]

  $ printf '(defn len ((s str)) i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: cannot redefine built-in len
  [1]

var and set:

  $ printf '(defn f () unit (let ((x 1)) (set x 2)))' > a.prat
  $ prat a.prat
  error: a.prat:1:30: in f: cannot set x: it is not a var
  [1]

  $ printf '(defn f ((x i64)) unit (set x 2))' > a.prat
  $ prat a.prat
  error: a.prat:1:24: in f: cannot set x: it is not a var
  [1]

  $ printf '(defn f () unit (var x 1))' > a.prat
  $ prat a.prat
  error: a.prat:1:17: in f: var must appear directly inside do
  [1]

  $ printf '(defn f ((x i64)) i64 (do (var x 1) x))' > a.prat
  $ prat a.prat
  error: a.prat:1:23: in f: x is already defined
  [1]

  $ printf '(defn f () unit (do (var x 1) (set x true)))' > a.prat
  $ prat a.prat
  error: a.prat:1:31: in f: x has type i64, but is set to bool
  [1]

  $ printf '(defn f () unit (do (var x u8 1) (set x 300)))' > a.prat
  $ prat a.prat
  error: a.prat:1:34: in f: 300 does not fit u8
  [1]

  $ printf '(defn f () i64 (do (do (var x 1)) x))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: in f: unknown variable x
  [1]

while, break, continue:

  $ printf '(defn f () unit (while 1 (do)))' > a.prat
  $ prat a.prat
  error: a.prat:1:17: in f: while condition has type i64, expected bool
  [1]

  $ printf '(defn f () unit (break))' > a.prat
  $ prat a.prat
  error: a.prat:1:17: in f: break outside of a loop
  [1]

  $ printf '(defn f () unit (do (while true (do)) (continue)))' > a.prat
  $ prat a.prat
  error: a.prat:1:39: in f: continue outside of a loop
  [1]

  $ printf '(defn f () i64 (while true (do)))' > a.prat
  $ prat a.prat
  error: a.prat:1:1: in f: body has type unit, declared i64
  [1]

return:

  $ printf '(defn f () i64 (return))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: in f: return without a value in a function returning i64
  [1]

  $ printf '(defn f () i64 (return true))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: in f: return value has type bool, expected i64
  [1]

  $ printf '(defn f () u8 (return 300))' > a.prat
  $ prat a.prat
  error: a.prat:1:15: in f: 300 does not fit u8
  [1]

for:

  $ printf '(defn f () unit (for (i 0 10) (set i 5)))' > a.prat
  $ prat a.prat
  error: a.prat:1:31: in f: cannot set i: it is not a var
  [1]

  $ printf '(defn f ((n i32) (m i64)) unit (for (i n m) (do)))' > a.prat
  $ prat a.prat
  error: a.prat:1:32: in f: for bounds must be integers of the same type, got i32 and i64
  [1]

  $ printf '(defn f () unit (for (i true false) (do)))' > a.prat
  $ prat a.prat
  error: a.prat:1:17: in f: for bounds must be integers of the same type, got bool and bool
  [1]

  $ printf '(defn f ((i i64)) unit (for (i 0 10) (do)))' > a.prat
  $ prat a.prat
  error: a.prat:1:24: in f: i is already defined
  [1]

  $ printf '(defn f () i64 (do (for (i 0 10) (do)) i))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: in f: unknown variable i
  [1]

One namespace for functions and variables:

  $ printf '(defn g () i64 1) (defn f ((g i64)) i64 g)' > a.prat
  $ prat a.prat
  error: a.prat:1:19: in f: g is already defined as a function
  [1]

  $ printf '(defn f () i64 (let ((len 1)) len))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: in f: len is a built-in
  [1]

  $ printf '(defn g () i64 1) (defn f () unit (for (g 0 3) (do)))' > a.prat
  $ prat a.prat
  error: a.prat:1:35: in f: g is already defined as a function
  [1]

  $ printf '(defn f () unit (do (var at 1)))' > a.prat
  $ prat a.prat
  error: a.prat:1:17: in f: at is a built-in
  [1]

Slices:

  $ printf '(defn f () (slice i64) (slice i64 1 true))' > a.prat
  $ prat a.prat
  error: a.prat:1:24: in f: slice element has type bool, expected i64
  [1]

  $ printf '(defn f () (slice u8) (slice u8 1 300))' > a.prat
  $ prat a.prat
  error: a.prat:1:23: in f: 300 does not fit u8
  [1]

  $ printf '(defn f () i64 (make i64 3))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: in f: cannot make i64
  [1]

  $ printf '(defn f ((xs i64)) i64 (at xs 0))' > a.prat
  $ prat a.prat
  error: a.prat:1:24: in f: at cannot be applied to (i64 i64)
  [1]

  $ printf '(defn f ((xs (slice i64))) i64 (at xs true))' > a.prat
  $ prat a.prat
  error: a.prat:1:32: in f: at cannot be applied to ((slice i64) bool)
  [1]

  $ printf '(defn f ((a (slice i64)) (b (slice i64))) bool (= a b))' > a.prat
  $ prat a.prat
  error: a.prat:1:48: in f: = cannot be applied to ((slice i64) (slice i64))
  [1]

Writing to slice elements:

  $ printf '(defn f ((xs (slice i64))) unit (set (at xs 0) true))' > a.prat
  $ prat a.prat
  error: a.prat:1:33: in f: slice element has type i64, but is set to bool
  [1]

  $ printf '(defn f ((x i64)) unit (set (at x 0) 1))' > a.prat
  $ prat a.prat
  error: a.prat:1:24: in f: at cannot be applied to (i64 i64)
  [1]

  $ printf '(defn f ((xs (slice u8))) unit (set (at xs 0) 300))' > a.prat
  $ prat a.prat
  error: a.prat:1:32: in f: 300 does not fit u8
  [1]

for over slices:

  $ printf '(defn f () unit (for (x 5) (do)))' > a.prat
  $ prat a.prat
  error: a.prat:1:17: in f: cannot iterate over i64
  [1]

  $ printf '(defn f ((xs (slice i64))) unit (for (x xs) (set x 1)))' > a.prat
  $ prat a.prat
  error: a.prat:1:45: in f: cannot set x: it is not a var
  [1]

  $ printf '(defn f ((xs (slice i64))) i64 (do (for (x xs) (do)) x))' > a.prat
  $ prat a.prat
  error: a.prat:1:32: in f: unknown variable x
  [1]

str and concat:

  $ printf '(defn f () str (str (slice i64)))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: in f: str cannot be applied to ((slice i64))
  [1]

  $ printf '(import "std/str" (concat)) (defn f () str (concat "a" 1))' > a.prat
  $ prat a.prat
  error: a.prat:1:44: in f: str/concat cannot be applied to (str i64)
  [1]

buf:

  $ printf '(defn f () unit (do (make (slice i64))))' > a.prat
  $ prat a.prat
  error: a.prat:1:21: in f: make (slice i64) needs a length
  [1]

  $ printf '(defn f () unit (do (make buf 3)))' > a.prat
  $ prat a.prat
  error: a.prat:1:21: in f: make buf takes no length
  [1]

  $ printf '(import "std/str" (append)) (defn f ((s str)) unit (append s "x"))' > a.prat
  $ prat a.prat
  error: a.prat:1:52: in f: str/append cannot be applied to (str str)
  [1]

  $ printf '(defn f ((a buf) (b buf)) bool (= a b))' > a.prat
  $ prat a.prat
  error: a.prat:1:32: in f: = cannot be applied to (buf buf)
  [1]
