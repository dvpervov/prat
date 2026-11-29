Name mangling is one-to-one (a-b and a_b are different):

  $ cat > mangle.prat <<'X'
  > (defn foo-bar () i64 1)
  > (defn foo_bar () i64 2)
  > (defn main () i64
  >   (let ((a-b 10))
  >     (let ((a_b 20))
  >       (+ a-b (+ (foo-bar) (* 100 (foo_bar)))))))
  > X
  $ prat mangle.prat && ./mangle
  [211]

Arguments are evaluated left to right, even plain variables:

  $ printf '(defn main () i64 (var x 1) (+ x (do (set x 10) 0)))' > order.prat
  $ prat order.prat && ./order
  [1]

Division by zero is a runtime error; MIN / -1 wraps:

  $ cat > div.prat <<'X'
  > (import "std/io" (println))
  > (defn main () i64
  >   (let ((a i64 -9223372036854775808)
  >         (b -1)
  >         (c i8 -128)
  >         (d u8 200))
  >     (println (str (and (= (/ a b) a) (= (% a b) 0))))
  >     (println (str (/ c (as i8 -1))))
  >     (println (str (/ d (as u8 7))))
  >     (println (str (/ 7.0 0.0)))
  >     (/ 1 (- b b))))
  > X
  $ prat div.prat && ./div
  true
  -128
  28
  inf
  division by zero
  [2]

A type cannot contain itself through a generic enum:

  $ printf '(defstruct node (v i64) (next (option node))) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: type node contains itself
  [1]

  $ printf '(defenum (lst T) (cons (h T) (t (lst T))) (nil)) (defn f ((x (lst i64))) i64 0) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: in f: type (lst i64) contains itself
  [1]

  $ printf '(defstruct tree (kids (vec tree)) (parent (option (vec tree)))) (defn main () i64 (len (. (tree (make (vec tree)) option.none) kids)))' > tree.prat
  $ prat tree.prat && ./tree

Large unsigned literals:

  $ printf '(import "std/io" (println)) (defn main () i64 (let ((m u64 18446744073709551615)) (println (str m)) (println (str (/ m 3))) 0))' > big.prat
  $ prat big.prat && ./big
  18446744073709551615
  6148914691236517205

  $ printf '(defn main () i64 18446744073709551615)' > a.prat
  $ prat a.prat
  error: in main: 18446744073709551615 does not fit i64
  [1]

  $ printf '(defn main () i64 99999999999999999999)' > a.prat
  $ prat a.prat
  error: a.prat:1:19: integer literal too large: 99999999999999999999
  [1]

Iterating a map needs the explicit form:

  $ printf '(defn f () unit (for ((k v) 5) (do)))' > a.prat
  $ prat a.prat
  error: a.prat:1:17: in f: cannot iterate over i64 as a map
  [1]
