Errors:

  $ cat > defs.prat <<'X'
  > (defstruct p (x i64))
  > X

  $ cp defs.prat a.prat && printf '(defn f () i64 (let ((x option.none)) 0))' >> a.prat
  $ prat a.prat
  error: a.prat:2:16: in f: cannot infer the type of option.none
  [1]

  $ cp defs.prat a.prat && printf '(defn f ((o (option i64 bool))) i64 0)' >> a.prat
  $ prat a.prat
  error: a.prat:2:1: in f: option expects 1 type arguments, got 2
  [1]

  $ cp defs.prat a.prat && printf '(defn f ((o (p i64))) i64 0)' >> a.prat
  $ prat a.prat
  error: a.prat:2:1: in f: p takes no type arguments
  [1]

  $ printf '(defenum (o T) (some (v U))) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: in o: unknown type: U
  [1]

  $ cp defs.prat a.prat && printf '(defn f () (option i64) (option.some true))' >> a.prat
  $ prat a.prat
  error: a.prat:2:25: in f: field value has type i64, got bool
  [1]

  $ cp defs.prat a.prat && printf '(defn f ((o (option str))) i64 (match o ((some s) s) ((none) 0)))' >> a.prat
  $ prat a.prat
  error: a.prat:2:32: in f: match arms have types str and i64
  [1]

Running:

  $ cat > opt.prat <<'X'
  > (import "std/io" (println))
  > (import "std/str" (concat))
  > (defn find ((xs (slice i64)) (x i64)) (option i64)
  >   (do (for (i 0 (len xs))
  >         (if (= (at xs i) x) (return (option.some i)) (do)))
  >       option.none))
  > (defn safe-div ((a i64) (b i64)) (result i64 str)
  >   (if (= b 0) (result.err "division by zero") (result.ok (/ a b))))
  > (defn show ((r (result i64 str))) str
  >   (match r
  >     ((ok v) (concat "ok " (str v)))
  >     ((err e) (concat "err " e))))
  > (defn main () i64
  >   (do (println (show (safe-div 10 2)))
  >       (println (show (safe-div 1 0)))
  >       (var somes 0)
  >       (for (o (slice (option i64) (option.some 1) option.none (option.some 2)))
  >         (match o ((some _) (set somes (+ somes 1))) ((none) (do))))
  >       (let ((idx (match (find (slice i64 5 7 9) 9) ((some i) i) ((none) -1)))
  >             (n (option (option i64)) (option.some (option.some 3)))
  >             (m (option.some "inferred")))
  >         (do (match m ((some s) (println s)) ((none) (println "none")))
  >             (+ (+ idx somes)
  >                (match n
  >                  ((some inner) (match inner ((some v) v) ((none) 0)))
  >                  ((none) -1)))))))
  > X
  $ prat opt.prat
  $ ./opt
  ok 5
  err division by zero
  inferred
  [7]

option comes from the prelude and cannot be redefined:

  $ printf '(defenum (option T) (some (value T)) (none)) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: duplicate function option
  [1]

result comes from the prelude too:

  $ printf '(defn half ((n i64)) (result i64 str) (if (= (%% n 2) 0) (result.ok (/ n 2)) (result.err "odd"))) (defn main () i64 (match (half 10) ((ok v) v) ((err _) 0)))' > r.prat
  $ prat r.prat
  $ ./r
  [5]
