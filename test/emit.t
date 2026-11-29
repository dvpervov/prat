  $ cat > fact.prat <<'X'
  > (defn fact ((n i64)) i64 (if (<= n 1) 1 (* n (fact (- n 1)))))
  > (defn main () i64 (fact 5))
  > X
  $ prat fact.prat
  $ ./fact
  [120]

Arithmetic wraps on overflow:

  $ cat > wrap.prat <<'X'
  > (defn fact ((n i64)) i64 (if (<= n 1) 1 (* n (fact (- n 1)))))
  > (defn main () i64 (% (fact 21) 100))
  > X
  $ prat wrap.prat
  $ ./wrap
  [208]

  $ printf '(defn f () i64 1)' > nomain.prat
  $ prat nomain.prat
  error: missing (defn main () i64 ...)
  [1]

  $ printf '(extern bad-name () i64) (defn main () i64 0)' > ext.prat
  $ prat ext.prat
  error: extern bad-name is not a valid C name
  [1]

let, do and unit:

  $ cat > let.prat <<'X'
  > (defn twice ((x i64)) i64 (let ((y (* x 2)) (z i64 (+ y 0))) z))
  > (defn nothing () unit (do))
  > (defn main () i64
  >   (do (nothing)
  >       (twice 3)
  >       (let ((a (twice 10)) (b (do 1 2 3)) (u (nothing))) (+ a b))))
  > X
  $ prat let.prat
  $ ./let
  [23]
