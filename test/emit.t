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
