Parse errors:

  $ printf '(defn f () i64 (cond (else 1) (true 2)))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: bad cond: (cond (else 1) (true 2))
  [1]

  $ printf '(defn f () i64 (cond (true)))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: bad cond: (cond (true))
  [1]

  $ printf '(defn f () unit (when true))' > a.prat
  $ prat a.prat
  error: a.prat:1:17: bad when: (when true)
  [1]

  $ printf '(defn f () i64)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: bad defn: (defn f () i64)
  [1]

cond with else has a value; arms must agree:

  $ printf '(defn f ((x i64)) i64 (cond ((< x 0) 1) (else true)))' > a.prat
  $ prat a.prat
  error: a.prat:1:23: in f: if branches have types i64 and bool
  [1]

cond without else, when and unless are unit:

  $ printf '(defn f ((x i64)) i64 (cond ((< x 0) 1)))' > a.prat
  $ prat a.prat
  error: a.prat:1:1: in f: body has type unit, declared i64
  [1]

Running:

  $ cat > sugar.prat <<'X'
  > (import "std/io" (print println))
  > (defn classify ((x i64)) str
  >   (cond ((< x 0) "negative")
  >         ((= x 0) "zero")
  >         ((< x 10) (var s "small") s)
  >         (else "large")))
  > (defn count-evens ((xs (slice i64))) i64
  >   (var n 0)
  >   (for (x xs)
  >     (when (= (% x 2) 0)
  >       (set n (+ n 1)))
  >     (unless (> x 0)
  >       (set n (+ n 100))))
  >   n)
  > (defn main () i64
  >   (println (classify -5))
  >   (println (classify 0))
  >   (println (classify 7))
  >   (println (classify 42))
  >   (var i 0)
  >   (while (< i 3)
  >     (print (str i))
  >     (set i (+ i 1)))
  >   (println "")
  >   (let ((o (option.some 4)))
  >     (var total 0)
  >     (match o
  >       ((some v) (set total v) (set total (* total 2)))
  >       ((none) (set total -1)))
  >     (cond ((> total 5) (println "big")))
  >     (+ total (count-evens (slice i64 1 2 3 4 -6)))))
  > X
  $ prat sugar.prat
  $ ./sugar
  negative
  zero
  small
  large
  012
  big
  [111]
