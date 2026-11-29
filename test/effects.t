Built-ins have effects:

  $ printf '(defn f () unit (println "x")) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: in f: calling println requires effect io, which is not declared
  [1]

Effects propagate through declared signatures:

  $ printf '(defn f () unit ! {io} (println "x")) (defn g () unit (f)) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: in g: calling f requires effect io, which is not declared
  [1]

User-defined labels:

  $ printf '(extern db_get () i64 ! {db io}) (defn g () i64 ! {io} (db_get)) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: in g: calling db_get requires effect db, which is not declared
  [1]

Fail tags are compared as sets:

  $ printf '(defn f () i64 ! {(fail {a b})} 1) (defn g () i64 ! {(fail {a})} (f)) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: in g: calling f requires effect (fail {b}), which is not declared
  [1]

An extern without declared effects may do anything, so only main may call it:

  $ printf '(extern abs ((x i32)) i32) (defn f () i32 (abs -5)) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: in f: calls extern abs, which has no declared effects
  [1]

  $ printf '(extern abs ((x i32)) i32) (defn main () i64 (as i64 (abs -5)))' > abs.prat
  $ prat abs.prat
  $ ./abs
  [5]

Main may use any effect without declaring it, and unused declarations warn:

  $ cat > warn.prat <<'X'
  > (defn f () i64 ! {io mut (fail {a})} 1)
  > (defn main () i64 (do (println "hi") (f)))
  > X
  $ prat warn.prat
  warning: in f: declared effect io is not used
  warning: in f: declared effect mut is not used
  warning: in f: declared effect (fail {a}) is not used
  $ ./warn
  hi
  [1]

Writing through a slice requires mut:

  $ printf '(defn f ((xs (slice i64))) unit (set (at xs 0) 1)) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: in f: writing to a slice element requires effect mut, which is not declared
  [1]

Writes into a slice freshly allocated by a let in the same function are not mut:

  $ cat > fresh.prat <<'X'
  > (defn squares ((n i64)) (slice i64)
  >   (let ((xs (make (slice i64) n))
  >         (ys (slice i64 0 0)))
  >     (do (for (i 0 n) (set (at xs i) (* i i)))
  >         (set (at ys 1) 5)
  >         xs)))
  > (defn main () i64 (at (squares 5) 4))
  > X
  $ prat fresh.prat
  $ ./fresh
  [16]

A var may be reassigned, so it does not count as fresh:

  $ printf '(defn f () unit (do (var xs (make (slice i64) 1)) (set (at xs 0) 1))) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: in f: writing to a slice element requires effect mut, which is not declared
  [1]

An alias of a fresh slice does not count as fresh either:

  $ printf '(defn f () unit (let ((a (make (slice i64) 1)) (b a)) (set (at b 0) 1))) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: in f: writing to a slice element requires effect mut, which is not declared
  [1]

Appending to a buf is mut unless the buf is fresh:

  $ printf '(defn f ((b buf)) unit (append b "x")) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: in f: appending to a buf requires effect mut, which is not declared
  [1]
