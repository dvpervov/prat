Built-ins have effects:

  $ printf '(import "std/io" (println)) (defn f () unit (println "x")) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:29: in f: calling io/println requires effect io, which is not declared
  [1]

Effects propagate through declared signatures:

  $ printf '(import "std/io" (println)) (defn f () unit ! {io} (println "x")) (defn g () unit (f)) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:67: in g: calling f requires effect io, which is not declared
  [1]

User-defined labels:

  $ printf '(extern db_get () i64 ! {db io}) (defn g () i64 ! {io} (db_get)) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:34: in g: calling db_get requires effect db, which is not declared
  [1]

An extern without declared effects may do anything, so only main may call it:

  $ printf '(extern abs ((x i32)) i32) (defn f () i32 (abs -5)) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:28: in f: calls extern abs, which has no declared effects
  [1]

  $ printf '(extern abs ((x i32)) i32) (defn main () i64 (as i64 (abs -5)))' > abs.prat
  $ prat abs.prat
  $ ./abs
  [5]

Main may use any effect without declaring it, and unused declarations warn:

  $ cat > warn.prat <<'X'
  > (import "std/io" (println))
  > (defn f () i64 ! {io db log} 1)
  > (defn main () i64 (do (println "hi") (f)))
  > X
  $ prat warn.prat
  warning: warn.prat:2:1: in f: declared effect io is not used
  warning: warn.prat:2:1: in f: declared effect db is not used
  warning: warn.prat:2:1: in f: declared effect log is not used
  $ ./warn
  hi
  [1]

Mutation is not an effect: writing through a parameter needs no declaration:

  $ cat > writes.prat <<'X'
  > (import "std/str" (append))
  > (defn fill ((xs (slice i64))) unit (for (i 0 (len xs)) (set (at xs i) (* i i))))
  > (defn greet ((b buf)) unit (append b "hi"))
  > (defn main () i64
  >   (let ((xs (make (slice i64) 5))
  >         (b (make buf)))
  >     (fill xs)
  >     (greet b)
  >     (+ (at xs 4) (len b))))
  > X
  $ prat writes.prat && ./writes
  [18]
