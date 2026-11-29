Methods on built-in types resolve to their std package, without an import:

  $ cat > builtin.prat <<'X'
  > (import "std/io" (println))
  > (defn main () i64
  >   (let ((s "hello world")
  >         (b (make buf))
  >         (m (make (map str i64)))
  >         (e (error "outer" (error "inner"))))
  >     (b.append (s.sub 6 11))
  >     (b.append-rune 33)
  >     (println (str b))
  >     (m.put "a" 1)
  >     (m.put "b" 2)
  >     (m.del "a")
  >     (println (str (len m)))
  >     (println (e.msg))
  >     (println (match (e.cause) ((some c) (c.msg)) ((none) "none")))
  >     (match (m.get "b") ((some n) n) ((none) 0))))
  > X
  $ prat builtin.prat && ./builtin
  world!
  1
  outer: inner
  inner
  [2]

Methods on user types are functions in the type's package:

  $ cat > user.prat <<'X'
  > (defstruct point (x i64) (y i64))
  > (defn norm ((p point)) i64 (+ (. p x) (. p y)))
  > (defn scale ((p point) (k i64)) point (point (* k (. p x)) (* k (. p y))))
  > (defn main () i64
  >   (let ((p (point 1 2))
  >         (q (p.scale 10)))
  >     (+ (p.norm) (q.norm))))
  > X
  $ prat user.prat && ./user
  [33]

Errors:

  $ printf '(defstruct point (x i64)) (defn main () i64 (let ((p (point 1))) (p.size)))' > a.prat
  $ prat a.prat
  error: a.prat:1:66: in main: point has no method size
  [1]

  $ printf '(defstruct point (x i64)) (defn size ((n i64)) i64 n) (defn main () i64 (let ((p (point 1))) (p.size)))' > a.prat
  $ prat a.prat
  error: a.prat:1:94: in main: size is not a method of point: its first parameter has another type
  [1]

  $ printf '(defn main () i64 (let ((n 5)) (n.abs)))' > a.prat
  $ prat a.prat
  error: a.prat:1:32: in main: i64 has no methods
  [1]

  $ printf '(defn main () i64 (let ((s "x")) (s.append "y") 0))' > a.prat
  $ prat a.prat
  error: a.prat:1:34: in main: str/append cannot be applied to (str str)
  [1]

  $ printf '(defn f ((m (map str i64))) unit (m.put "a" 1)) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: in f: writing to a map requires effect mut, which is not declared
  [1]

Methods across packages respect exports:

  $ mkdir -p proj/geo && cd proj
  $ printf '(project)' > project.prat
  $ cat > geo/geo.prat <<'X'
  > (export point norm)
  > (defstruct point (x i64) (y i64))
  > (defn make-point ((x i64) (y i64)) point (point x y))
  > (defn norm ((p point)) i64 (+ (. p x) (. p y)))
  > (defn secret ((p point)) i64 7)
  > X
  $ printf '(import "geo") (defn main () i64 (let ((p (geo/make-point 3 4))) (p.norm)))' > main.prat
  $ prat build
  error: main.prat:1:43: geo does not export make-point
  [1]
  $ sed -i 's/(export point norm)/(export point norm make-point)/' geo/geo.prat
  $ prat build && ./build/proj
  [7]
  $ printf '(import "geo") (defn main () i64 (let ((p (geo/make-point 3 4))) (p.secret)))' > main.prat
  $ prat build
  error: main.prat:1:66: in main: geo does not export secret
  [1]
