Parse errors:

  $ printf '(defstruct p (x))' > a.prat
  $ prat a.prat
  error: a.prat:1:14: bad field: (x)
  [1]

  $ printf '(defn f () i64 (p :x))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: bad named construction: (p :x)
  [1]

  $ printf '(defn f () i64 :x)' > a.prat
  $ prat a.prat
  error: unexpected keyword :x
  [1]

  $ printf '(defn f () i64 (. p))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: bad field access: (. p)
  [1]

Declaration errors:

  $ printf '(defstruct p (x i64) (x i64)) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: duplicate field in p: x
  [1]

  $ printf '(defstruct p (x q)) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: in p: unknown type: q
  [1]

  $ printf '(defstruct a (b b)) (defstruct b (a a)) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: type a contains itself
  [1]

  $ printf '(defstruct i64 (x i64)) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: cannot redefine type i64
  [1]

  $ printf '(defstruct p (x i64)) (defn p () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:23: duplicate function p
  [1]

Use errors:

  $ printf '(defstruct p (x i64) (y i64)) (defn f () p (p 1))' > a.prat
  $ prat a.prat
  error: a.prat:1:44: in f: p has 2 fields, got 1 arguments
  [1]

  $ printf '(defstruct p (x i64) (y i64)) (defn f () p (p :x 1))' > a.prat
  $ prat a.prat
  error: a.prat:1:44: in f: missing field y in p
  [1]

  $ printf '(defstruct p (x i64)) (defn f () p (p :x 1 :z 2))' > a.prat
  $ prat a.prat
  error: a.prat:1:36: in f: p has no field z
  [1]

  $ printf '(defstruct p (x i64)) (defn f () p (p :x 1 :x 2))' > a.prat
  $ prat a.prat
  error: a.prat:1:36: in f: duplicate field in p: x
  [1]

  $ printf '(defstruct p (x u8)) (defn f () p (p 300))' > a.prat
  $ prat a.prat
  error: a.prat:1:35: in f: 300 does not fit u8
  [1]

  $ printf '(defstruct p (x i64)) (defn f ((a p)) i64 (. a y))' > a.prat
  $ prat a.prat
  error: a.prat:1:43: in f: p has no field y
  [1]

  $ printf '(defn f ((a i64)) i64 (. a y))' > a.prat
  $ prat a.prat
  error: a.prat:1:23: in f: i64 is not a struct
  [1]

  $ printf '(defstruct p (x i64)) (defn f ((a p)) unit (set (. a x) 1))' > a.prat
  $ prat a.prat
  error: a.prat:1:44: in f: cannot set a field of a: it is not a var
  [1]

  $ printf '(defstruct p (x i64)) (defn f () unit (do (var a (p 1)) (set (. a x) true)))' > a.prat
  $ prat a.prat
  error: a.prat:1:57: in f: field x has type i64, but is set to bool
  [1]

  $ printf '(defstruct p (x i64)) (defn f ((a p)) i64 (let ((p 1)) p))' > a.prat
  $ prat a.prat
  error: a.prat:1:43: in f: p is already defined as a struct
  [1]

  $ printf '(defstruct p (x i64)) (defn f ((a p) (b p)) bool (= a b))' > a.prat
  $ prat a.prat
  error: a.prat:1:50: in f: = cannot be applied to (p p)
  [1]

Running:

  $ cat > points.prat <<'X'
  > (import "std/io" (println))
  > (import "std/str" (concat))
  > (defstruct point (x i64) (y i64))
  > (defstruct rect (min point) (max point) (tags (slice str)))
  > (defn area ((r rect)) i64
  >   (* (- (. (. r max) x) (. (. r min) x))
  >      (- (. (. r max) y) (. (. r min) y))))
  > (defn moved ((p point) (dx i64)) point
  >   (do (var q p)
  >       (set (. q x) (+ (. q x) dx))
  >       q))
  > (defn main () i64
  >   (do (var r (rect :tags (slice str "a" "b")
  >                    :min (point 1 2)
  >                    :max (point :y 6 :x 4)))
  >       (var p (point 0 0))
  >       (set (. (. r max) x) 5)
  >       (let ((q (moved p 7)))
  >         (do (println (concat (str (. q x)) " " (str (. p x))))
  >             (println (at (. r tags) 1))
  >             (area r)))))
  > X
  $ prat points.prat
  $ ./points
  7 0
  b
  [16]
