Parse errors:

  $ printf '(defenum e x)' > a.prat
  $ prat a.prat
  error: bad variant: x
  [1]

  $ printf '(defn f () i64 (match 1))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: bad match: (match 1)
  [1]

  $ printf '(defn f () i64 (match 1 ((a))))' > a.prat
  $ prat a.prat
  error: a.prat:1:25: bad match arm: ((a))
  [1]

Declaration errors:

  $ printf '(defenum e (a) (a)) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: duplicate variant in e: a
  [1]

  $ printf '(defenum e (a (x e))) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: type e contains itself
  [1]

  $ printf '(defn a.b () i64 0) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: name a.b cannot contain '.'
  [1]

Construction errors:

  $ printf '(defenum e (a (x i64)) (b)) (defn f () e e.c)' > a.prat
  $ prat a.prat
  error: a.prat:1:29: in f: e has no variant c
  [1]

  $ printf '(defenum e (a (x i64)) (b)) (defn f () e e.a)' > a.prat
  $ prat a.prat
  error: a.prat:1:29: in f: e.a needs 1 fields
  [1]

  $ printf '(defenum e (a (x i64)) (b)) (defn f () e (e.a 1 2))' > a.prat
  $ prat a.prat
  error: a.prat:1:42: in f: e.a has 1 fields, got 2 arguments
  [1]

  $ printf '(defenum e (a (x u8)) (b)) (defn f () e (e.a :x 300))' > a.prat
  $ prat a.prat
  error: a.prat:1:41: in f: 300 does not fit u8
  [1]

  $ printf '(defn f () i64 q.a)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: in f: unknown enum q
  [1]

Match errors:

  $ printf '(defenum e (a (x i64)) (b)) (defn f ((v e)) i64 (match v ((a x) x)))' > a.prat
  $ prat a.prat
  error: a.prat:1:49: in f: match is missing variant b
  [1]

  $ printf '(defenum e (a (x i64)) (b)) (defn f ((v e)) i64 (match v ((a x) x) ((a y) y) (_ 0)))' > a.prat
  $ prat a.prat
  error: a.prat:1:49: in f: duplicate match arm a
  [1]

  $ printf '(defenum e (a (x i64)) (b)) (defn f ((v e)) i64 (match v ((a) 1) (_ 0)))' > a.prat
  $ prat a.prat
  error: a.prat:1:49: in f: variant a has 1 fields, pattern binds 0
  [1]

  $ printf '(defenum e (a (x i64)) (b)) (defn f ((v e)) i64 (match v ((c) 1) (_ 0)))' > a.prat
  $ prat a.prat
  error: a.prat:1:49: in f: e has no variant c
  [1]

  $ printf '(defenum e (a (x i64)) (b)) (defn f ((v e)) i64 (match v (_ 0) ((b) 1)))' > a.prat
  $ prat a.prat
  error: a.prat:1:49: in f: unreachable match arm after _
  [1]

  $ printf '(defn f ((v i64)) i64 (match v (_ 0)))' > a.prat
  $ prat a.prat
  error: a.prat:1:23: in f: cannot match on i64
  [1]

  $ printf '(defenum e (a) (b)) (defn f ((v e)) unit (match v ((a) 1) ((b) true)))' > a.prat
  $ prat a.prat
  error: a.prat:1:42: in f: match arms have types i64 and bool
  [1]

  $ printf '(defenum e (a (x i64)) (b)) (defn f ((v e) (x i64)) i64 (match v ((a x) x) (_ 0)))' > a.prat
  $ prat a.prat
  error: a.prat:1:57: in f: x is already defined
  [1]

Running:

  $ cat > shapes.prat <<'X'
  > (import "std/io" (println))
  > (import "std/str" (concat))
  > (defenum shape
  >   (circle (r i64))
  >   (rect (w i64) (h i64))
  >   (empty))
  > (defstruct tagged (name str) (s shape))
  > (defn area ((s shape)) i64
  >   (match s
  >     ((circle r) (* 3 (* r r)))
  >     ((rect w h) (* w h))
  >     ((empty) 0)))
  > (defn describe ((s shape)) str
  >   (match s
  >     ((rect _ h) (concat "rect of height " (str h)))
  >     (_ "something else")))
  > (defn main () i64
  >   (do (var total 0)
  >       (for (s (slice shape (shape.circle 2) (shape.rect :h 3 :w 4) shape.empty))
  >         (set total (+ total (area s))))
  >       (println (describe (shape.rect 5 6)))
  >       (println (describe shape.empty))
  >       (let ((t (tagged "box" (shape.rect 2 2))))
  >         (println (concat (. t name) ": " (str (area (. t s))))))
  >       (var found 0)
  >       (for (s (slice shape shape.empty (shape.circle 7) (shape.circle 9)))
  >         (match s
  >           ((circle r) (do (set found r) (break)))
  >           (_ (continue))))
  >       (+ total found)))
  > X
  $ prat shapes.prat
  $ ./shapes
  rect of height 6
  something else
  box: 4
  [31]
