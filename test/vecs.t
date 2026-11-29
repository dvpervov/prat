Errors:

  $ printf '(defn f () i64 (len (make (vec i64) 3)))' > a.prat
  $ prat a.prat
  error: a.prat:1:21: in f: make (vec i64) takes no length
  [1]

  $ printf '(defn f () i64 (len (vec i64 1 true)))' > a.prat
  $ prat a.prat
  error: a.prat:1:21: in f: vec element has type bool, expected i64
  [1]

  $ printf '(defn f ((v (vec u8))) unit ! {mut} (v.push 300))' > a.prat
  $ prat a.prat
  error: a.prat:1:37: in f: 300 does not fit u8
  [1]

  $ printf '(defn f ((v (vec i64))) unit ! {mut} (v.push "x"))' > a.prat
  $ prat a.prat
  error: a.prat:1:38: in f: vec/push cannot be applied to ((vec i64) str)
  [1]

  $ printf '(defn f ((v (vec i64))) unit (v.push 1)) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: in f: writing to a vec requires effect mut, which is not declared
  [1]

  $ printf '(defn f ((v (vec i64))) unit (set (at v 0) 1)) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: in f: writing to a vec element requires effect mut, which is not declared
  [1]

Running:

  $ cat > vecs.prat <<'X'
  > (import "std/io" (println))
  > (defn squares ((n i64)) (vec i64)
  >   (let ((v (make (vec i64))))
  >     (for (i 0 n) (v.push (* i i)))
  >     v))
  > (defn sum ((xs (slice i64))) i64
  >   (var s 0)
  >   (for (x xs) (set s (+ s x)))
  >   s)
  > (defn main () i64
  >   (let ((v (squares 1000))
  >         (w v)
  >         (names (vec str "a" "b")))
  >     (println (str (len v)))
  >     (println (str (at v 999)))
  >     (w.push 7)
  >     (println (str (len v)))
  >     (set (at v 0) 100)
  >     (println (str (at w 0)))
  >     (println (match (v.pop) ((some x) (str x)) ((none) "empty")))
  >     (println (str (sum (v.to-slice))))
  >     (var total 0)
  >     (for (x (vec i64 1 2 3)) (set total (+ total x)))
  >     (println (str total))
  >     (names.push "c")
  >     (for (n names) (println n))
  >     (let ((e (make (vec i64))))
  >       (println (match (e.pop) ((some x) (str x)) ((none) "empty")))
  >       (len (e.to-slice)))))
  > X
  $ prat vecs.prat && ./vecs
  1000
  998001
  1001
  100
  7
  332833600
  6
  a
  b
  c
  empty
