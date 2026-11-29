Parse errors:

  $ printf '(defn f () (result i64 str) (?))' > a.prat
  $ prat a.prat
  error: bad ?: (?)
  [1]

  $ printf '(defn f () (result i64 str) (? 1 2))' > a.prat
  $ prat a.prat
  error: bad ?: (? 1 2)
  [1]

Type errors:

  $ printf '(defn f ((x i64)) (result i64 str) (result.ok (? x)))' > a.prat
  $ prat a.prat
  error: in f: ? needs a result or option, got i64
  [1]

  $ printf '(defn g () (result i64 str) (result.ok 1)) (defn main () i64 (? g))' > a.prat
  $ prat a.prat
  error: in main: ? on (result i64 str) needs the function to return a matching result or option, but it returns i64
  [1]

  $ printf '(defn g () (result i64 str) (result.ok 1)) (defn f () (result i64 i64) (result.ok (? g)))' > a.prat
  $ prat a.prat
  error: in f: ? on (result i64 str) needs the function to return a matching result or option, but it returns (result i64 i64)
  [1]

  $ printf '(defn f ((o (option i64))) (result i64 str) (result.ok (? o)))' > a.prat
  $ prat a.prat
  error: in f: ? on (option i64) needs the function to return a matching result or option, but it returns (result i64 str)
  [1]

Running:

  $ cat > q.prat <<'X'
  > (defn parse-pos ((s str)) (result i64 str)
  >   (match (parse-i64 s)
  >     ((some n) (if (> n 0) (result.ok n) (result.err (concat "not positive: " s))))
  >     ((none) (result.err (concat "not a number: " s)))))
  > (defn sum2 ((a str) (b str)) (result i64 str)
  >   (let ((x (? parse-pos a))
  >         (y (? parse-pos b)))
  >     (result.ok (+ x y))))
  > (defn even-at ((m (map str i64)) (k str)) (option i64)
  >   (let ((v (? get m k)))
  >     (if (= (% v 2) 0) (option.some v) option.none)))
  > (defn doubled ((r (result i64 str))) (result f64 str)
  >   (result.ok (* 2.0 (as f64 (? r)))))
  > (defn seven () (result i64 str) (result.ok 7))
  > (defn eight () (result i64 str) (result.ok (+ 1 (? seven))))
  > (defn checked ((s str)) (result i64 str)
  >   (result.ok (? (if (= s "") (result.err "empty") (parse-pos s)))))
  > (defn show ((r (result i64 str))) str
  >   (match r ((ok v) (str v)) ((err e) (concat "error: " e))))
  > (defn show-opt ((o (option i64))) str
  >   (match o ((some v) (str v)) ((none) "none")))
  > (defn main () i64
  >   (println (show (sum2 "2" "40")))
  >   (println (show (sum2 "2" "x")))
  >   (println (show (sum2 "-1" "x")))
  >   (let ((m (map str i64 ("a" 4) ("b" 5))))
  >     (println (concat (show-opt (even-at m "a")) " " (show-opt (even-at m "b")) " " (show-opt (even-at m "c")))))
  >   (println (match (doubled (result.ok 21)) ((ok v) (str v)) ((err e) e)))
  >   (println (show (eight)))
  >   (println (concat (show (checked "")) " / " (show (checked "5"))))
  >   0)
  > X
  $ prat q.prat
  $ ./q
  42
  error: not a number: x
  error: not positive: -1
  4 none none
  42.0
  8
  error: empty / 5
