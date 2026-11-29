Parse errors:

  $ printf '(defn f () (result i64 str) (?))' > a.prat
  $ prat a.prat
  error: a.prat:1:29: bad ?: (?)
  [1]

  $ printf '(defn f () (result i64 str) (? 1 2))' > a.prat
  $ prat a.prat
  error: a.prat:1:29: bad ?: (? 1 2)
  [1]

Type errors:

  $ printf '(defn f ((x i64)) (result i64 str) (result.ok (? x)))' > a.prat
  $ prat a.prat
  error: a.prat:1:47: in f: ? needs a result or option, got i64
  [1]

  $ printf '(defn g () (result i64 str) (result.ok 1)) (defn main () i64 (? g))' > a.prat
  $ prat a.prat
  error: a.prat:1:62: in main: ? on (result i64 str) needs the function to return a matching result or option, but it returns i64
  [1]

  $ printf '(defn g () (result i64 str) (result.ok 1)) (defn f () (result i64 i64) (result.ok (? g)))' > a.prat
  $ prat a.prat
  error: a.prat:1:83: in f: ? on (result i64 str) needs the function to return a matching result or option, but it returns (result i64 i64)
  [1]

  $ printf '(defn f ((o (option i64))) (result i64 str) (result.ok (? o)))' > a.prat
  $ prat a.prat
  error: a.prat:1:56: in f: ? on (option i64) needs the function to return a matching result or option, but it returns (result i64 str)
  [1]

Running:

  $ cat > q.prat <<'X'
  > (import "std/io" (println))
  > (import "std/str" (concat parse-i64))
  > (import "std/map" (get))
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

The error type:

  $ printf '(import "std/error" (msg)) (defn f () unit (msg 1))' > a.prat
  $ prat a.prat
  error: a.prat:1:44: in f: error/msg cannot be applied to (i64)
  [1]

  $ printf '(defstruct e (x i64)) (defn f ((x error)) i64 (match (error-as x e) ((some v) 1) ((none) 0)))' > a.prat
  $ prat a.prat
  error: a.prat:1:54: in f: error-as: e has no deferror declaration
  [1]

  $ printf '(defstruct e (x i64)) (defn g () (result i64 e) (result.ok 1)) (defn f () (result i64 error) (result.ok (? g)))' > a.prat
  $ prat a.prat
  error: a.prat:1:105: in f: e cannot be converted to error: declare (deferror e ...)
  [1]

deferror declarations:

  $ printf '(deferror nope show) (defn show ((x i64)) str "") (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: deferror: unknown type nope
  [1]

  $ printf '(defstruct e (x i64)) (deferror e show) (defn show ((x i64)) str "") (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:23: deferror: show must be a function from e to str
  [1]

  $ printf '(import "std/io" (println)) (defstruct e (x i64)) (deferror e show) (defn show ((x e)) str ! {io} (do (println "") "")) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:51: deferror: show must be pure
  [1]

  $ printf '(defstruct e (x i64)) (deferror e show) (deferror e show) (defn show ((x e)) str "") (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:41: duplicate deferror for e
  [1]

  $ printf '(deferror option show) (defn show ((x i64)) str "") (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: deferror: option is generic
  [1]

Errors as values, end to end:

  $ cat > errs.prat <<'X'
  > (import "std/io" (println))
  > (import "std/str" (concat parse-i64))
  > (import "std/map" (get))
  > (import "std/error" (msg cause))
  > (defenum config-error (missing (key str)) (bad-value (key str) (got str)))
  > (defn render-config-error ((e config-error)) str
  >   (match e
  >     ((missing k) (concat "missing key " k))
  >     ((bad-value k g) (concat "bad value for " k ": " g))))
  > (deferror config-error render-config-error)
  > (defn lookup ((m (map str str)) (k str)) (result str config-error)
  >   (match (get m k)
  >     ((some v) (result.ok v))
  >     ((none) (result.err (config-error.missing k)))))
  > (defn port ((m (map str str))) (result i64 config-error)
  >   (let ((s (? lookup m "port")))
  >     (match (parse-i64 s)
  >       ((some n) (result.ok n))
  >       ((none) (result.err (config-error.bad-value "port" s))))))
  > (defn load ((m (map str str))) (result i64 error)
  >   (result.ok (? port m)))
  > (defn start ((m (map str str))) (result i64 error)
  >   (match (load m)
  >     ((ok p) (result.ok p))
  >     ((err e) (result.err (error "starting server" e)))))
  > (defn kind ((e error)) str
  >   (match (error-as e config-error)
  >     ((some ce) (match ce ((missing k) (concat "missing " k)) ((bad-value k _) (concat "bad " k))))
  >     ((none) "other")))
  > (defn describe ((r (result i64 error))) str
  >   (match r
  >     ((ok p) (concat "port " (str p)))
  >     ((err e) (concat (msg e) " [" (kind e) "]"))))
  > (defn main () i64
  >   (println (describe (start (map str str ("port" "8080")))))
  >   (println (describe (start (map str str))))
  >   (println (describe (start (map str str ("port" "x")))))
  >   (println (describe (result.err (error "plain"))))
  >   (println (match (cause (error "outer" (error "inner"))) ((some c) (msg c)) ((none) "no cause")))
  >   (println (match (cause (error "alone")) ((some c) (msg c)) ((none) "no cause")))
  >   0)
  > X
  $ prat errs.prat
  $ ./errs
  port 8080
  starting server: missing key port [missing port]
  starting server: bad value for port: x [bad port]
  plain [other]
  inner
  no cause
