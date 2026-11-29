Errors:

  $ printf '(defn f () f64 (%% 1.5 2.0))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: in f: % cannot be applied to (f64 f64)
  [1]

  $ printf '(defn f ((a f32) (b f64)) f64 (+ a b))' > a.prat
  $ prat a.prat
  error: a.prat:1:31: in f: + cannot be applied to (f32 f64)
  [1]

  $ printf '(defn f () i64 1.5)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: in f: body has type f64, declared i64
  [1]

  $ printf '(defn f () bool (as bool 1.5))' > a.prat
  $ prat a.prat
  error: a.prat:1:17: in f: cannot convert f64 to bool
  [1]

Running:

  $ cat > floats.prat <<'X'
  > (import "std/io" (println))
  > (import "std/str" (concat))
  > (defn area ((r f64)) f64 (* 3.14159 (* r r)))
  > (defn main () i64
  >   (let ((x 2.5)
  >         (h f32 0.1))
  >     (do (println (str (+ x 1)))
  >         (println (str (+ 1 x)))
  >         (println (str (area 2)))
  >         (println (concat (str 0.1) " " (str 1.0) " " (str -2.5) " " (str h)))
  >         (println (str (/ 1.0 3.0)))
  >         (println (str 100000000000000000000.0))
  >         (println (concat (str (/ 1.0 0.0)) " " (str (/ 0.0 0.0))))
  >         (println (concat (str (as i8 300.7)) " " (str (as u8 -5.5)) " " (str (as i32 -3.9))))
  >         (println (concat (str (as i64 100000000000000000000.0)) " " (str (as i32 (/ 0.0 0.0)))))
  >         (println (str (as f64 7)))
  >         (println (concat (str 25000.0) " " (str 0.00001) " " (str 0.000001) " " (str 12345678.9) " " (str 10000000000000000.0)))
  >         (if (and (< x 3) (= (as f32 0.5) 0.5)) 1 0))))
  > X
  $ prat floats.prat
  $ ./floats
  3.5
  3.5
  12.56636
  0.1 1.0 -2.5 0.1
  0.3333333333333333
  1e+20
  inf nan
  127 0 -3
  9223372036854775807 0
  7.0
  25000.0 0.00001 1e-06 12345678.9 10000000000000000.0
  [1]
