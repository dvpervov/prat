Errors:

  $ printf '(defn f ((m (map f64 i64))) i64 0)' > a.prat
  $ prat a.prat
  error: in f: map keys must be integers, bool or str, got f64
  [1]

  $ printf '(import "std/map" (get)) (defn f ((m (map str i64))) i64 (match (get m 1) ((some v) v) ((none) 0)))' > a.prat
  $ prat a.prat
  error: a.prat:1:65: in f: map/get cannot be applied to ((map str i64) i64)
  [1]

  $ printf '(import "std/map" (put)) (defn f ((m (map str i64))) unit ! {mut} (put m "a" true))' > a.prat
  $ prat a.prat
  error: a.prat:1:67: in f: map/put cannot be applied to ((map str i64) str bool)
  [1]

  $ printf '(defn f () i64 (len (make (map str i64) 3)))' > a.prat
  $ prat a.prat
  error: a.prat:1:21: in f: make (map str i64) takes no length
  [1]

  $ printf '(defn f () i64 (len (map str i64 ("a" true))))' > a.prat
  $ prat a.prat
  error: a.prat:1:21: in f: map value has type bool, expected i64
  [1]

  $ printf '(defn f ((a (map str i64))) bool (= a a))' > a.prat
  $ prat a.prat
  error: a.prat:1:34: in f: = cannot be applied to ((map str i64) (map str i64))
  [1]

  $ printf '(defn f ((m (map str i64))) unit (for ((k k) m) (do)))' > a.prat
  $ prat a.prat
  error: a.prat:1:34: in f: k is already defined
  [1]

  $ printf '(import "std/map" (put)) (defn f ((m (map str i64))) unit (put m "a" 1)) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: in f: writing to a map requires effect mut, which is not declared
  [1]

Running:

  $ cat > words.prat <<'X'
  > (import "std/io" (println))
  > (import "std/str" (concat))
  > (import "std/map" (get put del))
  > (defn count-words ((ws (slice str))) (map str i64)
  >   (let ((m (make (map str i64))))
  >     (do (for (w ws)
  >           (put m w (+ 1 (match (get m w) ((some n) n) ((none) 0)))))
  >         m)))
  > (defn show ((o (option i64))) str
  >   (match o ((some v) (str v)) ((none) "none")))
  > (defn main () i64
  >   (let ((counts (count-words (slice str "a" "b" "a" "c" "a")))
  >         (names (map i64 str (1 "one") (2 "two")))
  >         (big (make (map i64 i64)))
  >         (alias big))
  >     (do (println (concat (show (get counts "a")) " " (show (get counts "z")) " " (str (len counts))))
  >         (del counts "b")
  >         (del counts "nope")
  >         (println (concat (show (get counts "b")) " " (str (len counts))))
  >         (println (match (get names 2) ((some s) s) ((none) "?")))
  >         (var total 0)
  >         (for ((k v) counts) (set total (+ total (+ v (len k)))))
  >         (println (str total))
  >         (for (i 0 1000) (put alias i (* i 2)))
  >         (for (i 0 500) (del big (* i 2)))
  >         (put big 4 7)
  >         (println (concat (str (len big)) " " (show (get big 777)) " " (show (get big 4)) " " (show (get big 6))))
  >         0)))
  > X
  $ prat words.prat
  $ ./words
  3 none 3
  none 2
  two
  6
  501 1554 7 none
