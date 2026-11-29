Character literals are code points:

  $ cat > chars.prat <<'X'
  > (import "std/io" (print println))
  > (import "std/str" (concat))
  > (defn count ((s str) (c i32)) i64
  >   (var n 0)
  >   (for (r s) (when (= r c) (set n (+ n 1))))
  >   n)
  > (defn main () i64
  >   (let ((b (make buf))
  >         (s "a(b) \"q\" \\ é")
  >         (first u8 \a))
  >     (println (concat (str \a) " " (str \() " " (str \") " " (str \\) " " (str \é) " " (str \世) " " (str \u00e9)))
  >     (println (concat (str \newline) " " (str \space) " " (str \tab) " " (str \return)))
  >     (println (str (count s \é)))
  >     (println (str (= (at s 1) \()))
  >     (b.append-rune \世)
  >     (b.append-rune \newline)
  >     (print (str b))
  >     (as i64 first)))
  > X
  $ prat chars.prat && ./chars
  97 40 34 92 233 19990 233
  10 32 9 13
  1
  true
  世
  [97]

Errors:

  $ printf '(defn f () u8 \\é)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: in f: \u00e9 is not ASCII: it does not fit u8
  [1]

  $ printf '(defn f () i64 \\ab)' > a.prat
  $ prat a.prat
  error: a.prat:1:16: bad character literal \ab
  [1]

  $ printf '(defn f () i64 \\u12)' > a.prat
  $ prat a.prat
  error: a.prat:1:16: bad character literal \u12
  [1]

  $ printf '(defn f () i64 (+ 1 \\ )))' > a.prat
  $ prat a.prat
  error: a.prat:1:21: bad character literal
  [1]
