Errors:

  $ printf '(defn f ((s str)) unit ! {mut} (set (at s 0) 65))' > a.prat
  $ prat a.prat
  error: a.prat:1:32: in f: cannot write to a str: strings are immutable
  [1]

  $ printf '(import "std/str" (append-rune)) (defn f ((b buf)) unit ! {mut} (append-rune b "x"))' > a.prat
  $ prat a.prat
  error: a.prat:1:65: in f: str/append-rune cannot be applied to (buf str)
  [1]

  $ printf '(import "std/str" (sub)) (defn f ((s str)) str (sub s true 2))' > a.prat
  $ prat a.prat
  error: a.prat:1:48: in f: str/sub cannot be applied to (str bool i64)
  [1]

  $ printf '(import "std/str" (append-rune)) (defn f ((b buf)) unit ! {mut} (append-rune b 2147483648))' > a.prat
  $ prat a.prat
  error: a.prat:1:65: in f: 2147483648 does not fit i32
  [1]

Bytes, substrings and code points:

  $ cat > utf8.prat <<'X'
  > (import "std/io" (print println))
  > (import "std/str" (concat sub append-rune))
  > (defn count-runes ((s str)) i64
  >   (do (var n 0) (for (c s) (set n (+ n 1))) n))
  > (defn main () i64
  >   (let ((s "héllo, 世界")
  >         (b (make buf)))
  >     (do (println (concat (str (len s)) " bytes, " (str (count-runes s)) " runes"))
  >         (println (concat (str (at s 0)) " " (str (at s 1)) " " (str (at s 2))))
  >         (println (sub "hello world" 6 11))
  >         (println (concat "[" (sub s 0 0) "]"))
  >         (for (c "é世") (do (print (str c)) (print " ")))
  >         (println "")
  >         (append-rune b 72)
  >         (append-rune b 233)
  >         (append-rune b 19990)
  >         (append-rune b 128512)
  >         (append-rune b 55296)
  >         (append-rune b -1)
  >         (println (str b))
  >         (println (str (count-runes (str b))))
  >         0)))
  > X
  $ prat utf8.prat
  $ ./utf8
  14 bytes, 9 runes
  104 195 169
  world
  []
  233 19990 
  Hé世😀��
  6

Invalid UTF-8 decodes to U+FFFD, one byte at a time:

  $ printf '(import "std/io" (print println)) (defn main () i64 (do (for (c "a\377\303b") (do (print (str c)) (print " "))) (println "") 0))' > bad.prat
  $ prat bad.prat
  $ ./bad
  97 65533 65533 98 

Out-of-range substrings exit with 2:

  $ printf '(import "std/str" (sub)) (defn main () i64 (len (sub "abc" 2 5)))' > subo.prat
  $ prat subo.prat
  $ ./subo
  substring [2, 5) out of range for length 3
  [2]

Parsing numbers:

  $ cat > nums.prat <<'X'
  > (import "std/io" (println))
  > (import "std/str" (concat parse-f64 parse-i64))
  > (defn f ((s str)) str (match (parse-f64 s) ((some v) (str v)) ((none) "none")))
  > (defn i ((s str)) str (match (parse-i64 s) ((some v) (str v)) ((none) "none")))
  > (defn main () i64
  >   (do (println (concat (f "3.25") " " (f "-1e3") " " (f "0.1") " " (f "") " " (f " 1") " " (f "1x")))
  >       (println (concat (i "42") " " (i "-7") " " (i "9223372036854775807") " " (i "9223372036854775808") " " (i "4.5") " " (i "")))
  >       0))
  > X
  $ prat nums.prat
  $ ./nums
  3.25 -1000.0 0.1 none none none
  42 -7 9223372036854775807 none none none
