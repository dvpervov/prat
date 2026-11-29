Hex integer literals:

  $ cat > hex.prat <<'X'
  > (import "std/io" (println))
  > (defn main () i64
  >   (let ((m u64 0xFFFFFFFFFFFFFFFF)
  >         (b u8 0xff))
  >     (println (str (+ 0x10 0x1F)))
  >     (println (str -0x10))
  >     (println (str m))
  >     (println (str b))
  >     (println (str -0x8000000000000000))
  >     0))
  > X
  $ prat hex.prat && ./hex
  47
  -16
  18446744073709551615
  255
  -9223372036854775808

  $ printf '(defn main () i64 0xFFFFFFFFFFFFFFFF)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: in main: 18446744073709551615 does not fit i64
  [1]

  $ printf '(defn main () i64 -0xFFFFFFFFFFFFFFFF)' > a.prat
  $ prat a.prat
  error: a.prat:1:19: integer literal too large: -0xFFFFFFFFFFFFFFFF
  [1]

String escapes:

  $ cat > esc.prat <<'X'
  > (import "std/io" (println))
  > (defn main () i64
  >   (let ((nul "a\0b"))
  >     (println "\x41\x42\u{e9}\u{1F600}")
  >     (println (str (len nul)))
  >     (println (str (at nul 1)))
  >     (println (str (at "\r" 0)))
  >     (println (str (len "\u{1F600}")))
  >     (println (str (len "\xff")))
  >     0))
  > X
  $ prat esc.prat && ./esc
  ABé😀
  3
  0
  13
  4
  1

  $ printf '(defn main () i64 (len "\\u{D800}"))' > a.prat
  $ prat a.prat
  error: a.prat:1:25: bad unicode escape u{D800}
  [1]

  $ printf '(defn main () i64 (len "\\u{110000}"))' > a.prat
  $ prat a.prat
  error: a.prat:1:25: bad unicode escape u{110000}
  [1]

  $ printf '(defn main () i64 (len "\\xZZ"))' > a.prat
  $ prat a.prat
  error: a.prat:1:25: unknown escape \x
  [1]
