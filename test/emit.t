  $ cat > fact.prat <<'X'
  > (defn fact ((n i64)) i64 (if (<= n 1) 1 (* n (fact (- n 1)))))
  > (defn main () i64 (fact 5))
  > X
  $ prat fact.prat
  $ ./fact
  [120]

Arithmetic wraps on overflow:

  $ cat > wrap.prat <<'X'
  > (defn fact ((n i64)) i64 (if (<= n 1) 1 (* n (fact (- n 1)))))
  > (defn main () i64 (% (fact 21) 100))
  > X
  $ prat wrap.prat
  $ ./wrap
  [208]

  $ printf '(defn f () i64 1)' > nomain.prat
  $ prat nomain.prat
  error: missing (defn main () i64 ...)
  [1]

  $ printf '(extern bad-name () i64) (defn main () i64 0)' > ext.prat
  $ prat ext.prat
  error: extern bad-name is not a valid C name
  [1]

let, do and unit:

  $ cat > let.prat <<'X'
  > (defn twice ((x i64)) i64 (let ((y (* x 2)) (z i64 (+ y 0))) z))
  > (defn nothing () unit (do))
  > (defn main () i64
  >   (do (nothing)
  >       (twice 3)
  >       (let ((a (twice 10)) (b (do 1 2 3)) (u (nothing))) (+ a b))))
  > X
  $ prat let.prat
  $ ./let
  [23]

Externs with exact C types:

  $ cat > hi.prat <<'X'
  > (extern putchar ((c i32)) i32 ! {io})
  > (defn main () i64 (do (putchar 72) (putchar 105) (putchar 10) 0))
  > X
  $ prat hi.prat
  $ ./hi
  Hi

Literals take their type from context:

  $ cat > lit.prat <<'X'
  > (defn g ((x u8)) u8 x)
  > (defn main () i64
  >   (let ((x i32 5) (y (+ 1 x)) (z (if true 2 x)))
  >     (as i64 (+ (+ y z) (as i32 (g 3))))))
  > X
  $ prat lit.prat
  $ ./lit
  [11]

Wrapping per width:

  $ printf '(defn main () i64 (let ((x i8 127)) (as i64 (+ x 1))))' > w8.prat
  $ prat w8.prat
  $ ./w8
  [128]

  $ printf '(defn main () i64 (let ((a u32 0)) (as i64 (%% (- a 1) 256))))' > wu32.prat
  $ prat wu32.prat
  $ ./wu32
  [255]

  $ printf '(defn main () i64 (let ((a u16 65535)) (as i64 (* a a))))' > wu16.prat
  $ prat wu16.prat
  $ ./wu16
  [1]

Unsigned comparison:

  $ printf '(defn main () i64 (let ((a u8 200) (b u8 100)) (if (> a b) 1 0)))' > cmp.prat
  $ prat cmp.prat
  $ ./cmp
  [1]

Strings:

  $ cat > hello.prat <<'X'
  > (import "std/io" (print println))
  > (defn greet ((who str)) unit ! {io} (do (print "Hello, ") (println who)))
  > (defn main () i64
  >   (do (greet "world!")
  >       (println "tab:\t quote:\" backslash:\\ question:??=")
  >       (len "héllo")))
  > X
  $ prat hello.prat
  $ ./hello
  Hello, world!
  tab:	 quote:" backslash:\ question:??=
  [6]

  $ cat > streq.prat <<'X'
  > (defn main () i64
  >   (if (and (= "ab" "ab") (and (!= "ab" "abc") (!= "ab" "ac"))) 1 0))
  > X
  $ prat streq.prat
  $ ./streq
  [1]

var and set:

  $ cat > var.prat <<'X'
  > (defn nothing () unit (do (var z 1)))
  > (defn main () i64
  >   (do (var x 1)
  >       (var y u8 250)
  >       (set x (+ x 41))
  >       (set y (+ y 10))
  >       (nothing)
  >       (if (= x 42) (set x (+ x (as i64 y))) (do))
  >       x))
  > X
  $ prat var.prat
  $ ./var
  [46]

while, break, continue (sum of odd numbers up to 10):

  $ cat > loop.prat <<'X'
  > (defn main () i64
  >   (do (var i 0)
  >       (var sum 0)
  >       (while true
  >         (do (set i (+ i 1))
  >             (if (> i 10) (break) (do))
  >             (if (= (% i 2) 0) (continue) (do))
  >             (set sum (+ sum i))))
  >       sum))
  > X
  $ prat loop.prat
  $ ./loop
  [25]

break has type never, so it fits any branch type:

  $ cat > never.prat <<'X'
  > (defn main () i64
  >   (do (var i 0)
  >       (var n 0)
  >       (while true
  >         (do (set i (+ i 1))
  >             (let ((s (if (> i 3) (break) "abc"))
  >                   (k (if (< i 100) 2 (continue))))
  >               (set n (+ n (+ k (len s)))))))
  >       n))
  > X
  $ prat never.prat
  $ ./never
  [15]

return:

  $ cat > ret.prat <<'X'
  > (import "std/io" (println))
  > (defn sign ((x i64)) i64
  >   (do (if (< x 0) (return -1) (do))
  >       (if (= x 0) (return 0) (do))
  >       1))
  > (defn isqrt ((n i64)) i64
  >   (do (var i 0)
  >       (while true
  >         (do (if (= (* i i) n) (return i) (do))
  >             (set i (+ i 1))))
  >       -1))
  > (defn early () unit ! {io}
  >   (do (return)
  >       (println "unreachable")))
  > (defn main () i64
  >   (do (early)
  >       (+ (isqrt 49) (+ (sign -5) (+ (sign 0) (sign 5))))))
  > X
  $ prat ret.prat
  $ ./ret
  [7]

for:

  $ cat > for.prat <<'X'
  > (defn main () i64
  >   (do (var a 0)
  >       (for (i 0 10)
  >         (do (if (= i 3) (continue) (do))
  >             (if (= i 8) (break) (do))
  >             (set a (+ a i))))
  >       (var b u8 0)
  >       (for (i 250 255) (set b (+ b 1)))
  >       (var c 0)
  >       (for (i 0 5) (for (j (+ i 1) 5) (set c (+ c 1))))
  >       (+ a (+ (as i64 b) c))))
  > X
  $ prat for.prat
  $ ./for
  [40]

Slices:

  $ cat > slices.prat <<'X'
  > (defn sum ((xs (slice i64))) i64
  >   (do (var s 0)
  >       (for (i 0 (len xs)) (set s (+ s (at xs i))))
  >       s))
  > (defn small () (slice u8) (slice u8 1 2 3))
  > (defn main () i64
  >   (let ((a (slice i64 10 20 30))
  >         (b (make (slice i64) 5))
  >         (c (small))
  >         (n (slice (slice str) (slice str "a" "bc") (slice str))))
  >     (+ (sum a)
  >        (+ (len b)
  >           (+ (as i64 (at c 2))
  >              (+ (sum b)
  >                 (+ (len n) (len (at (at n 0) 1)))))))))
  > X
  $ prat slices.prat
  $ ./slices
  [72]

Out-of-range indexing aborts:

  $ printf '(import "std/io" (println)) (defn main () i64 (do (println "before") (at (slice i64 1 2) 5)))' > oob.prat
  $ prat oob.prat
  $ ./oob
  before
  index 5 out of range for length 2
  [2]

Writing to slice elements (slices share their elements):

  $ cat > setat.prat <<'X'
  > (defn fill ((xs (slice i64)) (v i64)) unit ! {mut}
  >   (for (i 0 (len xs)) (set (at xs i) (+ v i))))
  > (defn main () i64
  >   (let ((a (make (slice i64) 4))
  >         (b a))
  >     (do (fill a 10)
  >         (set (at a 0) 100)
  >         (set (at b 1) 7)
  >         (+ (at a 0) (+ (at a 1) (at b 3))))))
  > X
  $ prat setat.prat
  $ ./setat
  [120]

  $ printf '(defn main () i64 (do (set (at (slice i64 1) 1) 5) 0))' > setoob.prat
  $ prat setoob.prat
  $ ./setoob
  index 1 out of range for length 1
  [2]

for over slices:

  $ cat > foreach.prat <<'X'
  > (defn main () i64
  >   (do (var sum 0)
  >       (for (x (slice i64 1 2 3 4 5 6))
  >         (do (if (= x 2) (continue) (do))
  >             (if (= x 5) (break) (do))
  >             (set sum (+ sum x))))
  >       (var chars 0)
  >       (for (row (slice (slice str) (slice str "ab" "c") (slice str) (slice str "def")))
  >         (for (s row) (set chars (+ chars (len s)))))
  >       (for (x (slice i64)) (set sum 1000))
  >       (+ sum chars)))
  > X
  $ prat foreach.prat
  $ ./foreach
  [14]

str and concat:

  $ cat > strs.prat <<'X'
  > (import "std/io" (println))
  > (import "std/str" (concat))
  > (defn fact ((n i64)) i64 (if (<= n 1) 1 (* n (fact (- n 1)))))
  > (defn main () i64
  >   (do (println (concat "fact 10 = " (str (fact 10))))
  >       (println (concat (str true) " " (str false) " " (str -42) " " (str (as i8 -128))))
  >       (println (str (as u64 -1)))
  >       (println (concat))
  >       (println (concat "only"))
  >       (len (concat "ab" (str 123)))))
  > X
  $ prat strs.prat
  $ ./strs
  fact 10 = 3628800
  true false -42 -128
  18446744073709551615
  
  only
  [5]

buf:

  $ cat > buf.prat <<'X'
  > (import "std/io" (println))
  > (import "std/str" (append))
  > (defn render ((xs (slice i64))) str
  >   (let ((b (make buf)))
  >     (do (for (x xs) (do (append b (str x)) (append b " ")))
  >         (str b))))
  > (defn grow () i64
  >   (let ((b (make buf)))
  >     (do (for (i 0 1000) (append b "ab"))
  >         (len (str b)))))
  > (defn main () i64
  >   (let ((b (make buf)) (c b))
  >     (do (println (render (slice i64 1 22 333)))
  >         (append c "shared")
  >         (println (str b))
  >         (if (= (grow) 2000) (len b) 0))))
  > X
  $ prat buf.prat
  $ ./buf
  1 22 333 
  shared
  [6]

Arguments and operands are evaluated left to right:

  $ cat > order.prat <<'X'
  > (import "std/io" (print println))
  > (import "std/str" (append))
  > (defn say ((s str) (v i64)) i64 ! {io} (do (print s) v))
  > (defn minus ((a i64) (b i64)) i64 (- a b))
  > (defn main () i64
  >   (let ((b (make buf)))
  >     (do (println (str (- (say "a" 10) (say "b" 3))))
  >         (println (str (minus (say "c" 5) (say "d" 1))))
  >         (for (i (say "l" 0) (say "h" 2)) (do))
  >         (println "")
  >         (append (do (print "x") b) (do (print "y") "z"))
  >         (println (str b))
  >         (println (if (or (= (say "p" 1) 1) (= (say "q" 1) 1)) "!" "?"))
  >         0)))
  > X
  $ prat order.prat
  $ ./order
  ab7
  cd4
  lh
  xyz
  p!
