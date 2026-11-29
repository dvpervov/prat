  $ printf '(defn f ((x i64)) i64 ! {(io)} x)' > a.prat
  $ prat a.prat
  error: a.prat:1:26: bad effect: (io)
  [1]

  $ printf '(defn f ((x u7)) i64 x)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: in f: unknown type: u7
  [1]

  $ printf '(defn f ((x i64)) i64 (if x 1))' > a.prat
  $ prat a.prat
  error: a.prat:1:23: bad if: (if x 1)
  [1]

  $ printf '(extern g ((x i64)) i64 x)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: bad extern: (extern g ((x i64)) i64 x)
  [1]

  $ printf '(foo)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: bad top-level form: (foo)
  [1]

  $ printf '(defn f () i64 (let (x 1) x))' > a.prat
  $ prat a.prat
  error: bad binding: x
  [1]

  $ printf '(defn f () i64 (let ((x 1))))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: bad let: (let ((x 1)))
  [1]

  $ printf '(defn f () i32 (as i32))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: bad as: (as i32)
  [1]

  $ printf '(defn f () u128 1)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: in f: unknown type: u128
  [1]

  $ printf '(defn f () unit (do (var x)))' > a.prat
  $ prat a.prat
  error: a.prat:1:21: bad var: (var x)
  [1]

  $ printf '(defn f () unit (set x))' > a.prat
  $ prat a.prat
  error: a.prat:1:17: bad set: (set x)
  [1]

  $ printf '(defn f () unit (while true))' > a.prat
  $ prat a.prat
  error: a.prat:1:17: bad while: (while true)
  [1]

  $ printf '(defn f () unit (while true (break 1)))' > a.prat
  $ prat a.prat
  error: a.prat:1:29: bad break: (break 1)
  [1]

  $ printf '(defn f () i64 (return 1 2))' > a.prat
  $ prat a.prat
  error: a.prat:1:16: bad return: (return 1 2)
  [1]

  $ printf '(defn f () unit (for (i) (do)))' > a.prat
  $ prat a.prat
  error: a.prat:1:17: bad for: (for (i) (do))
  [1]

  $ printf '(defn f () unit (do (slice)))' > a.prat
  $ prat a.prat
  error: a.prat:1:21: bad slice: (slice)
  [1]

  $ printf '(defn f () unit (do (make)))' > a.prat
  $ prat a.prat
  error: a.prat:1:21: bad make: (make)
  [1]

  $ printf '(defn f () unit (set (at xs) 1))' > a.prat
  $ prat a.prat
  error: a.prat:1:17: bad set: (set (at xs) 1)
  [1]
