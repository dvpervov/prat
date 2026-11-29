  $ printf '(defn f ((x i64)) i64 ! {fail} x)' > a.prat
  $ prat a.prat
  error: fail needs a tag set: (fail {tag ...})
  [1]

  $ printf '(defn f ((x u7)) i64 x)' > a.prat
  $ prat a.prat
  error: unknown type: u7
  [1]

  $ printf '(defn f ((x i64)) i64 (if x 1))' > a.prat
  $ prat a.prat
  error: bad if: (if x 1)
  [1]

  $ printf '(extern g ((x i64)) i64 x)' > a.prat
  $ prat a.prat
  error: bad extern: (extern g ((x i64)) i64 x)
  [1]

  $ printf '(foo)' > a.prat
  $ prat a.prat
  error: bad top-level form: (foo)
  [1]

  $ printf '(defn f () i64 (let (x 1) x))' > a.prat
  $ prat a.prat
  error: bad binding: x
  [1]

  $ printf '(defn f () i64 (let ((x 1))))' > a.prat
  $ prat a.prat
  error: bad let: (let ((x 1)))
  [1]

  $ printf '(defn f () i32 (as i32))' > a.prat
  $ prat a.prat
  error: bad as: (as i32)
  [1]

  $ printf '(defn f () u128 1)' > a.prat
  $ prat a.prat
  error: unknown type: u128
  [1]

  $ printf '(defn f () unit (do (var x)))' > a.prat
  $ prat a.prat
  error: bad var: (var x)
  [1]

  $ printf '(defn f () unit (set x))' > a.prat
  $ prat a.prat
  error: bad set: (set x)
  [1]

  $ printf '(defn f () unit (while true))' > a.prat
  $ prat a.prat
  error: bad while: (while true)
  [1]

  $ printf '(defn f () unit (while true (break 1)))' > a.prat
  $ prat a.prat
  error: bad break: (break 1)
  [1]

  $ printf '(defn f () i64 (return 1 2))' > a.prat
  $ prat a.prat
  error: bad return: (return 1 2)
  [1]

  $ printf '(defn f () unit (for (i 0) (do)))' > a.prat
  $ prat a.prat
  error: bad for: (for (i 0) (do))
  [1]

  $ printf '(defn f () unit (do (slice)))' > a.prat
  $ prat a.prat
  error: bad slice: (slice)
  [1]

  $ printf '(defn f () unit (do (make (slice i64))))' > a.prat
  $ prat a.prat
  error: bad make: (make (slice i64))
  [1]

  $ printf '(defn f () unit (set (at xs) 1))' > a.prat
  $ prat a.prat
  error: bad set: (set (at xs) 1)
  [1]
