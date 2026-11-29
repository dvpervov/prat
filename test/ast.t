  $ printf '(defn f ((x i64)) i64 ! {fail} x)' > a.prat
  $ prat a.prat
  error: fail needs a tag set: (fail {tag ...})
  [1]

  $ printf '(defn f ((x u8)) i64 x)' > a.prat
  $ prat a.prat
  error: unknown type: u8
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
