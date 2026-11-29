  $ printf '(a (b)' > unclosed.prat
  $ prat unclosed.prat
  error: unclosed.prat:1:7: unexpected end of input
  [1]

  $ printf '(a })' > mismatch.prat
  $ prat mismatch.prat
  error: mismatch.prat:1:4: unexpected }
  [1]

  $ printf ')' > stray.prat
  $ prat stray.prat
  error: stray.prat:1:1: unexpected )
  [1]

  $ printf '"abc' > str.prat
  $ prat str.prat
  error: str.prat:1:5: unterminated string
  [1]

  $ printf '"a\\qb"' > esc.prat
  $ prat esc.prat
  error: esc.prat:1:3: unknown escape \q
  [1]

Quote syntax is read, but only meta code may use it:

  $ printf '(defn f () i64\n  `(a ,b ,@(c d)))' > q.prat
  $ prat q.prat
  error: q.prat:2:3: quote syntax is only allowed in meta code: `(a ,b ,@(c d))
  [1]

  $ printf '(defn f () i64 (g ,x))' > q.prat
  $ prat q.prat
  error: q.prat:1:19: quote syntax is only allowed in meta code: ,x
  [1]

Commas and backquotes are no longer part of symbols:

  $ printf '(defn f ((a i64)) i64 a,b)' > q.prat
  $ prat q.prat
  error: q.prat:1:24: quote syntax is only allowed in meta code: ,b
  [1]
