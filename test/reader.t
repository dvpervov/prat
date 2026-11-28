  $ printf '(a (b)' > unclosed.prat
  $ prat unclosed.prat
  error: unexpected end of input
  [1]

  $ printf '(a })' > mismatch.prat
  $ prat mismatch.prat
  error: unexpected }
  [1]

  $ printf ')' > stray.prat
  $ prat stray.prat
  error: unexpected )
  [1]

  $ printf '"abc' > str.prat
  $ prat str.prat
  error: unterminated string
  [1]

  $ printf '"a\\qb"' > esc.prat
  $ prat esc.prat
  error: unknown escape \q
  [1]
