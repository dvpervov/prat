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
