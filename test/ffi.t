Calling C with opaque pointers and C strings:

  $ cat > ffi.prat <<'X'
  > (import "std/io" (println))
  > (import "std/str" (to-c from-c))
  > (extern getenv ((name (ptr u8))) (ptr u8) ! {io})
  > (extern strlen ((s (ptr u8))) u64)
  > (extern write ((fd i32) (buf (ptr u8)) (n u64)) i64 ! {io})
  > (extern srand ((seed u32)) unit)
  > (extern fflush ((stream (ptr u8))) i32 ! {io})
  > (defn env ((name str)) (option str) ! {io}
  >   (let ((p (getenv (to-c name))))
  >     (if (= p null) option.none (option.some (from-c p)))))
  > (defn show ((o (option str))) str (match o ((some s) s) ((none) "unset")))
  > (defn main () i64
  >   (println (show (env "PRAT_SET")))
  >   (println (show (env "PRAT_UNSET")))
  >   (println (str (strlen (to-c "hello"))))
  >   (fflush null)
  >   (write 1 (data "raw bytes\n") 10)
  >   (srand 42)
  >   (let ((xs (slice u8 72 105 10))
  >         (none (ptr u8) null))
  >     (write 1 (data xs) (as u64 (len xs)))
  >     (if (= none null) 0 1)))
  > X
  $ prat ffi.prat && PRAT_SET=hello ./ffi
  hello
  unset
  5
  raw bytes
  Hi

A null C string is a runtime error:

  $ printf '(import "std/str" (from-c)) (defn main () i64 (len (from-c null)))' > a.prat
  $ prat a.prat && ./a
  null pointer passed to str/from-c
  [2]

Errors:

  $ printf '(extern puts ((s str)) i32) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: extern puts: str cannot be passed to C
  [1]

  $ printf '(extern f () str) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:1: extern f: str cannot be returned from C
  [1]

  $ printf '(defn main () i64 (let ((p null)) 0))' > a.prat
  $ prat a.prat
  error: a.prat:1:19: in main: cannot infer the type of null
  [1]

  $ printf '(defn main () i64 (let ((n i64 null)) n))' > a.prat
  $ prat a.prat
  error: a.prat:1:19: in main: null needs a pointer type, got i64
  [1]

  $ printf '(import "std/str" (from-c)) (defn f ((p (ptr i64))) str (from-c p)) (defn main () i64 0)' > a.prat
  $ prat a.prat
  error: a.prat:1:57: in f: str/from-c cannot be applied to ((ptr i64))
  [1]
