A single file may only import std:

  $ printf '(import "utils/x") (defn main () i64 0)' > single.prat
  $ prat single.prat
  error: single.prat imports utils/x: a single file may only import std; use prat build
  [1]

  $ printf '(import "std/json") (defn main () i64 0)' > single.prat
  $ prat single.prat
  error: no such package std/json
  [1]

prat build needs a project:

  $ mkdir empty && cd empty && prat build
  error: no project.prat found in this directory or any parent
  [1]

A project with the default target (main.prat, named after the directory) and packages:

  $ mkdir -p app/geo app/text/fmt && cd app
  $ printf '(project)' > project.prat
  $ cat > geo/shapes.prat <<'X'
  > (defstruct point (x i64) (y i64))
  > (defenum shape (circle (r i64)) (rect (w i64) (h i64)))
  > (defn area ((s shape)) i64
  >   (match s ((circle r) (* 3 (* r r))) ((rect w h) (* w h))))
  > X
  $ cat > geo/points.prat <<'X'
  > (defn origin () point (point 0 0))
  > (defn shift ((p point) (dx i64)) point (point (+ (. p x) dx) (. p y)))
  > X
  $ cat > text/fmt/fmt.prat <<'X'
  > (import "std/str" (concat))
  > (import "geo")
  > (defn point ((p geo/point)) str (concat "(" (str (. p x)) ", " (str (. p y)) ")"))
  > (defn area ((s geo/shape)) str (concat "area " (str (geo/area s))))
  > X
  $ cat > main.prat <<'X'
  > (import "std/io" (println))
  > (import "geo")
  > (import "text/fmt")
  > (defn area () i64 42)
  > (defn main () i64
  >   (do (println (fmt/point (geo/shift (geo/origin) 5)))
  >       (println (fmt/area (geo/shape.rect 2 3)))
  >       (println (fmt/area (geo/shape.circle :r 1)))
  >       (area)))
  > X
  $ prat build
  $ ./build/app
  (5, 0)
  area 6
  area 3
  [42]

The runtime is compiled into build/ once and reused:

  $ ls build | grep prat_rt
  prat_rt.c
  prat_rt.h
  prat_rt.o
  $ touch -d '2000-01-01' build/prat_rt.o && prat build && test build/prat_rt.o -ot main.prat && echo reused
  reused

Building from a subdirectory finds the project root:

  $ cd geo && prat build && cd .. && ./build/app > /dev/null
  [42]

Errors:

  $ printf '(import "nowhere") (defn main () i64 0)' > main.prat
  $ prat build
  error: no such package nowhere
  [1]

  $ printf '(defn main () i64 (geo/area 1))' > main.prat
  $ prat build
  error: main.prat:1:19: unknown package geo in geo/area
  [1]

  $ printf '(import "geo") (defn main () i64 (geo/volume 1))' > main.prat
  $ prat build
  error: main.prat:1:34: geo has no definition volume
  [1]

  $ printf '(import "geo") (import "x/geo") (defn main () i64 0)' > main.prat
  $ prat build
  error: main.prat: two imports named geo
  [1]

  $ printf '(import "../geo") (defn main () i64 0)' > main.prat
  $ prat build
  error: main.prat: bad import path ../geo
  [1]

  $ printf '(defn area () i64 1)' > geo/dup.prat
  $ printf '(import "geo") (defn main () i64 0)' > main.prat
  $ prat build
  error: geo/shapes.prat:3:1: duplicate function geo/area
  [1]
  $ rm geo/dup.prat

  $ printf '(defn f ((area i64)) i64 area)' > geo/bad.prat
  $ prat build
  error: geo/bad.prat:1:1: area is already defined as a function
  [1]
  $ rm geo/bad.prat

  $ printf '(import "text/fmt")' > geo/cycle.prat
  $ prat build
  error: import cycle: geo -> text/fmt -> geo
  [1]
  $ rm geo/cycle.prat

  $ cd ..

Multiple targets, building one by name, and project.prat errors:

  $ mkdir -p multi/cmd/tool && cd multi
  $ cat > project.prat <<'X'
  > (project :targets (slice target
  >                     (target :name "one" :main "main.prat")
  >                     (target :name "tool" :main "cmd/tool/main.prat")))
  > X
  $ printf '(defn main () i64 1)' > main.prat
  $ printf '(defn main () i64 2)' > cmd/tool/main.prat
  $ prat build tool && ./build/tool
  [2]
  $ test -e build/one || echo "one not built"
  one not built
  $ prat build && ./build/one
  [1]
  $ prat build nope
  error: no target nope
  [1]

  $ printf '(defn main () i64 0) (import "main")' > cmd/tool/main.prat
  $ prat build tool
  error: no such package main
  [1]

  $ printf '(project :targets 5)' > project.prat
  $ prat build
  error: project.prat: field targets has type (slice target), got i64
  [1]

  $ printf '(project :target (slice target))' > project.prat
  $ prat build
  error: project.prat: project has no field target
  [1]

  $ printf '(project :targets (slice target (target :name (str 5) :main "main.prat")))' > project.prat
  $ prat build
  error: project.prat: only literal values are allowed
  [1]

  $ printf '(project :deps (slice dep (dep :name "geo" :source "s" :rev "r" :hash "h")))' > project.prat
  $ mkdir geo
  $ prat build
  error: a top-level directory cannot be named geo: it is reserved for an import
  [1]

Aliases and selected names:

  $ mkdir -p sel/lib/geo && cd sel
  $ printf '(project)' > project.prat
  $ cat > lib/geo/geo.prat <<'X'
  > (defstruct point (x i64) (y i64))
  > (defenum shape (circle (r i64)) (square (s i64)))
  > (defn area ((s shape)) i64 (match s ((circle r) (* 3 (* r r))) ((square n) (* n n))))
  > (defn norm ((p point)) i64 (+ (. p x) (. p y)))
  > X
  $ cat > main.prat <<'X'
  > (import "lib/geo" :as g (point shape area))
  > (defn main () i64
  >   (let ((p point (point 1 2))
  >         (q (g/point :x 3 :y 4)))
  >     (+ (+ (g/norm p) (g/norm q))
  >        (+ (area (shape.square 3)) (g/area (g/shape.circle 1))))))
  > X
  $ prat build && ./build/sel
  [22]

  $ printf '(import "lib/geo" (volume)) (defn main () i64 0)' > main.prat
  $ prat build
  error: main.prat: geo has no definition volume
  [1]

  $ printf '(import "lib/geo" (area)) (defn area () i64 0) (defn main () i64 0)' > main.prat
  $ prat build
  error: main.prat: area is imported from geo but also defined in this package
  [1]

  $ printf '(import "lib/geo" (area)) (defn main () i64 (let ((area 1)) area))' > main.prat
  $ prat build
  error: main.prat:1:45: area is already defined as an import
  [1]

  $ printf '(import "lib/geo" :as a) (import "lib/geo" :as b (norm)) (import "lib/geo" :as c (norm)) (defn main () i64 0)' > main.prat
  $ prat build
  error: main.prat: two imports bring in norm
  [1]

  $ printf '(import "lib/geo" :as) (defn main () i64 0)' > main.prat
  $ prat build
  error: main.prat: bad import: (import "lib/geo" :as)
  [1]

  $ cd ..

Exports and abstract types:

  $ mkdir -p exp/lib/acc && cd exp
  $ printf '(project)' > project.prat
  $ cat > lib/acc/counter.prat <<'X'
  > (export counter new incr value mood mood-of (color ..) paint)
  > (defstruct counter (n i64))
  > (defenum mood (happy) (sad))
  > (defenum color (red) (green))
  > (defn new () counter (counter 0))
  > (defn incr ((c counter)) counter (counter (+ (. c n) 1)))
  > (defn value ((c counter)) i64 (. c n))
  > (defn secret () i64 7)
  > (defn mood-of ((n i64)) mood (if (> n 1) mood.happy mood.sad))
  > (defn paint ((c color)) i64 (match c ((red) 10) ((green) 20)))
  > X
  $ cat > lib/acc/more.prat <<'X'
  > (export twice)
  > (defn twice ((c counter)) counter (incr (incr c)))
  > X
  $ cat > main.prat <<'X'
  > (import "lib/acc")
  > (defn main () i64
  >   (let ((c (acc/twice (acc/incr (acc/new))))
  >         (m (acc/mood-of (acc/value c))))
  >     (+ (acc/value c) (acc/paint acc/color.green))))
  > X
  $ prat build && ./build/exp
  [23]

Only exported names are visible:

  $ printf '(import "lib/acc") (defn main () i64 (acc/secret))' > main.prat
  $ prat build
  error: main.prat:1:38: acc does not export secret
  [1]

  $ printf '(import "lib/acc" (secret)) (defn main () i64 0)' > main.prat
  $ prat build
  error: main.prat: acc does not export secret
  [1]

Abstract types hide their representation outside the package:

  $ printf '(import "lib/acc") (defn main () i64 (acc/value (acc/counter 5)))' > main.prat
  $ prat build
  error: main.prat:1:49: in main: lib/acc/counter is abstract here: cannot construct it
  [1]

  $ printf '(import "lib/acc") (defn main () i64 (. (acc/new) n))' > main.prat
  $ prat build
  error: main.prat:1:38: in main: lib/acc/counter is abstract here: cannot access its fields
  [1]

  $ printf '(import "lib/acc") (defn main () i64 (do (var c (acc/new)) (set (. c n) 1) 0))' > main.prat
  $ prat build
  error: main.prat:1:60: in main: lib/acc/counter is abstract here: cannot set its fields
  [1]

  $ printf '(import "lib/acc") (defn main () i64 (match (acc/mood-of 2) ((happy) 1) ((sad) 0)))' > main.prat
  $ prat build
  error: main.prat:1:38: in main: lib/acc/mood is abstract here: cannot match on it
  [1]

  $ printf '(import "lib/acc") (defn main () i64 (do (acc/mood-of 1) (let ((m acc/mood acc/mood.happy)) 0)))' > main.prat
  $ prat build
  error: main.prat:1:58: in main: lib/acc/mood is abstract here: cannot construct it
  [1]

Export errors:

  $ printf '(import "lib/acc") (defn main () i64 0)' > main.prat
  $ printf '(export nope)' > lib/acc/bad.prat
  $ prat build
  error: lib/acc exports nope, which is not defined
  [1]

  $ printf '(export (new ..))' > lib/acc/bad.prat
  $ prat build
  error: lib/acc exports new twice
  [1]

  $ printf '(export (secret ..))' > lib/acc/bad.prat
  $ prat build
  error: lib/acc: only types can be exported with (secret ..)
  [1]

  $ printf '(export leak) (defstruct hidden (x i64)) (defn leak () hidden (hidden 1))' > lib/acc/bad.prat
  $ prat build
  error: lib/acc: exported leak mentions unexported type hidden
  [1]

  $ printf '(export (wrap ..)) (defstruct hidden (x i64)) (defstruct wrap (h (slice hidden)))' > lib/acc/bad.prat
  $ prat build
  error: lib/acc: exported wrap mentions unexported type hidden
  [1]

  $ cd ..

std packages work in single files and projects, qualified or selected:

  $ cat > stdq.prat <<'X'
  > (import "std/map")
  > (import "std/io" (println))
  > (import "std/str" :as b (append))
  > (defn get ((x i64)) i64 x)
  > (defn main () i64
  >   (let ((m (make (map str i64)))
  >         (out (make buf)))
  >     (map/put m "a" 1)
  >     (append out "x")
  >     (b/append-rune out 33)
  >     (println (str out))
  >     (+ (get 41) (match (map/get m "a") ((some v) v) ((none) 0)))))
  > X
  $ prat stdq.prat && ./stdq
  x!
  [42]

  $ printf '(import "std/nope") (defn main () i64 0)' > nostd.prat
  $ prat nostd.prat
  error: no such package std/nope
  [1]

  $ printf '(defn main () i64 (let ((m (make (map str i64)))) (get m "a") 0))' > noimp.prat
  $ prat noimp.prat
  error: noimp.prat:1:51: in main: unknown function get
  [1]
