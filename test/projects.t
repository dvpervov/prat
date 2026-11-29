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
  > (import "geo")
  > (defn point ((p geo/point)) str (concat "(" (str (. p x)) ", " (str (. p y)) ")"))
  > (defn area ((s geo/shape)) str (concat "area " (str (geo/area s))))
  > X
  $ cat > main.prat <<'X'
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
  error: main.prat: unknown package geo in geo/area
  [1]

  $ printf '(import "geo") (defn main () i64 (geo/volume 1))' > main.prat
  $ prat build
  error: main.prat: geo has no definition volume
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
  error: duplicate function geo/area
  [1]
  $ rm geo/dup.prat

  $ printf '(defn f ((area i64)) i64 area)' > geo/bad.prat
  $ prat build
  error: geo/bad.prat: area is already defined as a function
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

  $ printf '(project :targets (slice target (target :name (concat "a" "b") :main "main.prat")))' > project.prat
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
  error: main.prat: area is already defined as an import
  [1]

  $ printf '(import "lib/geo" :as a) (import "lib/geo" :as b (norm)) (import "lib/geo" :as c (norm)) (defn main () i64 0)' > main.prat
  $ prat build
  error: main.prat: two imports bring in norm
  [1]

  $ printf '(import "lib/geo" :as) (defn main () i64 0)' > main.prat
  $ prat build
  error: main.prat: bad import: (import "lib/geo" :as)
  [1]
