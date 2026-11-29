let packages =
  [
    ("std/io", [ "print"; "println" ]);
    ("std/str", [ "concat"; "sub"; "append"; "append-rune"; "parse-f64"; "parse-i64" ]);
    ("std/map", [ "get"; "put"; "del" ]);
    ("std/vec", [ "push"; "pop"; "to-slice" ]);
    ("std/error", [ "msg"; "cause" ]);
  ]
