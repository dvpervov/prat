let source = {|
(defenum (option T) (some (value T)) (none))
(defenum (result T E) (ok (value T)) (err (error E)))
|}
