let source = {|
(defenum (option T) (none) (some (value T)))
(defenum (result T E) (ok (value T)) (err (error E)))
|}
