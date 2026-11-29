type t =
  | Sym of string
  | Int of int64
  | Float of float
  | Str of string
  | Char of int
  | List of t list
  | Braces of t list

exception Error = Lexer.Error

let parse_all src =
  let lexbuf = Lexing.from_string src in
  let tok = ref (Lexer.token lexbuf) in
  let next () = tok := Lexer.token lexbuf in
  let rec form () =
    match !tok with
    | Lexer.SYM s -> next (); Sym s
    | INT n -> next (); Int n
    | FLOAT f -> next (); Float f
    | STR s -> next (); Str s
    | CHAR c -> next (); Char c
    | LPAREN -> next (); List (items Lexer.RPAREN)
    | LBRACE -> next (); Braces (items Lexer.RBRACE)
    | RPAREN -> raise (Error "unexpected )")
    | RBRACE -> raise (Error "unexpected }")
    | EOF -> raise (Error "unexpected end of input")
  and items close =
    let rec go acc =
      if !tok = close then (next (); List.rev acc)
      else go (form () :: acc)
    in
    go []
  in
  let rec top acc = if !tok = Lexer.EOF then List.rev acc else top (form () :: acc) in
  top []

let float_to_string f =
  let s = Printf.sprintf "%.17g" f in
  if String.contains s '.' || String.contains s 'e' then s else s ^ ".0"

let escape s =
  let b = Buffer.create (String.length s) in
  String.iter
    (function
      | '\n' -> Buffer.add_string b "\\n"
      | '\t' -> Buffer.add_string b "\\t"
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | c -> Buffer.add_char b c)
    s;
  Buffer.contents b

let rec to_string = function
  | Sym s -> s
  | Int n -> Int64.to_string n
  | Float f -> float_to_string f
  | Str s -> "\"" ^ escape s ^ "\""
  | Char 10 -> "\\newline"
  | Char 32 -> "\\space"
  | Char 9 -> "\\tab"
  | Char 13 -> "\\return"
  | Char c when c > 32 && c < 127 -> "\\" ^ String.make 1 (Char.chr c)
  | Char c -> Printf.sprintf "\\u%04x" c
  | List xs -> "(" ^ String.concat " " (List.map to_string xs) ^ ")"
  | Braces xs -> "{" ^ String.concat " " (List.map to_string xs) ^ "}"
