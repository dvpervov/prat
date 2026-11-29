type pos = { file : string; line : int; col : int }

type t =
  | Sym of string
  | Int of int64
  | UInt of int64
  | Float of float
  | Str of string
  | Char of int
  | List of pos * t list
  | Braces of pos * t list

exception Error = Lexer.Error

let prefix p = Printf.sprintf "%s:%d:%d: " p.file p.line p.col

let pos_of (p : Lexing.position) = { file = p.pos_fname; line = p.pos_lnum; col = p.pos_cnum - p.pos_bol + 1 }

let parse_all ?(file = "") src =
  let lexbuf = Lexing.from_string src in
  Lexing.set_filename lexbuf file;
  let tok = ref (Lexer.token lexbuf) in
  let tok_pos = ref (pos_of (Lexing.lexeme_start_p lexbuf)) in
  let next () =
    tok := Lexer.token lexbuf;
    tok_pos := pos_of (Lexing.lexeme_start_p lexbuf)
  in
  let fail msg = raise (Error (prefix !tok_pos ^ msg)) in
  let rec form () =
    match !tok with
    | Lexer.SYM s -> next (); Sym s
    | INT n -> next (); Int n
    | UINT n -> next (); UInt n
    | FLOAT f -> next (); Float f
    | STR s -> next (); Str s
    | CHAR c -> next (); Char c
    | LPAREN -> let p = !tok_pos in next (); List (p, items Lexer.RPAREN)
    | LBRACE -> let p = !tok_pos in next (); Braces (p, items Lexer.RBRACE)
    | BACKQUOTE -> wrap "quasiquote"
    | COMMA -> wrap "unquote"
    | COMMA_AT -> wrap "unquote-splicing"
    | RPAREN -> fail "unexpected )"
    | RBRACE -> fail "unexpected }"
    | EOF -> fail "unexpected end of input"
  and wrap name =
    let p = !tok_pos in
    next ();
    List (p, [ Sym name; form () ])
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
  | UInt n -> Printf.sprintf "%Lu" n
  | Float f -> float_to_string f
  | Str s -> "\"" ^ escape s ^ "\""
  | Char 10 -> "\\newline"
  | Char 32 -> "\\space"
  | Char 9 -> "\\tab"
  | Char 13 -> "\\return"
  | Char c when c > 32 && c < 127 -> "\\" ^ String.make 1 (Char.chr c)
  | Char c -> Printf.sprintf "\\u%04x" c
  | List (_, [ Sym "quasiquote"; x ]) -> "`" ^ to_string x
  | List (_, [ Sym "unquote"; x ]) -> "," ^ to_string x
  | List (_, [ Sym "unquote-splicing"; x ]) -> ",@" ^ to_string x
  | List (_, xs) -> "(" ^ String.concat " " (List.map to_string xs) ^ ")"
  | Braces (_, xs) -> "{" ^ String.concat " " (List.map to_string xs) ^ "}"
