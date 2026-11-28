{
type token =
  | LPAREN
  | RPAREN
  | LBRACE
  | RBRACE
  | SYM of string
  | INT of int64
  | FLOAT of float
  | STR of string
  | EOF

exception Error of string
}

let digit = ['0'-'9']
let int = '-'? digit+
let float = '-'? digit+ '.' digit+
let sym = [^ ' ' '\t' '\r' '\n' '(' ')' '{' '}' '"']+

rule token = parse
  | [' ' '\t' '\r' '\n']+ { token lexbuf }
  | "--" [^ '\n']*       { token lexbuf }
  | '('                  { LPAREN }
  | ')'                  { RPAREN }
  | '{'                  { LBRACE }
  | '}'                  { RBRACE }
  | '"'                  { STR (string (Buffer.create 16) lexbuf) }
  | int as s             { INT (Int64.of_string s) }
  | float as s           { FLOAT (float_of_string s) }
  | sym as s             { SYM s }
  | eof                  { EOF }

and string buf = parse
  | '"'         { Buffer.contents buf }
  | "\\n"       { Buffer.add_char buf '\n'; string buf lexbuf }
  | "\\t"       { Buffer.add_char buf '\t'; string buf lexbuf }
  | "\\\""      { Buffer.add_char buf '"'; string buf lexbuf }
  | "\\\\"      { Buffer.add_char buf '\\'; string buf lexbuf }
  | '\\' _ as s { raise (Error ("unknown escape " ^ s)) }
  | eof         { raise (Error "unterminated string") }
  | _ as c      { Buffer.add_char buf c; string buf lexbuf }
