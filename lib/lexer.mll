{
type token =
  | LPAREN
  | RPAREN
  | LBRACE
  | RBRACE
  | SYM of string
  | INT of int64
  | UINT of int64
  | FLOAT of float
  | STR of string
  | CHAR of int
  | BACKQUOTE
  | COMMA
  | COMMA_AT
  | EOF

exception Error of string

let fail lexbuf msg =
  let p = Lexing.lexeme_start_p lexbuf in
  raise (Error (Printf.sprintf "%s:%d:%d: %s" p.pos_fname p.pos_lnum (p.pos_cnum - p.pos_bol + 1) msg))

let named lexbuf = function
  | "newline" -> 10
  | "space" -> 32
  | "tab" -> 9
  | "return" -> 13
  | w when String.length w = 1 -> Char.code w.[0]
  | w -> fail lexbuf ("bad character literal \\" ^ w)

let encode buf c =
  let add n = Buffer.add_char buf (Char.chr n) in
  if c < 0x80 then add c
  else if c < 0x800 then (add (0xC0 lor (c lsr 6)); add (0x80 lor (c land 0x3F)))
  else if c < 0x10000 then (
    add (0xE0 lor (c lsr 12)); add (0x80 lor ((c lsr 6) land 0x3F)); add (0x80 lor (c land 0x3F)))
  else (
    add (0xF0 lor (c lsr 18));
    add (0x80 lor ((c lsr 12) land 0x3F));
    add (0x80 lor ((c lsr 6) land 0x3F));
    add (0x80 lor (c land 0x3F)))

let decode s =
  let b i = Char.code s.[i] in
  match String.length s with
  | 2 -> ((b 0 land 0x1F) lsl 6) lor (b 1 land 0x3F)
  | 3 -> ((b 0 land 0x0F) lsl 12) lor ((b 1 land 0x3F) lsl 6) lor (b 2 land 0x3F)
  | 4 -> ((b 0 land 0x07) lsl 18) lor ((b 1 land 0x3F) lsl 12) lor ((b 2 land 0x3F) lsl 6) lor (b 3 land 0x3F)
  | _ -> raise (Error "bad character literal")
}

let digit = ['0'-'9']
let int = '-'? digit+ | '-'? "0x" ['0'-'9' 'a'-'f' 'A'-'F']+
let float = '-'? digit+ '.' digit+
let sym = [^ ' ' '\t' '\r' '\n' '(' ')' '{' '}' '"' '\\' '`' ',']+
let hex = ['0'-'9' 'a'-'f' 'A'-'F']
let word = ['a'-'z' 'A'-'Z'] ['a'-'z' 'A'-'Z' '0'-'9' '-']*
let utf8 = ['\xc0'-'\xf7'] ['\x80'-'\xbf'] ['\x80'-'\xbf']? ['\x80'-'\xbf']?

rule token = parse
  | [' ' '\t' '\r']+     { token lexbuf }
  | '\n'                 { Lexing.new_line lexbuf; token lexbuf }
  | "--" [^ '\n']*       { token lexbuf }
  | '('                  { LPAREN }
  | ')'                  { RPAREN }
  | '{'                  { LBRACE }
  | '}'                  { RBRACE }
  | '`'                  { BACKQUOTE }
  | ",@"                 { COMMA_AT }
  | ','                  { COMMA }
  | '"'                  { STR (string (Buffer.create 16) lexbuf) }
  | int as s             {
      match Int64.of_string_opt s with
      | Some n when n > 0L && String.starts_with ~prefix:"-0x" s ->
          fail lexbuf ("integer literal too large: " ^ s)
      | Some n when n < 0L && s.[0] <> '-' -> UINT n
      | Some n -> INT n
      | None -> (
          match (s.[0], Int64.of_string_opt ("0u" ^ s)) with
          | '-', _ | _, None -> fail lexbuf ("integer literal too large: " ^ s)
          | _, Some n -> UINT n) }
  | float as s           { FLOAT (float_of_string s) }
  | '\\' 'u' (hex hex hex hex as h) { CHAR (int_of_string ("0x" ^ h)) }
  | '\\' (word as w)     { CHAR (named lexbuf w) }
  | '\\' (utf8 as u)     { CHAR (decode u) }
  | '\\' (['!'-'~'] as c) { CHAR (Char.code c) }
  | '\\'                 { fail lexbuf "bad character literal" }
  | sym as s             { SYM s }
  | eof                  { EOF }

and string buf = parse
  | '"'         { Buffer.contents buf }
  | "\\n"       { Buffer.add_char buf '\n'; string buf lexbuf }
  | "\\t"       { Buffer.add_char buf '\t'; string buf lexbuf }
  | "\\r"       { Buffer.add_char buf '\r'; string buf lexbuf }
  | "\\0"       { Buffer.add_char buf (Char.chr 0); string buf lexbuf }
  | "\\x" (['0'-'9' 'a'-'f' 'A'-'F'] ['0'-'9' 'a'-'f' 'A'-'F'] as h)
                { Buffer.add_char buf (Char.chr (int_of_string ("0x" ^ h))); string buf lexbuf }
  | "\\u{" (['0'-'9' 'a'-'f' 'A'-'F']+ as h) '}'
                { let c = if String.length h > 6 then -1 else int_of_string ("0x" ^ h) in
                  if c < 0 || c > 0x10FFFF || (c >= 0xD800 && c <= 0xDFFF) then
                    fail lexbuf ("bad unicode escape u{" ^ h ^ "}");
                  encode buf c; string buf lexbuf }
  | "\\\""      { Buffer.add_char buf '"'; string buf lexbuf }
  | "\\\\"      { Buffer.add_char buf '\\'; string buf lexbuf }
  | '\\' _ as s { fail lexbuf ("unknown escape " ^ s) }
  | '\n'        { Lexing.new_line lexbuf; Buffer.add_char buf '\n'; string buf lexbuf }
  | eof         { fail lexbuf "unterminated string" }
  | _ as c      { Buffer.add_char buf c; string buf lexbuf }
