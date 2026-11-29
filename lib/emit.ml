open Ast
open Tast

exception Error of string

let error fmt = Printf.ksprintf (fun s -> raise (Error s)) fmt

let escape name =
  let b = Buffer.create (String.length name) in
  String.iter
    (function
      | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_') as c -> Buffer.add_char b c
      | '-' -> Buffer.add_char b '_'
      | c -> Printf.bprintf b "_%02x" (Char.code c))
    name;
  Buffer.contents b

let is_c_ident s =
  s <> ""
  && (match s.[0] with 'a' .. 'z' | 'A' .. 'Z' | '_' -> true | _ -> false)
  && String.for_all
       (function 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> true | _ -> false)
       s

let c_ty = function
  | TInt { signed; bits } -> (if signed then "int" else "uint") ^ string_of_int bits ^ "_t"
  | TBool -> "bool"
  | TUnit -> "prat_unit"
  | TStr -> "prat_str"
  | TNever -> "prat_unit"

let c_uwork = function TInt { bits = 64; _ } -> "uint64_t" | _ -> "uint32_t"
let c_var x = "v_" ^ escape x

let c_int n ty =
  let lit = if n = Int64.min_int then "INT64_MIN" else Printf.sprintf "INT64_C(%Ld)" n in
  if ty = i64 then lit else Printf.sprintf "((%s)%s)" (c_ty ty) lit

let c_str s =
  let b = Buffer.create (String.length s + 16) in
  String.iter
    (function
      | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | ' ' | '!' | '#' .. '>' | '@' | '[' | ']' .. '~') as c
        ->
          Buffer.add_char b c
      | c -> Printf.bprintf b "\\%03o" (Char.code c))
    s;
  Printf.sprintf "((prat_str){(const uint8_t *)\"%s\", %d})" (Buffer.contents b) (String.length s)

let wrapping = [ ("+", "+"); ("-", "-"); ("*", "*") ]

let plain =
  [ ("/", "/"); ("%", "%"); ("<", "<"); ("<=", "<="); (">", ">"); (">=", ">=");
    ("=", "=="); ("!=", "!="); ("and", "&&"); ("or", "||") ]

let ends_with_decl e =
  match e.desc with
  | Do es -> ( match List.rev es with { desc = VarDecl _; _ } :: _ -> true | _ -> false)
  | _ -> false

let rec c_expr c_fn e =
  match e.desc with
  | Int n -> c_int n e.ty
  | As x -> Printf.sprintf "((%s)%s)" (c_ty e.ty) (c_expr c_fn x)
  | Bool b -> if b then "true" else "false"
  | Str s -> c_str s
  | Var x -> c_var x
  | If (c, a, b) when (a.ty = TNever) <> (b.ty = TNever) ->
      let branch x = if x.ty = TNever then c_expr c_fn x else "prat_tmp = " ^ c_expr c_fn x in
      Printf.sprintf "({ %s prat_tmp; if (%s) { %s; } else { %s; } prat_tmp; })" (c_ty e.ty)
        (c_expr c_fn c) (branch a) (branch b)
  | If (c, a, b) ->
      Printf.sprintf "(%s ? %s : %s)" (c_expr c_fn c) (c_expr c_fn a) (c_expr c_fn b)
  | While (c, body) ->
      Printf.sprintf "({ while (%s) { %s; } (prat_unit)0; })" (c_expr c_fn c) (c_expr c_fn body)
  | For (i, lo, hi, body) ->
      let t = c_ty lo.ty and v = c_var i in
      Printf.sprintf "({ %s prat_hi = %s; for (%s %s = %s; %s < prat_hi; %s++) { %s; } (prat_unit)0; })"
        t (c_expr c_fn hi) t v (c_expr c_fn lo) v v (c_expr c_fn body)
  | Break -> "({ break; (prat_unit)0; })"
  | Continue -> "({ continue; (prat_unit)0; })"
  | Return x -> Printf.sprintf "({ return %s; (prat_unit)0; })" (c_expr c_fn x)
  | Let (bindings, body) ->
      let decl (x, e) = Printf.sprintf "%s %s = %s; " (c_ty e.ty) (c_var x) (c_expr c_fn e) in
      Printf.sprintf "({ %s%s; })" (String.concat "" (List.map decl bindings)) (c_expr c_fn body)
  | Do [] -> "((prat_unit)0)"
  | Do es ->
      let es = List.map (c_expr c_fn) es @ if ends_with_decl e then [ "((prat_unit)0)" ] else [] in
      Printf.sprintf "({ %s; })" (String.concat "; " es)
  | VarDecl (x, init) -> Printf.sprintf "%s %s = %s" (c_ty init.ty) (c_var x) (c_expr c_fn init)
  | Set (x, v) -> Printf.sprintf "(%s = %s, (prat_unit)0)" (c_var x) (c_expr c_fn v)
  | Call ("not", [ a ]) -> Printf.sprintf "(!%s)" (c_expr c_fn a)
  | Call ("print", [ a ]) -> Printf.sprintf "prat_rt_print(%s)" (c_expr c_fn a)
  | Call ("println", [ a ]) -> Printf.sprintf "prat_rt_println(%s)" (c_expr c_fn a)
  | Call ("len", [ a ]) -> Printf.sprintf "(%s).len" (c_expr c_fn a)
  | Call ("=", [ a; b ]) when a.ty = TStr ->
      Printf.sprintf "prat_rt_str_eq(%s, %s)" (c_expr c_fn a) (c_expr c_fn b)
  | Call ("!=", [ a; b ]) when a.ty = TStr ->
      Printf.sprintf "(!prat_rt_str_eq(%s, %s))" (c_expr c_fn a) (c_expr c_fn b)
  | Call (op, [ a; b ]) when List.mem_assoc op wrapping ->
      let u = c_uwork a.ty in
      Printf.sprintf "((%s)((%s)%s %s (%s)%s))" (c_ty a.ty) u (c_expr c_fn a)
        (List.assoc op wrapping) u (c_expr c_fn b)
  | Call (op, [ a; b ]) when List.mem_assoc op plain ->
      Printf.sprintf "(%s %s %s)" (c_expr c_fn a) (List.assoc op plain) (c_expr c_fn b)
  | Call (f, args) ->
      Printf.sprintf "%s(%s)" (c_fn f) (String.concat ", " (List.map (c_expr c_fn) args))

let prelude =
  {|#include <stdint.h>
#include <stdbool.h>
#include <stdio.h>
#include <string.h>

typedef uint8_t prat_unit;
typedef struct { const uint8_t *ptr; int64_t len; } prat_str;

static prat_unit prat_rt_print(prat_str s) {
  fwrite(s.ptr, 1, (size_t)s.len, stdout);
  return 0;
}

static prat_unit prat_rt_println(prat_str s) {
  prat_rt_print(s);
  fputc('\n', stdout);
  return 0;
}

static bool prat_rt_str_eq(prat_str a, prat_str b) {
  return a.len == b.len && memcmp(a.ptr, b.ptr, (size_t)a.len) == 0;
}

|}

let c_params = function
  | [] -> "void"
  | ps -> String.concat ", " (List.map (fun (x, t) -> c_ty t ^ " " ^ c_var x) ps)

let program decls =
  let externs =
    List.filter_map (function Extern { name; _ } -> Some name | Defn _ -> None) decls
  in
  List.iter (fun n -> if not (is_c_ident n) then error "extern %s is not a valid C name" n) externs;
  let c_fn f = if List.mem f externs then f else "prat_" ^ escape f in
  let header = function
    | Defn { name; params; ret; _ } | Extern { name; params; ret; _ } ->
        Printf.sprintf "%s %s(%s)" (c_ty ret) (c_fn name) (c_params params)
  in
  let has_main =
    List.exists
      (function Defn { name = "main"; params = []; ret; _ } -> ret = i64 | _ -> false)
      decls
  in
  if not has_main then error "missing (defn main () i64 ...)";
  let b = Buffer.create 1024 in
  Buffer.add_string b prelude;
  List.iter (fun d -> Printf.bprintf b "%s;\n" (header d)) decls;
  List.iter
    (function
      | Defn { body; _ } as d ->
          Printf.bprintf b "\n%s {\n  return %s;\n}\n" (header d) (c_expr c_fn body)
      | Extern _ -> ())
    decls;
  Buffer.add_string b "\nint main(void) {\n  return (int)prat_main();\n}\n";
  Buffer.contents b
