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

let c_uwork = function TInt { bits = 64; _ } -> "uint64_t" | _ -> "uint32_t"
let c_var x = "v_" ^ escape x

let c_int n ty =
  let lit = if n = Int64.min_int then "INT64_MIN" else Printf.sprintf "INT64_C(%Ld)" n in
  if ty = i64 then lit else Printf.sprintf "((%s)%s)" (c_ty ty) lit

let wrapping = [ ("+", "+"); ("-", "-"); ("*", "*") ]

let plain =
  [ ("/", "/"); ("%", "%"); ("<", "<"); ("<=", "<="); (">", ">"); (">=", ">=");
    ("=", "=="); ("!=", "!="); ("and", "&&"); ("or", "||") ]

let rec c_expr c_fn e =
  match e.desc with
  | Int n -> c_int n e.ty
  | As x -> Printf.sprintf "((%s)%s)" (c_ty e.ty) (c_expr c_fn x)
  | Bool b -> if b then "true" else "false"
  | Var x -> c_var x
  | If (c, a, b) ->
      Printf.sprintf "(%s ? %s : %s)" (c_expr c_fn c) (c_expr c_fn a) (c_expr c_fn b)
  | Let (bindings, body) ->
      let decl (x, e) = Printf.sprintf "%s %s = %s; " (c_ty e.ty) (c_var x) (c_expr c_fn e) in
      Printf.sprintf "({ %s%s; })" (String.concat "" (List.map decl bindings)) (c_expr c_fn body)
  | Do [] -> "((prat_unit)0)"
  | Do es -> Printf.sprintf "({ %s; })" (String.concat "; " (List.map (c_expr c_fn) es))
  | Call ("not", [ a ]) -> Printf.sprintf "(!%s)" (c_expr c_fn a)
  | Call (op, [ a; b ]) when List.mem_assoc op wrapping ->
      let u = c_uwork a.ty in
      Printf.sprintf "((%s)((%s)%s %s (%s)%s))" (c_ty a.ty) u (c_expr c_fn a)
        (List.assoc op wrapping) u (c_expr c_fn b)
  | Call (op, [ a; b ]) when List.mem_assoc op plain ->
      Printf.sprintf "(%s %s %s)" (c_expr c_fn a) (List.assoc op plain) (c_expr c_fn b)
  | Call (f, args) ->
      Printf.sprintf "%s(%s)" (c_fn f) (String.concat ", " (List.map (c_expr c_fn) args))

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
  Buffer.add_string b
    "#include <stdint.h>\n#include <stdbool.h>\n\ntypedef uint8_t prat_unit;\n\n";
  List.iter (fun d -> Printf.bprintf b "%s;\n" (header d)) decls;
  List.iter
    (function
      | Defn { body; _ } as d ->
          Printf.bprintf b "\n%s {\n  return %s;\n}\n" (header d) (c_expr c_fn body)
      | Extern _ -> ())
    decls;
  Buffer.add_string b "\nint main(void) {\n  return (int)prat_main();\n}\n";
  Buffer.contents b
