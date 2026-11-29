open Ast

exception Error of string

let error fmt = Printf.ksprintf (fun s -> raise (Error s)) fmt

let show_ty = function TI64 -> "i64" | TBool -> "bool" | TUnit -> "unit"
let show_tys ts = "(" ^ String.concat " " (List.map show_ty ts) ^ ")"

let arith = [ "+"; "-"; "*"; "/"; "%" ]
let comparison = [ "<"; "<="; ">"; ">=" ]
let equality = [ "="; "!=" ]
let logic = [ "and"; "or" ]
let builtins = arith @ comparison @ equality @ logic @ [ "not" ]

let builtin f ts =
  match ts with
  | [ TI64; TI64 ] when List.mem f arith -> Some TI64
  | [ TI64; TI64 ] when List.mem f comparison -> Some TBool
  | [ a; b ] when a = b && List.mem f equality -> Some TBool
  | [ TBool; TBool ] when List.mem f logic -> Some TBool
  | [ TBool ] when f = "not" -> Some TBool
  | _ -> None

let rec infer sigs env = function
  | Int _ -> TI64
  | Bool _ -> TBool
  | Var x -> (
      match List.assoc_opt x env with
      | Some t -> t
      | None -> error "unknown variable %s" x)
  | If (c, a, b) ->
      let tc = infer sigs env c in
      if tc <> TBool then error "if condition has type %s, expected bool" (show_ty tc);
      let ta = infer sigs env a and tb = infer sigs env b in
      if ta <> tb then error "if branches have types %s and %s" (show_ty ta) (show_ty tb);
      ta
  | Let (bindings, body) ->
      let bind env (x, ann, e) =
        if List.mem_assoc x env then error "%s is already defined" x;
        let t = infer sigs env e in
        (match ann with
        | Some a when a <> t -> error "%s is declared %s, but has type %s" x (show_ty a) (show_ty t)
        | _ -> ());
        (x, t) :: env
      in
      infer sigs (List.fold_left bind env bindings) body
  | Do es -> List.fold_left (fun _ e -> infer sigs env e) TUnit es
  | Call (f, args) -> (
      let ts = List.map (infer sigs env) args in
      if List.mem f builtins then
        match builtin f ts with
        | Some t -> t
        | None -> error "%s cannot be applied to %s" f (show_tys ts)
      else
        match List.assoc_opt f sigs with
        | None -> error "unknown function %s" f
        | Some (params, ret) ->
            if ts <> params then
              error "%s expects %s, got %s" f (show_tys params) (show_tys ts);
            ret)

let decl_name = function Defn { name; _ } | Extern { name; _ } -> name

let signature = function
  | Defn { name; params; ret; _ } | Extern { name; params; ret; _ } ->
      (name, (List.map snd params, ret))

let check_unique what names =
  let rec go seen = function
    | [] -> ()
    | n :: rest ->
        if List.mem n seen then error "duplicate %s %s" what n;
        go (n :: seen) rest
  in
  go [] names

let check_decl sigs = function
  | Extern { name; params; _ } -> check_unique ("parameter in " ^ name ^ ":") (List.map fst params)
  | Defn { name; params; ret; body; _ } ->
      check_unique ("parameter in " ^ name ^ ":") (List.map fst params);
      let t =
        try infer sigs params body
        with Error msg -> error "in %s: %s" name msg
      in
      if t <> ret then error "in %s: body has type %s, declared %s" name (show_ty t) (show_ty ret)

let program decls =
  let names = List.map decl_name decls in
  List.iter (fun n -> if List.mem n builtins then error "cannot redefine built-in %s" n) names;
  check_unique "function" names;
  let sigs = List.map signature decls in
  List.iter (check_decl sigs) decls
