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

let mk desc ty = { Tast.desc; ty }

let rec infer sigs env (e : expr) : Tast.expr =
  match e with
  | Int n -> mk (Tast.Int n) TI64
  | Bool b -> mk (Tast.Bool b) TBool
  | Var x -> (
      match List.assoc_opt x env with
      | Some t -> mk (Tast.Var x) t
      | None -> error "unknown variable %s" x)
  | If (c, a, b) ->
      let c = infer sigs env c in
      if c.ty <> TBool then error "if condition has type %s, expected bool" (show_ty c.ty);
      let a = infer sigs env a in
      let b = infer sigs env b in
      if a.ty <> b.ty then error "if branches have types %s and %s" (show_ty a.ty) (show_ty b.ty);
      mk (Tast.If (c, a, b)) a.ty
  | Let (bindings, body) ->
      let bind (env, acc) (x, ann, e) =
        if List.mem_assoc x env then error "%s is already defined" x;
        let e = infer sigs env e in
        (match ann with
        | Some a when a <> e.Tast.ty ->
            error "%s is declared %s, but has type %s" x (show_ty a) (show_ty e.ty)
        | _ -> ());
        ((x, e.ty) :: env, (x, e) :: acc)
      in
      let env, bindings = List.fold_left bind (env, []) bindings in
      let body = infer sigs env body in
      mk (Tast.Let (List.rev bindings, body)) body.ty
  | Do es ->
      let es = List.map (infer sigs env) es in
      let ty = match List.rev es with [] -> TUnit | last :: _ -> last.ty in
      mk (Tast.Do es) ty
  | Call (f, args) ->
      let args = List.map (infer sigs env) args in
      let ts = List.map (fun (a : Tast.expr) -> a.ty) args in
      let ty =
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
              ret
      in
      mk (Tast.Call (f, args)) ty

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

let check_decl sigs : decl -> Tast.decl = function
  | Extern { name; params; ret; effects } ->
      check_unique ("parameter in " ^ name ^ ":") (List.map fst params);
      Tast.Extern { name; params; ret; effects }
  | Defn { name; params; ret; effects; body } ->
      check_unique ("parameter in " ^ name ^ ":") (List.map fst params);
      let body =
        try infer sigs params body
        with Error msg -> error "in %s: %s" name msg
      in
      if body.ty <> ret then
        error "in %s: body has type %s, declared %s" name (show_ty body.ty) (show_ty ret);
      Tast.Defn { name; params; ret; effects; body }

let program decls =
  let names = List.map decl_name decls in
  List.iter (fun n -> if List.mem n builtins then error "cannot redefine built-in %s" n) names;
  check_unique "function" names;
  let sigs = List.map signature decls in
  List.map (check_decl sigs) decls
