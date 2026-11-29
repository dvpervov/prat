open Ast

exception Error of string

let pos : Sexp.pos option ref = ref None

let error fmt =
  Printf.ksprintf
    (fun s -> raise (Error ((match !pos with Some p -> Sexp.prefix p | None -> "") ^ s)))
    fmt

type names = (string, unit) Hashtbl.t

type ctx = {
  prefix : string;
  own : names;
  imports : (string * (string * names * names)) list;
  selected : (string, string) Hashtbl.t;
  params : string list;
}

let names list =
  let h = Hashtbl.create 64 in
  List.iter (fun n -> Hashtbl.replace h n ()) list;
  h

let base x = match String.index_opt x '.' with Some i -> String.sub x 0 i | None -> x

let name ctx x =
  match String.index_opt x '/' with
  | Some i when i > 0 && i < String.length x - 1 -> (
      let q = String.sub x 0 i and rest = String.sub x (i + 1) (String.length x - i - 1) in
      match List.assoc_opt q ctx.imports with
      | None -> error "unknown package %s in %s" q x
      | Some (prefix, exported, defined) ->
          if not (Hashtbl.mem defined (base rest)) then error "%s has no definition %s" q (base rest);
          if not (Hashtbl.mem exported (base rest)) then error "%s does not export %s" q (base rest);
          prefix ^ rest)
  | _ -> (
      if List.mem x ctx.params then x
      else if Hashtbl.mem ctx.own (base x) then ctx.prefix ^ x
      else match Hashtbl.find_opt ctx.selected (base x) with Some prefix -> prefix ^ x | None -> x)

let binder ctx x =
  if String.contains x '/' then error "name %s cannot contain '/'" x;
  if ctx.prefix <> "" && Hashtbl.mem ctx.own x then error "%s is already defined as a function" x;
  if Hashtbl.mem ctx.selected x then error "%s is already defined as an import" x

let rec ty ctx = function
  | TNamed (n, args) -> TNamed (name ctx n, List.map (ty ctx) args)
  | TSlice t -> TSlice (ty ctx t)
  | TMap (k, v) -> TMap (ty ctx k, ty ctx v)
  | TVec t -> TVec (ty ctx t)
  | TPtr t -> TPtr (ty ctx t)
  | t -> t

let rec expr ctx e =
  let ex = expr ctx and t = ty ctx in
  match e with
  | Int _ | UInt _ | Float _ | Char _ | Bool _ | Str _ | Break | Continue | Null -> e
  | Var x -> Var (name ctx x)
  | Call (f, args) -> Call (name ctx f, List.map ex args)
  | If (a, b, c) -> If (ex a, ex b, ex c)
  | Let (bindings, body) ->
      let bind (x, ann, e) =
        binder ctx x;
        (x, Option.map t ann, ex e)
      in
      Let (List.map bind bindings, ex body)
  | Do es -> Do (List.map ex es)
  | As (ty', e) -> As (t ty', ex e)
  | VarDecl (x, ann, e) ->
      binder ctx x;
      VarDecl (x, Option.map t ann, ex e)
  | Set (x, e) -> Set (x, ex e)
  | SetAt (a, b, c) -> SetAt (ex a, ex b, ex c)
  | While (c, body) -> While (ex c, ex body)
  | Return e -> Return (Option.map ex e)
  | For (i, lo, hi, body) ->
      binder ctx i;
      For (i, ex lo, ex hi, ex body)
  | ForEach (x, xs, body) ->
      binder ctx x;
      ForEach (x, ex xs, ex body)
  | ForMap (k, v, m, body) ->
      binder ctx k;
      binder ctx v;
      ForMap (k, v, ex m, ex body)
  | SliceLit (ty', es) -> SliceLit (t ty', List.map ex es)
  | Make (ty', n) -> Make (t ty', Option.map ex n)
  | MapLit (k, v, pairs) -> MapLit (t k, t v, List.map (fun (a, b) -> (ex a, ex b)) pairs)
  | VecLit (ty', es) -> VecLit (t ty', List.map ex es)
  | Construct (s, fields) -> Construct (name ctx s, List.map (fun (f, e) -> (f, ex e)) fields)
  | Field (e, f) -> Field (ex e, f)
  | SetField (place, f, v) -> SetField (ex place, f, ex v)
  | Try e -> Try (ex e)
  | At (p, e) ->
      let saved = !pos in
      pos := Some p;
      let e = ex e in
      pos := saved;
      At (p, e)
  | ErrorAs (e, ty') -> ErrorAs (ex e, t ty')
  | Match (e, arms) ->
      let arm (p, body) =
        (match p with
        | PVariant (_, binders) -> List.iter (fun x -> if x <> "_" then binder ctx x) binders
        | PWild -> ());
        (p, ex body)
      in
      Match (ex e, List.map arm arms)

let definition_name n =
  if String.contains n '/' then error "name %s cannot contain '/'" n;
  n

let decl ctx d =
  pos := Some (decl_pos d);
  match d with
  | Defn { name; params; ret; effects; body; pos } ->
      List.iter (fun (x, _) -> binder ctx x) params;
      Defn
        {
          name = ctx.prefix ^ definition_name name;
          params = List.map (fun (x, t) -> (x, ty ctx t)) params;
          ret = ty ctx ret;
          effects;
          body = expr ctx body;
          pos;
        }
  | Extern { name; params; ret; effects; pos } ->
      Extern
        {
          name = ctx.prefix ^ definition_name name;
          params = List.map (fun (x, t) -> (x, ty ctx t)) params;
          ret = ty ctx ret;
          effects;
          pos;
        }
  | Struct { name; fields; pos } ->
      Struct
        { name = ctx.prefix ^ definition_name name; fields = List.map (fun (f, t) -> (f, ty ctx t)) fields; pos }
  | Deferror { ty; fn; pos } -> Deferror { ty = name ctx ty; fn = name ctx fn; pos }
  | Enum { name; params; variants; pos } ->
      let ctx = { ctx with params } in
      Enum
        {
          name = ctx.prefix ^ definition_name name;
          params;
          variants = List.map (fun (v, fs) -> (v, List.map (fun (f, t) -> (f, ty ctx t)) fs)) variants;
          pos;
        }
