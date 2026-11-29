type ty = TInt of { signed : bool; bits : int } | TFloat of int | TBool | TUnit | TStr | TNever | TSlice of ty | TBuf | TNamed of string * ty list | TMap of ty * ty | TError | TVec of ty | TPtr of ty

let i64 = TInt { signed = true; bits = 64 }

type effect = Io | Label of string

type expr =
  | Int of int64
  | UInt of int64
  | Bool of bool
  | Float of float
  | Char of int
  | Str of string
  | Var of string
  | Call of string * expr list
  | If of expr * expr * expr
  | Let of (string * ty option * expr) list * expr
  | Do of expr list
  | As of ty * expr
  | VarDecl of string * ty option * expr
  | Set of string * expr
  | SetAt of expr * expr * expr
  | While of expr * expr
  | Break
  | Continue
  | Return of expr option
  | For of string * expr * expr * expr
  | ForEach of string * expr * expr
  | ForMap of string * string * expr * expr
  | SliceLit of ty * expr list
  | Make of ty * expr option
  | MapLit of ty * ty * (expr * expr) list
  | VecLit of ty * expr list
  | Construct of string * (string * expr) list
  | Field of expr * string
  | SetField of expr * string * expr
  | Match of expr * (pattern * expr) list
  | Try of expr
  | Null
  | At of Sexp.pos * expr
  | ErrorAs of expr * ty

and pattern = PVariant of string * string list | PWild

type decl =
  | Defn of {
      name : string;
      params : (string * ty) list;
      ret : ty;
      effects : effect list option;
      body : expr;
      pos : Sexp.pos;
    }
  | Extern of {
      name : string;
      params : (string * ty) list;
      ret : ty;
      effects : effect list option;
      pos : Sexp.pos;
    }
  | Struct of { name : string; fields : (string * ty) list; pos : Sexp.pos }
  | Enum of { name : string; params : string list; variants : (string * (string * ty) list) list; pos : Sexp.pos }
  | Deferror of { ty : string; fn : string; pos : Sexp.pos }

exception Error of string

let error fmt = Printf.ksprintf (fun s -> raise (Error s)) fmt
let show = Sexp.to_string

let error_at (s : Sexp.t) fmt =
  let prefix = match s with List (p, _) | Braces (p, _) -> Sexp.prefix p | _ -> "" in
  Printf.ksprintf (fun m -> raise (Error (prefix ^ m))) fmt
let is_keyword s = String.length s > 1 && s.[0] = ':'

let rec ty_of_sexp : Sexp.t -> ty = function
  | Sym ("i8" | "i16" | "i32" | "i64" | "u8" | "u16" | "u32" | "u64" as t) ->
      TInt { signed = t.[0] = 'i'; bits = int_of_string (String.sub t 1 (String.length t - 1)) }
  | Sym "bool" -> TBool
  | Sym "f32" -> TFloat 32
  | Sym "f64" -> TFloat 64
  | Sym "unit" -> TUnit
  | Sym "str" -> TStr
  | Sym "buf" -> TBuf
  | Sym "error" -> TError
  | List (_, [ Sym "slice"; t ]) -> TSlice (ty_of_sexp t)
  | List (_, [ Sym "map"; k; v ]) -> TMap (ty_of_sexp k, ty_of_sexp v)
  | List (_, [ Sym "vec"; t ]) -> TVec (ty_of_sexp t)
  | List (_, [ Sym "ptr"; t ]) -> TPtr (ty_of_sexp t)
  | Sym name when not (is_keyword name) -> TNamed (name, [])
  | List (_, Sym name :: (_ :: _ as args)) when not (is_keyword name) ->
      TNamed (name, List.map ty_of_sexp args)
  | s -> error_at s "unknown type: %s" (show s)

let param_of_sexp : Sexp.t -> string * ty = function
  | List (_, [ Sym x; t ]) -> (x, ty_of_sexp t)
  | s -> error_at s "bad parameter: %s" (show s)

let effect_of_sexp : Sexp.t -> effect = function
  | Sym "io" -> Io
  | Sym l -> Label l
  | s -> error_at s "bad effect: %s" (show s)

let rec expr_of_sexp (s : Sexp.t) : expr =
  match s with List (p, _) -> At (p, expr_form s) | s -> expr_form s

and expr_form : Sexp.t -> expr = function
  | Int n -> Int n
  | UInt n -> UInt n
  | Float f -> Float f
  | Str s -> Str s
  | Char c -> Char c
  | Sym "true" -> Bool true
  | Sym "null" -> Null
  | Sym "false" -> Bool false
  | Sym x when is_keyword x -> error "unexpected keyword %s" x
  | Sym x -> Var x
  | List (_, [ Sym "if"; c; a; b ]) -> If (expr_of_sexp c, expr_of_sexp a, expr_of_sexp b)
  | List (_, Sym "if" :: _) as s -> error_at s "bad if: %s" (show s)
  | List (_, Sym "let" :: List (_, bindings) :: (_ :: _ as body)) ->
      Let (List.map binding_of_sexp bindings, body_of_sexp body)
  | List (_, Sym "let" :: _) as s -> error_at s "bad let: %s" (show s)
  | List (_, [ Sym ("quasiquote" | "unquote" | "unquote-splicing"); _ ]) as s ->
      error_at s "quote syntax is only allowed in meta code: %s" (show s)
  | List (_, Sym "do" :: es) -> Do (List.map expr_of_sexp es)
  | List (_, [ Sym "as"; t; e ]) -> As (ty_of_sexp t, expr_of_sexp e)
  | List (_, [ Sym "var"; Sym x; e ]) -> VarDecl (x, None, expr_of_sexp e)
  | List (_, [ Sym "var"; Sym x; t; e ]) -> VarDecl (x, Some (ty_of_sexp t), expr_of_sexp e)
  | List (_, Sym "var" :: _) as s -> error_at s "bad var: %s" (show s)
  | List (_, [ Sym "set"; Sym x; e ]) -> Set (x, expr_of_sexp e)
  | List (_, [ Sym "set"; List (_, [ Sym "at"; xs; i ]); e ]) ->
      SetAt (expr_of_sexp xs, expr_of_sexp i, expr_of_sexp e)
  | List (_, [ Sym "set"; List (_, [ Sym "."; e; Sym f ]); v ]) when not (is_keyword f) ->
      SetField (expr_of_sexp e, f, expr_of_sexp v)
  | List (_, Sym "set" :: _) as s -> error_at s "bad set: %s" (show s)
  | List (_, [ Sym "."; e; Sym f ]) when not (is_keyword f) -> Field (expr_of_sexp e, f)
  | List (_, Sym "." :: _) as s -> error_at s "bad field access: %s" (show s)
  | List (_, [ Sym "error-as"; e; t ]) -> ErrorAs (expr_of_sexp e, ty_of_sexp t)
  | List (_, Sym "error-as" :: _) as s -> error_at s "bad error-as: %s" (show s)
  | List (_, [ Sym "?"; (List _ as e) ]) -> Try (expr_of_sexp e)
  | List (_, [ Sym "?"; Sym x ]) -> Try (Var x)
  | List (_, Sym "?" :: Sym f :: (_ :: _ as args)) -> Try (Call (f, List.map expr_of_sexp args))
  | List (_, Sym "?" :: _) as s -> error_at s "bad ?: %s" (show s)
  | List (_, Sym "match" :: e :: (_ :: _ as arms)) ->
      let pattern = function
        | Sexp.Sym "_" -> PWild
        | Sexp.List (_, Sym v :: binders) ->
            PVariant
              (v, List.map (function Sexp.Sym b -> b | p -> error_at p "bad pattern binder: %s" (show p)) binders)
        | p -> error_at p "bad pattern: %s" (show p)
      in
      let arm = function
        | Sexp.List (_, p :: (_ :: _ as body)) -> (pattern p, body_of_sexp body)
        | a -> error_at a "bad match arm: %s" (show a)
      in
      Match (expr_of_sexp e, List.map arm arms)
  | List (_, Sym "match" :: _) as s -> error_at s "bad match: %s" (show s)
  | List (_, Sym "while" :: c :: (_ :: _ as body)) -> While (expr_of_sexp c, body_of_sexp body)
  | List (_, Sym "while" :: _) as s -> error_at s "bad while: %s" (show s)
  | List (_, Sym "for" :: List (_, [ List (_, [ Sym k; Sym v ]); m ]) :: (_ :: _ as body)) ->
      ForMap (k, v, expr_of_sexp m, body_of_sexp body)
  | List (_, Sym "for" :: List (_, [ Sym i; lo; hi ]) :: (_ :: _ as body)) ->
      For (i, expr_of_sexp lo, expr_of_sexp hi, body_of_sexp body)
  | List (_, Sym "for" :: List (_, [ Sym x; xs ]) :: (_ :: _ as body)) ->
      ForEach (x, expr_of_sexp xs, body_of_sexp body)
  | List (_, Sym "when" :: c :: (_ :: _ as body)) -> If (expr_of_sexp c, discarded body, Do [])
  | List (_, Sym "unless" :: c :: (_ :: _ as body)) -> If (expr_of_sexp c, Do [], discarded body)
  | List (_, Sym ("when" | "unless" as k) :: _) as s -> error_at s "bad %s: %s" k (show s)
  | List (_, Sym "cond" :: clauses) as s ->
      let has_else = List.exists (function Sexp.List (_, Sym "else" :: _) -> true | _ -> false) clauses in
      let rec go = function
        | [] -> Do []
        | [ Sexp.List (_, Sym "else" :: (_ :: _ as body)) ] -> body_of_sexp body
        | Sexp.List (_, test :: (_ :: _ as body)) :: rest when test <> Sym "else" ->
            If (expr_of_sexp test, (if has_else then body_of_sexp body else discarded body), go rest)
        | _ -> error_at s "bad cond: %s" (show s)
      in
      go clauses
  | List (_, Sym "for" :: _) as s -> error_at s "bad for: %s" (show s)
  | List (_, Sym "slice" :: t :: es) -> SliceLit (ty_of_sexp t, List.map expr_of_sexp es)
  | List (_, Sym "slice" :: _) as s -> error_at s "bad slice: %s" (show s)
  | List (_, Sym "vec" :: t :: es) -> VecLit (ty_of_sexp t, List.map expr_of_sexp es)
  | List (_, Sym "vec" :: _) as s -> error_at s "bad vec literal: %s" (show s)
  | List (_, Sym "map" :: k :: v :: pairs) as s ->
      let pair = function
        | Sexp.List (_, [ ke; ve ]) -> (expr_of_sexp ke, expr_of_sexp ve)
        | _ -> error_at s "bad map literal: %s" (show s)
      in
      MapLit (ty_of_sexp k, ty_of_sexp v, List.map pair pairs)
  | List (_, Sym "map" :: _) as s -> error_at s "bad map literal: %s" (show s)
  | List (_, [ Sym "make"; t ]) -> Make (ty_of_sexp t, None)
  | List (_, [ Sym "make"; t; n ]) -> Make (ty_of_sexp t, Some (expr_of_sexp n))
  | List (_, Sym "make" :: _) as s -> error_at s "bad make: %s" (show s)
  | List (_, [ Sym "break" ]) -> Break
  | List (_, Sym "break" :: _) as s -> error_at s "bad break: %s" (show s)
  | List (_, [ Sym "continue" ]) -> Continue
  | List (_, Sym "continue" :: _) as s -> error_at s "bad continue: %s" (show s)
  | List (_, [ Sym "return" ]) -> Return None
  | List (_, [ Sym "return"; e ]) -> Return (Some (expr_of_sexp e))
  | List (_, Sym "return" :: _) as s -> error_at s "bad return: %s" (show s)
  | List (_, Sym "as" :: _) as s -> error_at s "bad as: %s" (show s)
  | List (_, Sym f :: args) as s
    when List.exists (function Sexp.Sym k -> is_keyword k | _ -> false) args ->
      let rec pairs = function
        | [] -> []
        | Sexp.Sym k :: e :: rest when is_keyword k ->
            (String.sub k 1 (String.length k - 1), expr_of_sexp e) :: pairs rest
        | _ -> error_at s "bad named construction: %s" (show s)
      in
      Construct (f, pairs args)
  | List (_, Sym f :: args) -> Call (f, List.map expr_of_sexp args)
  | s -> error_at s "bad expression: %s" (show s)

and body_of_sexp = function [ e ] -> expr_of_sexp e | es -> Do (List.map expr_of_sexp es)

and discarded body = Do (List.map expr_of_sexp body @ [ Do [] ])

and binding_of_sexp : Sexp.t -> string * ty option * expr = function
  | List (_, [ Sym x; e ]) -> (x, None, expr_of_sexp e)
  | List (_, [ Sym x; t; e ]) -> (x, Some (ty_of_sexp t), expr_of_sexp e)
  | s -> error_at s "bad binding: %s" (show s)

let signature_of_sexp (rest : Sexp.t list) =
  match rest with
  | Sym name :: List (_, params) :: ret :: Sym "!" :: Braces (_, effs) :: rest ->
      (name, List.map param_of_sexp params, ty_of_sexp ret,
       Some (List.map effect_of_sexp effs), rest)
  | Sym name :: List (_, params) :: ret :: rest ->
      (name, List.map param_of_sexp params, ty_of_sexp ret, None, rest)
  | _ -> error "bad signature"

let decl_of_sexp (s : Sexp.t) : decl =
  let pos = match s with List (p, _) | Braces (p, _) -> p | _ -> { Sexp.file = ""; line = 0; col = 0 } in
  match s with
  | List (_, Sym "defn" :: rest) -> (
      match signature_of_sexp rest with
      | name, params, ret, effects, (_ :: _ as body) ->
          Defn { name; params; ret; effects; body = body_of_sexp body; pos }
      | _ -> error_at s "bad defn: %s" (show s))
  | List (_, Sym "extern" :: rest) -> (
      match signature_of_sexp rest with
      | name, params, ret, effects, [] -> Extern { name; params; ret; effects; pos }
      | _ -> error_at s "bad extern: %s" (show s))
  | List (_, [ Sym "deferror"; Sym ty; Sym fn ]) -> Deferror { ty; fn; pos }
  | List (_, Sym "deferror" :: _) -> error_at s "bad deferror: %s" (show s)
  | List (_, Sym "defstruct" :: Sym name :: fields) ->
      let field = function
        | Sexp.List (_, [ Sym f; t ]) when not (is_keyword f) -> (f, ty_of_sexp t)
        | f -> error_at f "bad field: %s" (show f)
      in
      Struct { name; fields = List.map field fields; pos }
  | List (_, Sym "defenum" :: head :: variants) ->
      let name, params =
        match head with
        | Sym name -> (name, [])
        | List (_, Sym name :: (_ :: _ as params)) ->
            (name, List.map (function Sexp.Sym p -> p | p -> error_at p "bad type parameter: %s" (show p)) params)
        | h -> error_at h "bad enum name: %s" (show h)
      in
      let field = function
        | Sexp.List (_, [ Sym f; t ]) when not (is_keyword f) -> (f, ty_of_sexp t)
        | f -> error_at f "bad field: %s" (show f)
      in
      let variant = function
        | Sexp.List (_, Sym v :: fields) -> (v, List.map field fields)
        | v -> error_at v "bad variant: %s" (show v)
      in
      Enum { name; params; variants = List.map variant variants; pos }
  | _ -> error_at s "bad top-level form: %s" (show s)

let of_sexp (forms : Sexp.t list) : decl list = List.map decl_of_sexp forms

let decl_pos = function
  | Defn { pos = p; _ } | Extern { pos = p; _ } | Struct { pos = p; _ } | Enum { pos = p; _ } | Deferror { pos = p; _ } -> p
