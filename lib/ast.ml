type ty = TInt of { signed : bool; bits : int } | TFloat of int | TBool | TUnit | TStr | TNever | TSlice of ty | TBuf | TNamed of string * ty list | TMap of ty * ty | TError | TVec of ty

let i64 = TInt { signed = true; bits = 64 }

type effect = Io | Mut | Label of string

type expr =
  | Int of int64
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
  | SliceLit of ty * expr list
  | Make of ty * expr option
  | MapLit of ty * ty * (expr * expr) list
  | VecLit of ty * expr list
  | Construct of string * (string * expr) list
  | Field of expr * string
  | SetField of expr * string * expr
  | Match of expr * (pattern * expr) list
  | Try of expr
  | ErrorAs of expr * ty

and pattern = PVariant of string * string list | PWild

type decl =
  | Defn of {
      name : string;
      params : (string * ty) list;
      ret : ty;
      effects : effect list option;
      body : expr;
    }
  | Extern of {
      name : string;
      params : (string * ty) list;
      ret : ty;
      effects : effect list option;
    }
  | Struct of { name : string; fields : (string * ty) list }
  | Enum of { name : string; params : string list; variants : (string * (string * ty) list) list }
  | Deferror of { ty : string; fn : string }

exception Error of string

let error fmt = Printf.ksprintf (fun s -> raise (Error s)) fmt
let show = Sexp.to_string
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
  | List [ Sym "slice"; t ] -> TSlice (ty_of_sexp t)
  | List [ Sym "map"; k; v ] -> TMap (ty_of_sexp k, ty_of_sexp v)
  | List [ Sym "vec"; t ] -> TVec (ty_of_sexp t)
  | Sym name when not (is_keyword name) -> TNamed (name, [])
  | List (Sym name :: (_ :: _ as args)) when not (is_keyword name) ->
      TNamed (name, List.map ty_of_sexp args)
  | s -> error "unknown type: %s" (show s)

let param_of_sexp : Sexp.t -> string * ty = function
  | List [ Sym x; t ] -> (x, ty_of_sexp t)
  | s -> error "bad parameter: %s" (show s)

let effect_of_sexp : Sexp.t -> effect = function
  | Sym "io" -> Io
  | Sym "mut" -> Mut
  | Sym l -> Label l
  | s -> error "bad effect: %s" (show s)

let rec expr_of_sexp : Sexp.t -> expr = function
  | Int n -> Int n
  | Float f -> Float f
  | Str s -> Str s
  | Char c -> Char c
  | Sym "true" -> Bool true
  | Sym "false" -> Bool false
  | Sym x when is_keyword x -> error "unexpected keyword %s" x
  | Sym x -> Var x
  | List [ Sym "if"; c; a; b ] -> If (expr_of_sexp c, expr_of_sexp a, expr_of_sexp b)
  | List (Sym "if" :: _) as s -> error "bad if: %s" (show s)
  | List (Sym "let" :: List bindings :: (_ :: _ as body)) ->
      Let (List.map binding_of_sexp bindings, body_of_sexp body)
  | List (Sym "let" :: _) as s -> error "bad let: %s" (show s)
  | List (Sym "do" :: es) -> Do (List.map expr_of_sexp es)
  | List [ Sym "as"; t; e ] -> As (ty_of_sexp t, expr_of_sexp e)
  | List [ Sym "var"; Sym x; e ] -> VarDecl (x, None, expr_of_sexp e)
  | List [ Sym "var"; Sym x; t; e ] -> VarDecl (x, Some (ty_of_sexp t), expr_of_sexp e)
  | List (Sym "var" :: _) as s -> error "bad var: %s" (show s)
  | List [ Sym "set"; Sym x; e ] -> Set (x, expr_of_sexp e)
  | List [ Sym "set"; List [ Sym "at"; xs; i ]; e ] ->
      SetAt (expr_of_sexp xs, expr_of_sexp i, expr_of_sexp e)
  | List [ Sym "set"; List [ Sym "."; e; Sym f ]; v ] when not (is_keyword f) ->
      SetField (expr_of_sexp e, f, expr_of_sexp v)
  | List (Sym "set" :: _) as s -> error "bad set: %s" (show s)
  | List [ Sym "."; e; Sym f ] when not (is_keyword f) -> Field (expr_of_sexp e, f)
  | List (Sym "." :: _) as s -> error "bad field access: %s" (show s)
  | List [ Sym "error-as"; e; t ] -> ErrorAs (expr_of_sexp e, ty_of_sexp t)
  | List (Sym "error-as" :: _) as s -> error "bad error-as: %s" (show s)
  | List [ Sym "?"; (List _ as e) ] -> Try (expr_of_sexp e)
  | List [ Sym "?"; Sym x ] -> Try (Var x)
  | List (Sym "?" :: Sym f :: (_ :: _ as args)) -> Try (Call (f, List.map expr_of_sexp args))
  | List (Sym "?" :: _) as s -> error "bad ?: %s" (show s)
  | List (Sym "match" :: e :: (_ :: _ as arms)) ->
      let pattern = function
        | Sexp.Sym "_" -> PWild
        | Sexp.List (Sym v :: binders) ->
            PVariant
              (v, List.map (function Sexp.Sym b -> b | p -> error "bad pattern binder: %s" (show p)) binders)
        | p -> error "bad pattern: %s" (show p)
      in
      let arm = function
        | Sexp.List (p :: (_ :: _ as body)) -> (pattern p, body_of_sexp body)
        | a -> error "bad match arm: %s" (show a)
      in
      Match (expr_of_sexp e, List.map arm arms)
  | List (Sym "match" :: _) as s -> error "bad match: %s" (show s)
  | List (Sym "while" :: c :: (_ :: _ as body)) -> While (expr_of_sexp c, body_of_sexp body)
  | List (Sym "while" :: _) as s -> error "bad while: %s" (show s)
  | List (Sym "for" :: List [ Sym i; lo; hi ] :: (_ :: _ as body)) ->
      For (i, expr_of_sexp lo, expr_of_sexp hi, body_of_sexp body)
  | List (Sym "for" :: List [ Sym x; xs ] :: (_ :: _ as body)) ->
      ForEach (x, expr_of_sexp xs, body_of_sexp body)
  | List (Sym "when" :: c :: (_ :: _ as body)) -> If (expr_of_sexp c, discarded body, Do [])
  | List (Sym "unless" :: c :: (_ :: _ as body)) -> If (expr_of_sexp c, Do [], discarded body)
  | List (Sym ("when" | "unless" as k) :: _) as s -> error "bad %s: %s" k (show s)
  | List (Sym "cond" :: clauses) as s ->
      let has_else = List.exists (function Sexp.List (Sym "else" :: _) -> true | _ -> false) clauses in
      let rec go = function
        | [] -> Do []
        | [ Sexp.List (Sym "else" :: (_ :: _ as body)) ] -> body_of_sexp body
        | Sexp.List (test :: (_ :: _ as body)) :: rest when test <> Sym "else" ->
            If (expr_of_sexp test, (if has_else then body_of_sexp body else discarded body), go rest)
        | _ -> error "bad cond: %s" (show s)
      in
      go clauses
  | List (Sym "for" :: _) as s -> error "bad for: %s" (show s)
  | List (Sym "slice" :: t :: es) -> SliceLit (ty_of_sexp t, List.map expr_of_sexp es)
  | List (Sym "slice" :: _) as s -> error "bad slice: %s" (show s)
  | List (Sym "vec" :: t :: es) -> VecLit (ty_of_sexp t, List.map expr_of_sexp es)
  | List (Sym "vec" :: _) as s -> error "bad vec literal: %s" (show s)
  | List (Sym "map" :: k :: v :: pairs) as s ->
      let pair = function
        | Sexp.List [ ke; ve ] -> (expr_of_sexp ke, expr_of_sexp ve)
        | _ -> error "bad map literal: %s" (show s)
      in
      MapLit (ty_of_sexp k, ty_of_sexp v, List.map pair pairs)
  | List (Sym "map" :: _) as s -> error "bad map literal: %s" (show s)
  | List [ Sym "make"; t ] -> Make (ty_of_sexp t, None)
  | List [ Sym "make"; t; n ] -> Make (ty_of_sexp t, Some (expr_of_sexp n))
  | List (Sym "make" :: _) as s -> error "bad make: %s" (show s)
  | List [ Sym "break" ] -> Break
  | List (Sym "break" :: _) as s -> error "bad break: %s" (show s)
  | List [ Sym "continue" ] -> Continue
  | List (Sym "continue" :: _) as s -> error "bad continue: %s" (show s)
  | List [ Sym "return" ] -> Return None
  | List [ Sym "return"; e ] -> Return (Some (expr_of_sexp e))
  | List (Sym "return" :: _) as s -> error "bad return: %s" (show s)
  | List (Sym "as" :: _) as s -> error "bad as: %s" (show s)
  | List (Sym f :: args) as s
    when List.exists (function Sexp.Sym k -> is_keyword k | _ -> false) args ->
      let rec pairs = function
        | [] -> []
        | Sexp.Sym k :: e :: rest when is_keyword k ->
            (String.sub k 1 (String.length k - 1), expr_of_sexp e) :: pairs rest
        | _ -> error "bad named construction: %s" (show s)
      in
      Construct (f, pairs args)
  | List (Sym f :: args) -> Call (f, List.map expr_of_sexp args)
  | s -> error "bad expression: %s" (show s)

and body_of_sexp = function [ e ] -> expr_of_sexp e | es -> Do (List.map expr_of_sexp es)

and discarded body = Do (List.map expr_of_sexp body @ [ Do [] ])

and binding_of_sexp : Sexp.t -> string * ty option * expr = function
  | List [ Sym x; e ] -> (x, None, expr_of_sexp e)
  | List [ Sym x; t; e ] -> (x, Some (ty_of_sexp t), expr_of_sexp e)
  | s -> error "bad binding: %s" (show s)

let signature_of_sexp (rest : Sexp.t list) =
  match rest with
  | Sym name :: List params :: ret :: Sym "!" :: Braces effs :: rest ->
      (name, List.map param_of_sexp params, ty_of_sexp ret,
       Some (List.map effect_of_sexp effs), rest)
  | Sym name :: List params :: ret :: rest ->
      (name, List.map param_of_sexp params, ty_of_sexp ret, None, rest)
  | _ -> error "bad signature"

let decl_of_sexp (s : Sexp.t) : decl =
  match s with
  | List (Sym "defn" :: rest) -> (
      match signature_of_sexp rest with
      | name, params, ret, effects, (_ :: _ as body) ->
          Defn { name; params; ret; effects; body = body_of_sexp body }
      | _ -> error "bad defn: %s" (show s))
  | List (Sym "extern" :: rest) -> (
      match signature_of_sexp rest with
      | name, params, ret, effects, [] -> Extern { name; params; ret; effects }
      | _ -> error "bad extern: %s" (show s))
  | List [ Sym "deferror"; Sym ty; Sym fn ] -> Deferror { ty; fn }
  | List (Sym "deferror" :: _) -> error "bad deferror: %s" (show s)
  | List (Sym "defstruct" :: Sym name :: fields) ->
      let field = function
        | Sexp.List [ Sym f; t ] when not (is_keyword f) -> (f, ty_of_sexp t)
        | f -> error "bad field: %s" (show f)
      in
      Struct { name; fields = List.map field fields }
  | List (Sym "defenum" :: head :: variants) ->
      let name, params =
        match head with
        | Sym name -> (name, [])
        | List (Sym name :: (_ :: _ as params)) ->
            (name, List.map (function Sexp.Sym p -> p | p -> error "bad type parameter: %s" (show p)) params)
        | h -> error "bad enum name: %s" (show h)
      in
      let field = function
        | Sexp.List [ Sym f; t ] when not (is_keyword f) -> (f, ty_of_sexp t)
        | f -> error "bad field: %s" (show f)
      in
      let variant = function
        | Sexp.List (Sym v :: fields) -> (v, List.map field fields)
        | v -> error "bad variant: %s" (show v)
      in
      Enum { name; params; variants = List.map variant variants }
  | _ -> error "bad top-level form: %s" (show s)

let of_sexp (forms : Sexp.t list) : decl list = List.map decl_of_sexp forms
