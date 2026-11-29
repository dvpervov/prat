type expr = { desc : desc; ty : Ast.ty }

and desc =
  | Int of int64
  | Bool of bool
  | Float of float
  | Str of string
  | Var of string
  | Call of string * expr list
  | If of expr * expr * expr
  | Let of (string * expr) list * expr
  | Do of expr list
  | As of expr
  | VarDecl of string * expr
  | Set of string * expr
  | SetAt of expr * expr * expr
  | While of expr * expr
  | Break
  | Continue
  | Return of expr
  | For of string * expr * expr * expr
  | ForEach of string * expr * expr
  | SliceLit of expr list
  | Make of expr option
  | MapLit of (expr * expr) list
  | VecLit of expr list
  | ForMap of string * string * expr * expr
  | Temp of int
  | Construct of (string * expr) list
  | Field of expr * string
  | SetField of string * string list * expr
  | Variant of string * (string * expr) list
  | Match of expr * (string option * string list * expr) list
  | Try of expr * string option
  | Null
  | ErrorAs of expr

type decl =
  | Defn of {
      name : string;
      params : (string * Ast.ty) list;
      ret : Ast.ty;
      effects : Ast.effect list option;
      body : expr;
    }
  | Extern of {
      name : string;
      params : (string * Ast.ty) list;
      ret : Ast.ty;
      effects : Ast.effect list option;
    }
  | Struct of { name : string; fields : (string * Ast.ty) list }
  | Enum of { name : string; params : string list; variants : (string * (string * Ast.ty) list) list }
  | Deferror of { ty : string; fn : string }

let children e =
  match e.desc with
  | Int _ | Float _ | Bool _ | Str _ | Var _ | Temp _ | Break | Continue | Null -> []
  | As x | VarDecl (_, x) | Set (_, x) | Return x | Make (Some x) | Field (x, _) | SetField (_, _, x) -> [ x ]
  | Construct fields | Variant (_, fields) -> List.map snd fields
  | Match (e, arms) -> e :: List.map (fun (_, _, body) -> body) arms
  | Try (e, _) | ErrorAs e -> [ e ]
  | Make None -> []
  | If (a, b, c) | SetAt (a, b, c) -> [ a; b; c ]
  | While (c, body) -> [ c; body ]
  | For (_, lo, hi, body) -> [ lo; hi; body ]
  | ForEach (_, xs, body) | ForMap (_, _, xs, body) -> [ xs; body ]
  | MapLit pairs -> List.concat_map (fun (k, v) -> [ k; v ]) pairs
  | VecLit es -> es
  | Let (bindings, body) -> List.map snd bindings @ [ body ]
  | Do es | SliceLit es | Call (_, es) -> es
