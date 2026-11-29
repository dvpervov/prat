type expr = { desc : desc; ty : Ast.ty }

and desc =
  | Int of int64
  | Bool of bool
  | Str of string
  | Var of string
  | Call of string * expr list
  | If of expr * expr * expr
  | Let of (string * expr) list * expr
  | Do of expr list
  | As of expr
  | VarDecl of string * expr
  | Set of string * expr
  | While of expr * expr
  | Break
  | Continue
  | Return of expr
  | For of string * expr * expr * expr
  | SliceLit of expr list
  | Make of expr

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
