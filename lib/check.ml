open Ast

exception Error of string

let error fmt = Printf.ksprintf (fun s -> raise (Error s)) fmt

let rec show_ty = function
  | TInt { signed; bits } -> (if signed then "i" else "u") ^ string_of_int bits
  | TFloat bits -> "f" ^ string_of_int bits
  | TBool -> "bool"
  | TUnit -> "unit"
  | TStr -> "str"
  | TNever -> "never"
  | TSlice t -> "(slice " ^ show_ty t ^ ")"
  | TBuf -> "buf"
  | TError -> "error"
  | TMap (k, v) -> "(map " ^ show_ty k ^ " " ^ show_ty v ^ ")"
  | TVec t -> "(vec " ^ show_ty t ^ ")"
  | TNamed (n, []) -> n
  | TNamed (n, args) -> "(" ^ n ^ " " ^ String.concat " " (List.map show_ty args) ^ ")"

let show_tys ts = "(" ^ String.concat " " (List.map show_ty ts) ^ ")"

let arith = [ "+"; "-"; "*"; "/"; "%" ]
let comparison = [ "<"; "<="; ">"; ">=" ]
let equality = [ "="; "!=" ]
let logic = [ "and"; "or" ]
let builtins = arith @ comparison @ equality @ logic @ [ "not"; "std/io/print"; "std/io/println"; "len"; "at"; "str"; "std/str/concat"; "std/str/append"; "std/map/get"; "std/map/put"; "std/map/del"; "std/str/sub"; "std/str/append-rune"; "std/str/parse-f64"; "std/str/parse-i64"; "error"; "std/error/msg"; "std/error/cause"; "std/vec/push"; "std/vec/pop"; "std/vec/to-slice" ]

let is_int = function TInt _ -> true | _ -> false

let display f = if String.starts_with ~prefix:"std/" f then String.sub f 4 (String.length f - 4) else f
let is_num = function TInt _ | TFloat _ -> true | _ -> false

let comparable = function TInt _ | TFloat _ | TBool | TStr | TUnit -> true | _ -> false

let builtin f ts =
  match ts with
  | [ a; b ] when is_num a && a = b && List.mem f arith && (f <> "%" || is_int a) -> Some a
  | [ a; b ] when is_num a && a = b && List.mem f comparison -> Some TBool
  | [ a; b ] when a = b && comparable a && List.mem f equality -> Some TBool
  | [ TBool; TBool ] when List.mem f logic -> Some TBool
  | [ TBool ] when f = "not" -> Some TBool
  | [ TStr ] when f = "std/io/print" || f = "std/io/println" -> Some TUnit
  | [ (TStr | TSlice _ | TBuf | TMap _ | TVec _) ] when f = "len" -> Some i64
  | [ TVec t ] when f = "std/vec/pop" -> Some (TNamed ("option", [ t ]))
  | [ TVec t ] when f = "std/vec/to-slice" -> Some (TSlice t)
  | [ TBuf; TStr ] when f = "std/str/append" -> Some TUnit
  | [ (TSlice t | TVec t); TInt _ ] when f = "at" -> Some t
  | [ TStr; TInt _ ] when f = "at" -> Some (TInt { signed = false; bits = 8 })
  | [ (TInt _ | TFloat _ | TBool | TStr | TBuf) ] when f = "str" -> Some TStr
  | [ TStr ] when f = "std/str/parse-f64" -> Some (TNamed ("option", [ TFloat 64 ]))
  | [ TStr ] when f = "std/str/parse-i64" -> Some (TNamed ("option", [ i64 ]))
  | [ TStr ] when f = "error" -> Some TError
  | [ TStr; TError ] when f = "error" -> Some TError
  | [ TError ] when f = "std/error/msg" -> Some TStr
  | [ TError ] when f = "std/error/cause" -> Some (TNamed ("option", [ TError ]))
  | ts when f = "std/str/concat" && List.for_all (( = ) TStr) ts -> Some TStr
  | _ -> None

let mk desc ty = { Tast.desc; ty }

let fits n = function
  | TInt { signed = true; bits = 64 } -> true
  | TInt { signed = false; bits = 64 } -> Int64.compare n 0L >= 0
  | TInt { signed = true; bits } ->
      let hi = Int64.shift_left 1L (bits - 1) in
      Int64.compare n (Int64.neg hi) >= 0 && Int64.compare n hi < 0
  | TInt { signed = false; bits } ->
      Int64.compare n 0L >= 0 && Int64.compare n (Int64.shift_left 1L bits) < 0
  | _ -> false

let conforms actual expected = actual = expected || actual = TNever
let loop_depth = ref 0
let current_pos : Sexp.pos option ref = ref None

let at p f =
  let saved = !current_pos in
  current_pos := Some p;
  let r = f () in
  current_pos := saved;
  r
let current_ret = ref TUnit
let structs : (string * (string * ty) list) list ref = ref []
let enums : (string * (string list * (string * (string * ty) list) list)) list ref = ref []
let deferrors : (string * string) list ref = ref []
let abstract : string list ref = ref []
let hidden : string list ref = ref []
let current_pkg = ref ""

let owner n = match String.rindex_opt n '/' with Some i -> String.sub n 0 (i + 1) | None -> ""

let reveal t what =
  match t with
  | TNamed (n, _) when List.mem n !abstract && owner n <> !current_pkg ->
      error "%s is abstract here: cannot %s" n what
  | _ -> ()

let rec check_ty ?(params = []) = function
  | TSlice t | TVec t -> check_ty ~params t
  | TMap (k, v) ->
      (match k with
      | TInt _ | TBool | TStr -> ()
      | TNamed (p, []) when List.mem p params -> ()
      | k -> error "map keys must be integers, bool or str, got %s" (show_ty k));
      check_ty ~params k;
      check_ty ~params v
  | TNamed (p, []) when List.mem p params -> ()
  | TNamed (n, args) -> (
      List.iter (check_ty ~params) args;
      match (List.assoc_opt n !structs, List.assoc_opt n !enums) with
      | Some _, _ -> if args <> [] then error "%s takes no type arguments" n
      | _, Some (ps, _) ->
          if List.length ps <> List.length args then
            error "%s expects %d type arguments, got %d" n (List.length ps) (List.length args)
      | None, None -> error "unknown type: %s" n)
  | _ -> ()

let rec subst params args = function
  | TNamed (p, []) when List.mem p params -> List.assoc p (List.combine params args)
  | TNamed (n, ts) -> TNamed (n, List.map (subst params args) ts)
  | TSlice t -> TSlice (subst params args t)
  | TMap (k, v) -> TMap (subst params args k, subst params args v)
  | TVec t -> TVec (subst params args t)
  | t -> t

let rec unify params pattern actual binds =
  match (pattern, actual) with
  | _, TNever -> binds
  | TNamed (p, []), t when List.mem p params ->
      if List.mem_assoc p binds then binds else (p, t) :: binds
  | TSlice a, TSlice b | TVec a, TVec b -> unify params a b binds
  | TNamed (n, ps), TNamed (m, ts) when n = m && List.length ps = List.length ts ->
      List.fold_left2 (fun binds p t -> unify params p t binds) binds ps ts
  | _ -> binds

let rec by_value seen t =
  match t with
  | TNamed (n, args) when List.mem_assoc n !structs || List.mem_assoc n !enums ->
      if List.mem t seen then error "type %s contains itself" (show_ty t);
      if List.length seen > 64 then error "type %s is nested too deeply" (show_ty t);
      let fields =
        match List.assoc_opt n !structs with
        | Some fields -> List.map snd fields
        | None ->
            let params, variants = List.assoc n !enums in
            if List.length params <> List.length args then []
            else List.concat_map (fun (_, fs) -> List.map (fun (_, ft) -> subst params args ft) fs) variants
      in
      List.iter (by_value (t :: seen)) fields
  | _ -> ()

let split_variant name =
  match String.index_opt name '.' with
  | Some i when i > 0 && i < String.length name - 1 ->
      Some (String.sub name 0 i, String.sub name (i + 1) (String.length name - i - 1))
  | _ -> None

let enum_def en =
  match List.assoc_opt en !enums with Some def -> def | None -> error "unknown enum %s" en

let enum_variants_at en args =
  let params, variants = enum_def en in
  List.map (fun (v, fs) -> (v, List.map (fun (f, t) -> (f, subst params args t)) fs)) variants

let struct_fields = function
  | TNamed (n, []) when List.mem_assoc n !structs -> List.assoc n !structs
  | t -> error "%s is not a struct" (show_ty t)

let field_ty t f =
  match List.assoc_opt f (struct_fields t) with
  | Some ft -> ft
  | None -> error "%s has no field %s" (show_ty t) f

let local_name sigs env x =
  if is_keyword x then error "keyword %s cannot be a name" x;
  if List.mem_assoc x env then error "%s is already defined" x;
  if List.mem_assoc x sigs then error "%s is already defined as a function" x;
  if List.mem_assoc x !structs then error "%s is already defined as a struct" x;
  if List.mem_assoc x !enums then error "%s is already defined as an enum" x;
  if String.contains x '.' then error "name %s cannot contain '.'" x;
  if List.mem x builtins then error "%s is a built-in" x

let rec infer sigs env (e : expr) : Tast.expr =
  match e with
  | At (p, e) -> at p (fun () -> infer sigs env e)
  | While (c, body) ->
      let c = infer sigs env c in
      if c.ty <> TBool then error "while condition has type %s, expected bool" (show_ty c.ty);
      incr loop_depth;
      let body = Fun.protect ~finally:(fun () -> decr loop_depth) (fun () -> infer sigs env body) in
      mk (Tast.While (c, body)) TUnit
  | ForMap (k, v, m, body) ->
      local_name sigs env k;
      local_name sigs env v;
      if k = v then error "%s is already defined" v;
      let m = infer sigs env m in
      let kt, vt =
        match m.ty with
        | TMap (kt, vt) -> (kt, vt)
        | t -> error "cannot iterate over %s as a map" (show_ty t)
      in
      incr loop_depth;
      let body =
        Fun.protect
          ~finally:(fun () -> decr loop_depth)
          (fun () -> infer sigs ((v, (vt, false)) :: (k, (kt, false)) :: env) body)
      in
      mk (Tast.ForMap (k, v, m, body)) TUnit
  | For (i, lo, hi, body) ->
      local_name sigs env i;
      let (lo : Tast.expr), (hi : Tast.expr) = pair sigs env lo hi in
      if not (is_int lo.ty && lo.ty = hi.ty) then
        error "for bounds must be integers of the same type, got %s and %s" (show_ty lo.ty)
          (show_ty hi.ty);
      incr loop_depth;
      let body =
        Fun.protect
          ~finally:(fun () -> decr loop_depth)
          (fun () -> infer sigs ((i, (lo.ty, false)) :: env) body)
      in
      mk (Tast.For (i, lo, hi, body)) TUnit
  | ForEach (x, xs, body) ->
      local_name sigs env x;
      let xs = infer sigs env xs in
      let t =
        match xs.ty with
        | TSlice t | TVec t -> t
        | TStr -> TInt { signed = true; bits = 32 }
        | t -> error "cannot iterate over %s" (show_ty t)
      in
      incr loop_depth;
      let body =
        Fun.protect
          ~finally:(fun () -> decr loop_depth)
          (fun () -> infer sigs ((x, (t, false)) :: env) body)
      in
      mk (Tast.ForEach (x, xs, body)) TUnit
  | SliceLit (t, es) ->
      check_ty t;
      let es =
        List.map
          (fun e ->
            let e = check sigs env e t in
            if not (conforms e.ty t) then
              error "slice element has type %s, expected %s" (show_ty e.ty) (show_ty t);
            e)
          es
      in
      mk (Tast.SliceLit es) (TSlice t)
  | Make ((TSlice _ as t), Some n) ->
      check_ty t;
      let n = check sigs env n i64 in
      if not (conforms n.ty i64) then error "make length has type %s, expected i64" (show_ty n.ty);
      mk (Tast.Make (Some n)) t
  | Make ((TSlice _ as t), None) -> error "make %s needs a length" (show_ty t)
  | Make (TBuf, None) -> mk (Tast.Make None) TBuf
  | Make (TBuf, Some _) -> error "make buf takes no length"
  | Make ((TVec _ as t), None) ->
      check_ty t;
      mk (Tast.Make None) t
  | Make ((TVec _ as t), Some _) -> error "make %s takes no length" (show_ty t)
  | VecLit (t, es) ->
      check_ty t;
      let es =
        List.map
          (fun e ->
            let e = check sigs env e t in
            if not (conforms e.ty t) then
              error "vec element has type %s, expected %s" (show_ty e.ty) (show_ty t);
            e)
          es
      in
      mk (Tast.VecLit es) (TVec t)
  | Call ("std/vec/push", [ v; x ]) -> (
      let v = infer sigs env v in
      match v.ty with
      | TVec t ->
          let x = check sigs env x t in
          if not (conforms x.ty t) then error "vec/push cannot be applied to %s" (show_tys [ v.ty; x.ty ]);
          call "std/vec/push" [ v; x ] TUnit
      | _ ->
          let x = infer sigs env x in
          error "vec/push cannot be applied to %s" (show_tys [ v.ty; x.ty ]))
  | Make ((TMap _ as t), None) ->
      check_ty t;
      mk (Tast.Make None) t
  | Make ((TMap _ as t), Some _) -> error "make %s takes no length" (show_ty t)
  | MapLit (kt, vt, pairs) ->
      let t = TMap (kt, vt) in
      check_ty t;
      let typed want what e =
        let e = check sigs env e want in
        if not (conforms e.ty want) then
          error "map %s has type %s, expected %s" what (show_ty e.ty) (show_ty want);
        e
      in
      mk (Tast.MapLit (List.map (fun (k, v) -> (typed kt "key" k, typed vt "value" v)) pairs)) t
  | Call (("std/map/get" | "std/map/put" | "std/map/del") as f, m :: rest) -> (
      let m = infer sigs env m in
      match (m.ty, f, rest) with
      | TMap (kt, vt), ("std/map/get" | "std/map/del"), [ k ] ->
          let k = check sigs env k kt in
          if not (conforms k.ty kt) then error "%s cannot be applied to %s" (display f) (show_tys [ m.ty; k.ty ]);
          call f [ m; k ] (if f = "std/map/get" then TNamed ("option", [ vt ]) else TUnit)
      | TMap (kt, vt), "std/map/put", [ k; v ] ->
          let k = check sigs env k kt in
          let v = check sigs env v vt in
          if not (conforms k.ty kt && conforms v.ty vt) then
            error "map/put cannot be applied to %s" (show_tys [ m.ty; k.ty; v.ty ]);
          call f [ m; k; v ] TUnit
      | _ ->
          let rest = List.map (infer sigs env) rest in
          error "%s cannot be applied to %s" (display f) (show_tys (m.ty :: List.map (fun (a : Tast.expr) -> a.ty) rest)))
  | Make (t, _) -> error "cannot make %s" (show_ty t)
  | Call ("std/str/sub", [ s; lo; hi ]) ->
      let s = infer sigs env s in
      let lo = check sigs env lo i64 in
      let hi = check sigs env hi i64 in
      if not (s.ty = TStr && conforms lo.ty i64 && conforms hi.ty i64) then
        error "str/sub cannot be applied to %s" (show_tys [ s.ty; lo.ty; hi.ty ]);
      call "std/str/sub" [ s; lo; hi ] TStr
  | Call ("std/str/append-rune", [ b; c ]) ->
      let rune = TInt { signed = true; bits = 32 } in
      let b = infer sigs env b in
      let c = check sigs env c rune in
      if not (b.ty = TBuf && conforms c.ty rune) then
        error "str/append-rune cannot be applied to %s" (show_tys [ b.ty; c.ty ]);
      call "std/str/append-rune" [ b; c ] TUnit
  | Call ("at", [ xs; i ]) ->
      let xs = infer sigs env xs in
      let i = check sigs env i i64 in
      call "at" [ xs; i ] (builtin_ty "at" [ xs.ty; i.ty ])
  | Break ->
      if !loop_depth = 0 then error "break outside of a loop";
      mk Tast.Break TNever
  | Continue ->
      if !loop_depth = 0 then error "continue outside of a loop";
      mk Tast.Continue TNever
  | Return None ->
      if !current_ret <> TUnit then
        error "return without a value in a function returning %s" (show_ty !current_ret);
      mk (Tast.Return (mk (Tast.Do []) TUnit)) TNever
  | Return (Some e) ->
      let e = check sigs env e !current_ret in
      if not (conforms e.ty !current_ret) then
        error "return value has type %s, expected %s" (show_ty e.ty) (show_ty !current_ret);
      mk (Tast.Return e) TNever
  | Int n -> mk (Tast.Int n) i64
  | Char c -> mk (Tast.Int (Int64.of_int c)) (TInt { signed = true; bits = 32 })
  | UInt n -> mk (Tast.Int n) (TInt { signed = false; bits = 64 })
  | Float f -> mk (Tast.Float f) (TFloat 64)
  | Bool b -> mk (Tast.Bool b) TBool
  | Str s -> mk (Tast.Str s) TStr
  | Var x when split_variant x <> None -> construct sigs env x [] None
  | Var x -> (
      match List.assoc_opt x env with
      | Some (t, _) -> mk (Tast.Var x) t
      | None -> error "unknown variable %s" x)
  | VarDecl _ -> error "var must appear directly inside do"
  | SetAt (xs, i, v) ->
      let xs = infer sigs env xs in
      let i = check sigs env i i64 in
      if xs.ty = TStr then error "cannot write to a str: strings are immutable";
      let t = builtin_ty "at" [ xs.ty; i.ty ] in
      let v = check sigs env v t in
      if not (conforms v.ty t) then
        error "slice element has type %s, but is set to %s" (show_ty t) (show_ty v.ty);
      mk (Tast.SetAt (xs, i, v)) TUnit
  | Set (x, e) -> (
      match List.assoc_opt x env with
      | None -> error "unknown variable %s" x
      | Some (_, false) -> error "cannot set %s: it is not a var" x
      | Some (t, true) ->
          let e = check sigs env e t in
          if not (conforms e.ty t) then error "%s has type %s, but is set to %s" x (show_ty t) (show_ty e.ty);
          mk (Tast.Set (x, e)) TUnit)
  | If (c, a, b) ->
      let a, b = pair sigs env a b in
      if_ sigs env c a b
  | Let (bindings, body) ->
      let env, bindings = bind_all sigs env bindings in
      let body = infer sigs env body in
      mk (Tast.Let (bindings, body)) body.ty
  | Do es -> do_block sigs env es None
  | As (t, e) ->
      let e = infer sigs env e in
      if not (is_num e.ty && is_num t) then
        error "cannot convert %s to %s" (show_ty e.ty) (show_ty t);
      mk (Tast.As e) t
  | Call (f, [ a; b ]) when List.mem f builtins ->
      let (a : Tast.expr), (b : Tast.expr) = pair sigs env a b in
      call f [ a; b ] (builtin_ty f [ a.ty; b.ty ])
  | Call (f, args) when List.mem f builtins ->
      let args = List.map (infer sigs env) args in
      call f args (builtin_ty f (List.map (fun (a : Tast.expr) -> a.ty) args))
  | Construct (s, fields) -> named sigs env s fields None
  | Call (f, args) when match split_variant f with Some (x, _) -> List.mem_assoc x env | None -> false ->
      let x, m = Option.get (split_variant f) in
      let t = fst (List.assoc x env) in
      let home =
        match t with
        | TStr | TBuf -> "std/str/"
        | TMap _ -> "std/map/"
        | TVec _ -> "std/vec/"
        | TError -> "std/error/"
        | TNamed (n, _) when not (List.mem n [ "option"; "result" ]) -> owner n
        | t -> error "%s has no methods" (show_ty t)
      in
      let fn = home ^ m in
      if List.mem fn builtins then infer sigs env (Call (fn, Var x :: args))
      else (
        match List.assoc_opt fn sigs with
        | Some (first :: _, _) when first = t ->
            if List.mem fn !hidden && owner fn <> !current_pkg then
              error "%s does not export %s" (String.sub home 0 (max 0 (String.length home - 1))) m;
            infer sigs env (Call (fn, Var x :: args))
        | Some _ -> error "%s is not a method of %s: its first parameter has another type" m (show_ty t)
        | None -> error "%s has no method %s" (show_ty t) m)
  | Call (f, args) when List.mem_assoc f !structs || split_variant f <> None ->
      positional sigs env f args None
  | Match (e, arms) -> match_ sigs env e arms None
  | Try e ->
      let e =
        match e with
        | Var f when (not (List.mem_assoc f env)) && List.mem_assoc f sigs -> infer sigs env (Call (f, []))
        | e -> infer sigs env e
      in
      let ret = !current_ret in
      let value, convert =
        match (e.ty, ret) with
        | TNamed ("result", [ t; err ]), TNamed ("result", [ _; err' ]) when err = err' -> (t, None)
        | TNamed ("result", [ t; TNamed (n, []) ]), TNamed ("result", [ _; TError ])
          when List.mem_assoc n !deferrors ->
            (t, Some (List.assoc n !deferrors))
        | TNamed ("result", [ _; err ]), TNamed ("result", [ _; TError ]) ->
            error "%s cannot be converted to error: declare (deferror %s ...)" (show_ty err) (show_ty err)
        | TNamed ("option", [ t ]), TNamed ("option", [ _ ]) -> (t, None)
        | (TNamed ("result", [ _; _ ]) | TNamed ("option", [ _ ])), _ ->
            error "? on %s needs the function to return a matching result or option, but it returns %s"
              (show_ty e.ty) (show_ty ret)
        | t, _ -> error "? needs a result or option, got %s" (show_ty t)
      in
      mk (Tast.Try (e, convert)) value
  | ErrorAs (e, t) ->
      let e = infer sigs env e in
      if e.ty <> TError then error "error-as needs an error, got %s" (show_ty e.ty);
      (match t with
      | TNamed (n, []) when List.mem_assoc n !deferrors -> ()
      | t -> error "error-as: %s has no deferror declaration" (show_ty t));
      mk (Tast.ErrorAs e) (TNamed ("option", [ t ]))
  | Field (e, f) ->
      let e = infer sigs env e in
      reveal e.ty "access its fields";
      mk (Tast.Field (e, f)) (field_ty e.ty f)
  | SetField (place, f, v) ->
      let rec root = function
        | At (_, e) -> root e
        | Var x -> (x, [])
        | Field (e, g) ->
            let x, path = root e in
            (x, path @ [ g ])
        | _ -> error "only fields of a var can be set"
      in
      let x, path = root place in
      let path = path @ [ f ] in
      let t =
        match List.assoc_opt x env with
        | None -> error "unknown variable %s" x
        | Some (_, false) -> error "cannot set a field of %s: it is not a var" x
        | Some (t, true) ->
            List.fold_left
              (fun t f ->
                reveal t "set its fields";
                field_ty t f)
              t path
      in
      let v = check sigs env v t in
      if not (conforms v.ty t) then
        error "field %s has type %s, but is set to %s" f (show_ty t) (show_ty v.ty);
      mk (Tast.SetField (x, path, v)) TUnit
  | Call (f, args) -> (
      match List.assoc_opt f sigs with
      | None -> error "unknown function %s" f
      | Some (params, ret) ->
          let args =
            if List.length args = List.length params then List.map2 (check sigs env) args params
            else List.map (infer sigs env) args
          in
          let ts = List.map (fun (a : Tast.expr) -> a.ty) args in
          if not (List.length ts = List.length params && List.for_all2 conforms ts params) then
            error "%s expects %s, got %s" f (show_tys params) (show_tys ts);
          call f args ret)

and check sigs env (e : expr) (expected : ty) : Tast.expr =
  match e with
  | At (p, e) -> at p (fun () -> check sigs env e expected)
  | UInt n when (match expected with TFloat _ -> true | _ -> false) ->
      mk (Tast.Float (Int64.to_float n +. 18446744073709551616.0)) expected
  | UInt n when is_int expected ->
      if expected <> TInt { signed = false; bits = 64 } then
        error "%Lu does not fit %s" n (show_ty expected);
      mk (Tast.Int n) expected
  | Char c when is_int expected ->
      (match expected with
      | TInt { bits = 8; _ } when c >= 128 ->
          error "%s is not ASCII: it does not fit %s" (Sexp.to_string (Char c)) (show_ty expected)
      | _ -> ());
      check sigs env (Int (Int64.of_int c)) expected
  | Int n when (match expected with TFloat _ -> true | _ -> false) ->
      mk (Tast.Float (Int64.to_float n)) expected
  | Float f when (match expected with TFloat _ -> true | _ -> false) -> mk (Tast.Float f) expected
  | Int n when is_int expected ->
      if not (fits n expected) then error "%Ld does not fit %s" n (show_ty expected);
      mk (Tast.Int n) expected
  | Call (f, [ a; b ]) when List.mem f arith && is_num expected && (f <> "%" || is_int expected) ->
      let a = check sigs env a expected and b = check sigs env b expected in
      call f [ a; b ] (builtin_ty f [ a.ty; b.ty ])
  | If (c, a, b) -> if_ sigs env c (check sigs env a expected) (check sigs env b expected)
  | Let (bindings, body) ->
      let env, bindings = bind_all sigs env bindings in
      let body = check sigs env body expected in
      mk (Tast.Let (bindings, body)) body.ty
  | Do es -> do_block sigs env es (Some expected)
  | Match (e, arms) -> match_ sigs env e arms (Some expected)
  | Var x when split_variant x <> None -> construct sigs env x [] (Some expected)
  | Construct (s, fields) -> named sigs env s fields (Some expected)
  | Call (f, args) when match split_variant f with Some (x, _) -> not (List.mem_assoc x env) | None -> false ->
      positional sigs env f args (Some expected)
  | _ -> infer sigs env e

and if_ sigs env c (a : Tast.expr) (b : Tast.expr) =
  let c = infer sigs env c in
  if c.ty <> TBool then error "if condition has type %s, expected bool" (show_ty c.ty);
  if not (conforms a.ty b.ty || conforms b.ty a.ty) then
    error "if branches have types %s and %s" (show_ty a.ty) (show_ty b.ty);
  mk (Tast.If (c, a, b)) (if a.ty = TNever then b.ty else a.ty)

and ctor_fields name =
  match split_variant name with
  | Some (en, v) -> (
      match List.assoc_opt v (snd (enum_def en)) with
      | Some fields -> fields
      | None -> error "%s has no variant %s" en v)
  | None -> (
      match List.assoc_opt name !structs with
      | Some fields -> fields
      | None -> error "unknown type: %s" name)

and named sigs env s fields expected =
  let decl_fields = ctor_fields s in
  List.iter (fun (f, _) -> if not (List.mem_assoc f decl_fields) then error "%s has no field %s" s f) fields;
  check_unique ("field in " ^ s ^ ":") (List.map fst fields);
  List.iter
    (fun (f, _) -> if not (List.mem_assoc f fields) then error "missing field %s in %s" f s)
    decl_fields;
  construct sigs env s fields expected

and positional sigs env f args expected =
  let decl_fields = ctor_fields f in
  if List.length args <> List.length decl_fields then
    error "%s has %d fields, got %d arguments" f (List.length decl_fields) (List.length args);
  construct sigs env f (List.map2 (fun (name, _) a -> (name, a)) decl_fields args) expected

and construct sigs env name fields expected =
  let raw = ctor_fields name in
  if fields = [] && raw <> [] then error "%s needs %d fields" name (List.length raw);
  let checked decl_fields =
    List.map
      (fun (f, e) ->
        let ft = List.assoc f decl_fields in
        let e = check sigs env e ft in
        if not (conforms e.ty ft) then
          error "field %s has type %s, got %s" f (show_ty ft) (show_ty e.ty);
        (f, e))
      fields
  in
  reveal (TNamed ((match split_variant name with Some (en, _) -> en | None -> name), [])) "construct it";
  match split_variant name with
  | None -> mk (Tast.Construct (checked raw)) (TNamed (name, []))
  | Some (en, v) ->
      let params, _ = enum_def en in
      let args =
        match expected with
        | Some (TNamed (en', args)) when en' = en && List.length args = List.length params -> args
        | _ when params = [] -> []
        | _ ->
            let binds =
              List.fold_left
                (fun binds (f, e) -> unify params (List.assoc f raw) (infer sigs env e).ty binds)
                [] fields
            in
            List.map
              (fun p ->
                match List.assoc_opt p binds with
                | Some t -> t
                | None -> error "cannot infer the type of %s" name)
              params
      in
      let decl_fields = List.assoc v (enum_variants_at en args) in
      mk (Tast.Variant (v, checked decl_fields)) (TNamed (en, args))

and match_ sigs env e arms expected =
  let e = infer sigs env e in
  let variants =
    match e.ty with
    | TNamed (en, args) when List.mem_assoc en !enums -> enum_variants_at en args
    | t -> error "cannot match on %s" (show_ty t)
  in
  reveal e.ty "match on it";
  let body env b = match expected with Some t -> check sigs env b t | None -> infer sigs env b in
  let rec go seen = function
    | [] -> []
    | (PWild, b) :: rest ->
        if rest <> [] then error "unreachable match arm after _";
        [ (None, [], body env b) ]
    | (PVariant (v, binders), b) :: rest ->
        let fields =
          match List.assoc_opt v variants with
          | Some fields -> fields
          | None -> error "%s has no variant %s" (show_ty e.ty) v
        in
        if List.mem v seen then error "duplicate match arm %s" v;
        if List.length binders <> List.length fields then
          error "variant %s has %d fields, pattern binds %d" v (List.length fields)
            (List.length binders);
        let env =
          List.fold_left2
            (fun env x (_, t) ->
              if x = "_" then env
              else (
                local_name sigs env x;
                (x, (t, false)) :: env))
            env binders fields
        in
        (Some v, binders, body env b) :: go (v :: seen) rest
  in
  let arms = go [] arms in
  if not (List.exists (fun (v, _, _) -> v = None) arms) then
    List.iter
      (fun (v, _) ->
        if not (List.exists (fun (v', _, _) -> v' = Some v) arms) then
          error "match is missing variant %s" v)
      variants;
  let tys = List.map (fun (_, _, (b : Tast.expr)) -> b.ty) arms in
  let ty = match List.filter (( <> ) TNever) tys with [] -> TNever | t :: _ -> t in
  List.iter
    (fun t -> if not (conforms t ty) then error "match arms have types %s and %s" (show_ty ty) (show_ty t))
    tys;
  mk (Tast.Match (e, arms)) ty

and check_unique what names =
  let rec go seen = function
    | [] -> ()
    | n :: rest ->
        if List.mem n seen then error "duplicate %s %s" what n;
        go (n :: seen) rest
  in
  go [] names

and binding sigs env x ann e : Tast.expr =
  local_name sigs env x;
  match ann with
  | None -> infer sigs env e
  | Some a ->
      check_ty a;
      let e = check sigs env e a in
      if not (conforms e.ty a) then error "%s is declared %s, but has type %s" x (show_ty a) (show_ty e.ty);
      e

and bind_all sigs env bindings =
  let bind (env, acc) (x, ann, e) =
    let e = binding sigs env x ann e in
    ((x, (e.ty, false)) :: env, (x, e) :: acc)
  in
  let env, bindings = List.fold_left bind (env, []) bindings in
  (env, List.rev bindings)

and do_block sigs env es expected =
  let rec go env acc = function
    | [] -> List.rev acc
    | (VarDecl (x, ann, e) | At (_, VarDecl (x, ann, e))) :: rest ->
        let e = binding sigs env x ann e in
        go ((x, (e.ty, true)) :: env) (mk (Tast.VarDecl (x, e)) TUnit :: acc) rest
    | [ last ] -> (
        match expected with
        | Some t -> go env (check sigs env last t :: acc) []
        | None -> go env (infer sigs env last :: acc) [])
    | e :: rest -> go env (infer sigs env e :: acc) rest
  in
  let es = go env [] es in
  let ty = match List.rev es with [] -> TUnit | last :: _ -> last.ty in
  mk (Tast.Do es) ty

and pair sigs env a0 b0 =
  match infer sigs env a0 with
  | a ->
      let b = check sigs env b0 a.ty in
      if a.ty = b.ty then (a, b) else (check sigs env a0 b.ty, b)
  | exception Error _ ->
      let b = infer sigs env b0 in
      (check sigs env a0 b.ty, b)

and call f args ty = mk (Tast.Call (f, args)) ty

and builtin_ty f ts =
  match builtin f ts with
  | Some t -> t
  | None -> error "%s cannot be applied to %s" (display f) (show_tys ts)

let decl_name = function
  | Defn { name; _ } | Extern { name; _ } | Struct { name; _ } | Enum { name; _ } -> name
  | Deferror _ -> ""

let signature = function
  | Defn { name; params; ret; _ } | Extern { name; params; ret; _ } ->
      Some (name, (List.map snd params, ret))
  | Struct _ | Enum _ | Deferror _ -> None

let atoms effects = Option.value effects ~default:[]

let show_effect = function
  | Io -> "io"
  | Mut -> "mut"
  | Label l -> l

let callee_effects decls f =
  match f with
  | "std/io/print" | "std/io/println" -> Some [ Io ]
  | _ -> (
      match List.find_opt (fun d -> decl_name d = f) decls with
      | Some (Extern { effects = None; _ }) -> None
      | Some (Defn { effects; _ } | Extern { effects; _ }) -> Some (atoms effects)
      | Some (Struct _ | Enum _ | Deferror _) | None -> Some [])

let rec fresh_names (e : Tast.expr) =
  let here =
    match e.desc with
    | Let (bindings, _) ->
        List.filter_map
          (fun (x, (init : Tast.expr)) ->
            match init.desc with Make _ | SliceLit _ | MapLit _ | VecLit _ -> Some x | _ -> None)
          bindings
    | _ -> []
  in
  here @ List.concat_map fresh_names (Tast.children e)

let rec uses fresh (e : Tast.expr) =
  let here =
    match e.desc with
    | Call (("std/str/append" | "std/str/append-rune"), { desc = Var x; _ } :: _) when List.mem x fresh -> []
    | Call (("std/map/put" | "std/map/del"), { desc = Var x; _ } :: _) when List.mem x fresh -> []
    | Call (("std/map/put" | "std/map/del"), _) -> [ `Write "writing to a map" ]
    | Call (("std/str/append" | "std/str/append-rune"), _) -> [ `Write "appending to a buf" ]
    | Call (("std/vec/push" | "std/vec/pop"), { desc = Var x; _ } :: _) when List.mem x fresh -> []
    | Call (("std/vec/push" | "std/vec/pop"), _) -> [ `Write "writing to a vec" ]
    | Call (f, _) -> [ `Call f ]
    | SetAt ({ desc = Var x; _ }, _, _) when List.mem x fresh -> []
    | SetAt ({ ty = TVec _; _ }, _, _) -> [ `Write "writing to a vec element" ]
    | SetAt _ -> [ `Write "writing to a slice element" ]
    | _ -> []
  in
  here @ List.concat_map (uses fresh) (Tast.children e)

let check_effects decls warn name effects body =
  let declared = atoms effects in
  let used =
    List.concat_map
      (fun use ->
        let what, es =
          match use with
          | `Write what -> (what, [ Mut ])
          | `Call g -> (
              match callee_effects decls g with
              | Some es -> ("calling " ^ display g, es)
              | None -> error "in %s: calls extern %s, which has no declared effects" name g)
        in
        List.iter
          (fun e ->
            if not (List.mem e declared) then
              error "in %s: %s requires effect %s, which is not declared" name what
                (show_effect e))
          es;
        es)
      (uses (fresh_names body) body)
  in
  List.iter
    (fun e ->
      if not (List.mem e used) then
        warn (Printf.sprintf "in %s: declared effect %s is not used" name (show_effect e)))
    declared

let check_signature name params ret =
  check_unique ("parameter in " ^ name ^ ":") (List.map fst params);
  try List.iter (fun t -> check_ty t; by_value [] t) (ret :: List.map snd params)
  with Error msg -> error "in %s: %s" name msg

let check_decl sigs decls warn : decl -> Tast.decl = function
  | Struct { name; fields } ->
      check_unique ("field in " ^ name ^ ":") (List.map fst fields);
      (try List.iter (fun (_, t) -> check_ty t) fields
       with Error msg -> error "in %s: %s" name msg);
      Tast.Struct { name; fields }
  | Deferror { ty; fn } ->
      if not (List.mem_assoc ty !structs || List.mem_assoc ty !enums) then
        error "deferror: unknown type %s" ty;
      (match List.assoc_opt ty !enums with
      | Some (_ :: _, _) -> error "deferror: %s is generic" ty
      | _ -> ());
      (match List.find_opt (function Defn { name; _ } -> name = fn | _ -> false) decls with
      | Some (Defn { params = [ (_, pt) ]; ret = TStr; effects; _ }) when pt = TNamed (ty, []) ->
          if atoms effects <> [] then error "deferror: %s must be pure" fn
      | _ -> error "deferror: %s must be a function from %s to str" fn ty);
      if owner ty <> owner fn then error "deferror: %s and %s must be in the same package" ty fn;
      Tast.Deferror { ty; fn }
  | Enum { name; params; variants } ->
      check_unique ("type parameter in " ^ name ^ ":") params;
      check_unique ("variant in " ^ name ^ ":") (List.map fst variants);
      List.iter
        (fun (v, fields) ->
          if String.contains v '.' || is_keyword v then error "bad variant name %s" v;
          check_unique ("field in " ^ name ^ "." ^ v ^ ":") (List.map fst fields);
          try List.iter (fun (_, t) -> check_ty ~params t) fields
          with Error msg -> error "in %s: %s" name msg)
        variants;
      Tast.Enum { name; params; variants }
  | Extern { name; params; ret; effects } ->
      check_signature name params ret;
      Tast.Extern { name; params; ret; effects }
  | Defn { name; params; ret; effects; body } ->
      check_signature name params ret;
      current_ret := ret;
      current_pkg := owner name;
      current_pos := None;
      let body =
        try
          let env =
            List.fold_left
              (fun env (x, t) ->
                local_name sigs [] x;
                (x, (t, false)) :: env)
              [] params
          in
          check sigs env body ret
        with Error msg ->
          error "%sin %s: %s" (match !current_pos with Some p -> Sexp.prefix p | None -> "") name msg
      in
      if not (conforms body.ty ret) then
        error "in %s: body has type %s, declared %s" name (show_ty body.ty) (show_ty ret);
      if name <> "main" then check_effects decls warn name effects body;
      Tast.Defn { name; params; ret; effects; body }

let setup decls =
  let names = List.filter (( <> ) "") (List.map decl_name decls) in
  List.iter (fun n -> if List.mem n builtins then error "cannot redefine built-in %s" n) names;
  check_unique "function" names;
  List.iter (fun n -> if String.contains n '.' then error "name %s cannot contain '.'" n) names;
  List.iter
    (function
      | Struct { name; _ } | Enum { name; _ }
        when List.mem name [ "i8"; "i16"; "i32"; "i64"; "u8"; "u16"; "u32"; "u64"; "bool"; "unit"; "str"; "buf"; "slice" ] ->
          error "cannot redefine type %s" name
      | _ -> ())
    decls;
  deferrors := List.filter_map (function Deferror { ty; fn } -> Some (ty, fn) | _ -> None) decls;
  check_unique "deferror for" (List.map fst !deferrors);
  structs := List.filter_map (function Struct { name; fields } -> Some (name, fields) | _ -> None) decls;
  enums :=
    List.filter_map (function Enum { name; params; variants } -> Some (name, (params, variants)) | _ -> None) decls;
  List.iter (fun n -> by_value [] (TNamed (n, []))) (List.map fst !structs);
  List.iter (fun (n, (params, _)) -> if params = [] then by_value [] (TNamed (n, []))) !enums;
  List.filter_map signature decls

let program decls =
  let sigs = setup decls in
  let warnings = ref [] in
  let warn w = warnings := w :: !warnings in
  let decls = List.map (check_decl sigs decls warn) decls in
  (decls, List.rev !warnings)

let expr decls e expected =
  let sigs = setup decls in
  List.iter (fun d -> ignore (check_decl sigs decls ignore d)) decls;
  let e = check sigs [] e expected in
  if not (conforms e.ty expected) then
    error "expected %s, got %s" (show_ty expected) (show_ty e.ty);
  e
